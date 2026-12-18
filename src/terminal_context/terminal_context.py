"""Terminal context model."""

import asyncio
from collections.abc import Callable, Coroutine
import logging
from typing import Any, Protocol

from context.context_info import ContextInfo
from mindspace.mindspace import Mindspace
from terminal import TerminalBase, TerminalState, create_terminal


class UTF8Buffer:
    """Class to handle UTF-8 character streams."""
    def __init__(self) -> None:
        self.buffer = b''

    def add_data(self, data: bytes) -> bytes:
        """Add data to buffer and return complete UTF-8 characters."""
        self.buffer += data
        # Find the last complete character
        boundary = self.find_last_complete_character()

        # Split at the boundary
        complete = self.buffer[:boundary]
        self.buffer = self.buffer[boundary:]
        return complete

    def find_last_complete_character(self) -> int:
        """Find index where last complete UTF-8 character ends."""
        i = len(self.buffer)
        while i > 0:
            i -= 1
            byte = self.buffer[i]

            # If we find a start byte (not continuation byte)
            if byte & 0b11000000 != 0b10000000:
                # Check if this starts a complete sequence
                if byte & 0b10000000 == 0:  # ASCII byte
                    return i + 1

                if (byte & 0b11100000) == 0b11000000:  # 2-byte sequence
                    if i + 2 <= len(self.buffer):
                        return i + 2

                elif (byte & 0b11100000) == 0b11100000:  # 3-byte sequence
                    if i + 3 <= len(self.buffer):
                        return i + 3

                elif (byte & 0b11110000) == 0b11110000:  # 4-byte sequence
                    if i + 4 <= len(self.buffer):
                        return i + 4

                # If we get here, we found an incomplete sequence
                return i

        return 0


class TerminalContextView(Protocol):
    """What a frontend showing a terminal is told as the terminal changes."""

    def terminal_output(self) -> None:
        """Show what has just been written into the emulator state."""

    def process_started(self) -> None:
        """Show that the process has started, so its name is now known."""


class TerminalContext:
    """
    Model for an open terminal context.

    Owns the terminal process (TerminalBase) and buffer state (TerminalState),
    and runs the loop that feeds the process's output into that state.  The
    terminal runs for as long as the context is open, whether or not a view
    shows it, and stops when the context closes.  See ADR-0026.
    """

    def __init__(
        self,
        context_id: str,
        terminal_process: TerminalBase,
        terminal_state: TerminalState,
        command: str | None,
        on_activity: Callable[[], None],
        on_process_exit: Callable[[], None],
    ) -> None:
        """
        Initialise the terminal context.

        Args:
            context_id: Stable identifier matching the ContextRegistry entry.
            terminal_process: The PTY process, not yet started.
            terminal_state: The terminal buffer and emulator state.
            command: The command used to start the terminal, or None for a
                plain shell.  Persisted so the terminal can be recreated.
            on_activity: Called whenever input reaches the process or output
                arrives from it, the moments a command may change files.
            on_process_exit: Called when the process ends while the context is
                still open.  It may close the context.
        """
        self._logger = logging.getLogger("TerminalContext")
        self._context_id = context_id
        self._process = terminal_process
        self._state = terminal_state
        self._command = command
        self._on_activity = on_activity
        self._on_process_exit = on_process_exit
        self._view: TerminalContextView | None = None
        self._tasks: set[asyncio.Task] = set()
        self._closed = False
        self._pending_input = bytearray()
        self._writing = False
        self._state.set_response_callback(self.write_input)

    def context_id(self) -> str:
        """Return the stable context identifier."""
        return self._context_id

    def command(self) -> str | None:
        """Return the command the terminal runs, or None for a plain shell."""
        return self._command

    def terminal_state(self) -> TerminalState:
        """Return the emulator state a view renders."""
        return self._state

    def process_name(self) -> str:
        """Return the name of the running process."""
        return self._process.get_process_name()

    def attach_view(self, view: TerminalContextView) -> None:
        """
        Make a frontend's view the one told about this terminal's changes.

        Args:
            view: The view now showing this terminal.
        """
        self._view = view

    def detach_view(self, view: TerminalContextView) -> None:
        """
        Stop telling a view that is going away about this terminal's changes.

        A view that is no longer the attached one is ignored, so a replacement
        attached first is never detached by the view it replaced.

        Args:
            view: The view that is going away.
        """
        if self._view is view:
            self._view = None

    def save_content_state(self) -> dict[str, Any]:
        """
        Return this terminal's content state as a JSON-safe dictionary.

        The terminal process and buffer are not persisted; a fresh process is
        started from the saved command when the context is restored.

        Returns:
            Dictionary with a command key.
        """
        return {"command": self._command}

    def start(self) -> None:
        """Start the terminal process and the loop that reads its output."""
        self._create_tracked_task(self._run())

    def close(self) -> None:
        """Stop reading from the process and terminate it."""
        # Immediately stop running and prevent further operations
        self._closed = True
        self._view = None

        # Cancel all existing tasks
        for task in self._tasks:
            if not task.done():
                task.cancel()

        # Clear task set
        self._tasks.clear()

        # Terminate process
        try:
            loop = asyncio.get_event_loop()
            if loop.is_running():
                # Create and run termination task directly
                loop.create_task(self._process.terminate())

        except Exception as e:
            self._logger.exception("Error terminating process: %s", str(e))

    def update_window_size(self, rows: int, cols: int) -> None:
        """
        Tell the process the size of the terminal it is writing to.

        Args:
            rows: Number of rows.
            cols: Number of columns.
        """
        self._process.update_window_size(rows, cols)

    def write_input(self, data: bytes) -> None:
        """
        Pass input to the terminal process.

        A checkpoint is taken before the input is written.  A write is not a command
        boundary — one write may carry a whole batch of commands, and they run as soon
        as the bytes arrive, so there is no point between them to hook.  The checkpoint
        is therefore taken at the earliest moment a command might run, which is the
        only direction that helps: the state it records is the state about to be
        overwritten.  How often that can happen is the poller's business, not this
        method's.

        Input reaches the process in the order it was given: a write that is still
        in progress holds back the ones after it.

        Args:
            data: The input to write to the PTY.
        """
        try:
            if not self._closed:
                self._pending_input += data
                if not self._writing:
                    self._writing = True
                    self._create_tracked_task(self._write_pending_input())

                self._on_activity()

        except Exception as e:
            self._logger.error("Failed to write to process: %s", str(e))

    async def _write_pending_input(self) -> None:
        """Write the queued input to the process, oldest first, until none is left."""
        try:
            while self._pending_input and not self._closed:
                data = bytes(self._pending_input)
                self._pending_input.clear()
                await self._process.write_data(data)

        except Exception as e:
            self._logger.error("Failed to write to process: %s", str(e))

        finally:
            self._writing = False

    async def send_keystrokes(self, keystrokes: str) -> None:
        """
        Send keystrokes to the terminal process.

        Args:
            keystrokes: String of keystrokes to send (may include control
                characters encoded as Unicode escapes).

        Raises:
            RuntimeError: If the process is not running.
        """
        if self._closed or not self._process.is_running():
            raise RuntimeError("Terminal process is not running")

        self._on_activity()
        await self._process.write_data(keystrokes.encode('utf-8'))

    def get_buffer_content(self, max_lines: int | None = None) -> str:
        """
        Return the terminal scrollback buffer as plain text.

        Args:
            max_lines: Maximum number of lines to return, or None for all.

        Returns:
            Buffer content with lines joined by newlines, trailing spaces stripped.
        """
        buffer = self._state.current_buffer()
        history_lines = buffer.history_lines()
        cols = buffer.cols()

        cursor_row = buffer.cursor().row
        rows = buffer.rows()

        # The cursor line is always the lower bound of meaningful content —
        # it is where the shell prompt sits.  Rows below the cursor are blank
        # and should be excluded.
        cursor_abs = history_lines - rows + cursor_row
        end_line = cursor_abs + 1

        if max_lines is None:
            start_line = 0

        else:
            start_line = max(0, end_line - max_lines)

        extracted_lines = []
        lines = buffer.lines()
        for line_idx in range(start_line, end_line):
            if line_idx < len(lines):
                line = lines[line_idx]
                line_text = ""
                for col in range(cols):
                    char, _, _, _ = line.get_character(col)
                    line_text += char

                extracted_lines.append(line_text.rstrip())

        return '\n'.join(extracted_lines)

    def get_status(self) -> dict:
        """
        Return a plain-dict snapshot of terminal status.

        Returns:
            Dictionary containing terminal size, cursor position, buffer
            statistics, and process information.
        """
        buffer = self._state.current_buffer()
        rows, cols = self._state.get_terminal_size()
        cursor = buffer.cursor()

        return {
            "terminal_size": (rows, cols),
            "cursor_position": (cursor.row, cursor.col),
            "cursor_visible": cursor.visible,
            "buffer_lines": buffer.history_lines(),
            "context_id": self._context_id,
            "process_running": self._process.is_running(),
            "process_id": self._process.get_process_id(),
            "process_name": self._process.get_process_name(),
            "shell": self._process.get_process_name(),
            "platform": self._process.get_platform(),
        }

    def _create_tracked_task(self, coro: Coroutine[Any, Any, None]) -> asyncio.Task:
        """
        Create a tracked asyncio task.

        Args:
            coro: Coroutine to create task from

        Returns:
            Created task
        """
        task = asyncio.create_task(coro)
        self._tasks.add(task)
        task.add_done_callback(self._tasks.discard)
        return task

    def _show(self, data: bytes) -> None:
        """
        Write data into the emulator state and tell the view, if there is one.

        Args:
            data: Bytes to process as terminal output.
        """
        self._state.put_data(data)
        if self._view is not None:
            self._view.terminal_output()

    async def _run(self) -> None:
        """Start the terminal process, then read its output until it ends."""
        try:
            self._logger.debug("Starting terminal process...")

            # Start process using platform-specific implementation
            pid, _main_fd = await self._process.start(self._command)
            self._logger.debug("Process started with pid %d", pid)

            # Update initial terminal size
            rows, cols = self._state.get_terminal_size()
            self._process.update_window_size(rows, cols)
            if self._view is not None:
                self._view.process_started()

        except Exception as e:
            self._logger.exception("Failed to start terminal process: %s", str(e))
            self._show(f"Failed to start terminal: {str(e)}\r\n".encode())
            return

        await self._read_loop()

    async def _read_loop(self) -> None:
        """Read data from the terminal."""
        try:
            utf8_buffer = UTF8Buffer()

            while not self._closed:
                try:
                    # Check if process has ended
                    if not self._process.is_running():
                        self._logger.info("Shell process ended")
                        break

                    # Read using platform-specific implementation with timeout
                    try:
                        # Call read_data directly without wait_for since it's already async
                        data = await self._process.read_data(8192)

                        # Check we didn't stop running
                        if self._closed:
                            break

                        if data:
                            complete_data = utf8_buffer.add_data(data)
                            if complete_data:
                                self._show(complete_data)
                                self._on_activity()

                    except EOFError:
                        # Terminal pipe closed/EOF reached
                        self._logger.info("Terminal pipe closed")
                        break

                    except OSError as e:
                        if self._closed:
                            break

                        self._logger.exception("Error reading from terminal: %s", str(e))
                        break

                except asyncio.CancelledError:
                    self._logger.debug("Read loop task cancelled")
                    raise  # Re-raise to ensure proper task cancellation

                except Exception as e:
                    if self._closed:
                        break

                    self._logger.exception("Error in read loop: %s", str(e))
                    break

        except asyncio.CancelledError:
            self._logger.debug("Read loop task cancelled")
            raise  # Re-raise to ensure proper task cancellation

        except Exception as e:
            self._logger.exception("Error in read loop: %s", str(e))

        finally:
            # Whoever is told the process ended may close the context, as the
            # close-on-exit setting asks
            if not self._closed:
                self._on_process_exit()

            # Show completion message if not closed
            if not self._closed:
                try:
                    self._show(b"\r\n[Process completed]\r\n")

                except Exception as e:
                    self._logger.debug("Could not write completion message: %s", e)


def create_terminal_context(
    info: ContextInfo,
    parameters: dict[str, Any],
    mindspace: Mindspace,
    on_activity: Callable[[], None]
) -> TerminalContext:
    """
    Build the model for a terminal context as it opens or is restored, and start it.

    The process starts in the mindspace directory, running the command in the
    parameters or a plain shell.  When it ends, the context closes if the mindspace's
    settings ask for that.

    Args:
        info: The context being opened.
        parameters: The open parameters or restored content state: an optional command.
        mindspace: The mindspace the terminal runs in.
        on_activity: Called whenever input reaches the process or output arrives
            from it.

    Returns:
        The started terminal context.
    """
    # Read scrollback settings
    settings = mindspace.settings()
    scrollback_limit = None
    minimum_width = None
    if settings is not None:
        if settings.terminal_scrollback_enabled:
            scrollback_limit = settings.terminal_scrollback_lines

        if settings.terminal_fixed_width_enabled:
            minimum_width = settings.terminal_fixed_width

    def on_process_exit() -> None:
        exit_settings = mindspace.settings()
        if exit_settings is not None and exit_settings.terminal_close_on_exit:
            mindspace.contexts().close(info.context_id)

    context = TerminalContext(
        info.context_id,
        create_terminal(mindspace.mindspace_path()),
        TerminalState(24, minimum_width or 80, scrollback_limit, None),
        parameters.get("command"),
        on_activity,
        on_process_exit,
    )
    context.start()
    return context
