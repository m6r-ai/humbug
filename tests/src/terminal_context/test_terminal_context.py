"""Tests for the terminal context model."""

import asyncio
from unittest.mock import MagicMock
import pytest

from context.context_info import ContextInfo
from terminal import TerminalBase
from terminal.terminal_state import TerminalState
from terminal_context import terminal_context as terminal_context_module
from terminal_context.terminal_context import TerminalContext, create_terminal_context


def _make_context(rows: int = 24, cols: int = 80) -> TerminalContext:
    """Return a TerminalContext backed by a real TerminalState and a mock process."""
    state = TerminalState(rows, cols)
    state.set_default_colors(0xFFFFFF, 0x000000)
    state.set_ansi_colors({i: i * 0x111111 for i in range(16)})
    process = MagicMock()
    return TerminalContext("test-id", process, state, None, lambda: None, lambda: None)


def _write(context: TerminalContext, text: str) -> None:
    """Feed raw bytes into the terminal state."""
    context._state.put_data(text.encode())  # pylint: disable=protected-access


class TestGetBufferContentBoundary:
    """get_buffer_content excludes unvisited blank rows below the cursor."""

    def test_read_all_excludes_blank_rows_below_cursor(self):
        """Reading all lines returns only lines up to and including the cursor row."""
        context = _make_context(rows=24, cols=80)
        _write(context, "hello\r\nworld")
        result = context.get_buffer_content()
        lines = result.split('\n')
        assert lines == ["hello", "world"]

    def test_read_n_excludes_blank_rows_below_cursor(self):
        """Reading N lines does not count blank rows below the cursor against the limit."""
        context = _make_context(rows=24, cols=80)
        _write(context, "hello\r\nworld")
        result = context.get_buffer_content(max_lines=10)
        lines = result.split('\n')
        assert lines == ["hello", "world"]

    def test_read_all_empty_terminal_returns_single_blank_line(self):
        """An untouched terminal returns a single empty line (cursor is on row 0)."""
        context = _make_context(rows=24, cols=80)
        result = context.get_buffer_content()
        assert result == ""

    def test_read_all_single_line(self):
        """A single line of output is returned without trailing blank lines."""
        context = _make_context(rows=24, cols=80)
        _write(context, "only one line")
        result = context.get_buffer_content()
        assert result == "only one line"

    def test_read_n_fewer_than_content_lines(self):
        """Requesting fewer lines than exist returns the most recent N lines."""
        context = _make_context(rows=24, cols=80)
        _write(context, "line1\r\nline2\r\nline3\r\nline4\r\nline5")
        result = context.get_buffer_content(max_lines=3)
        lines = result.split('\n')
        assert lines == ["line3", "line4", "line5"]

    def test_read_all_and_read_n_agree_on_content(self):
        """read_all and read_n=large both return the same content."""
        context = _make_context(rows=24, cols=80)
        _write(context, "alpha\r\nbeta\r\ngamma")
        all_content = context.get_buffer_content()
        large_n_content = context.get_buffer_content(max_lines=1000)
        assert all_content == large_n_content

    def test_trailing_spaces_stripped_per_line(self):
        """Each line has trailing spaces stripped."""
        context = _make_context(rows=24, cols=80)
        _write(context, "hi")
        result = context.get_buffer_content()
        assert result == "hi"
        assert not result.endswith(" ")

    def test_cursor_below_content_excludes_blank_rows_between_content_and_cursor(self):
        """Blank rows between content and a cursor moved down by escape sequences are excluded."""
        context = _make_context(rows=24, cols=80)
        _write(context, "hello")
        # Simulate a shell moving the cursor to row 10 via absolute positioning,
        # as cmd.exe does on Windows startup.
        _write(context, "\x1b[11;1H")
        result = context.get_buffer_content()
        lines = result.split('\n')
        # Should include hello on row 0 and the blank rows up to cursor row 10,
        # but nothing below row 10.
        assert len(lines) == 11
        assert lines[0] == "hello"
        assert all(line == "" for line in lines[1:])

    def test_cursor_below_content_read_n_anchors_to_cursor(self):
        """Reading N lines anchors to the cursor row, not to the last non-blank line."""
        context = _make_context(rows=24, cols=80)
        _write(context, "hello")
        # Move cursor to row 10.
        _write(context, "\x1b[11;1H")
        result = context.get_buffer_content(max_lines=3)
        lines = result.split('\n')
        # The last 3 lines ending at the cursor (row 10) are all blank.
        assert lines == ["", "", ""]


class _FakeProcess(TerminalBase):
    """A terminal process that writes the output it is given, then ends."""

    def __init__(self, output: list[bytes]) -> None:
        super().__init__("/tmp")
        self._output = list(output)
        self._started = False
        self.written: list[bytes] = []
        self.terminated = False
        self.window_sizes: list[tuple[int, int]] = []
        self.release_read = asyncio.Event()

    async def start(self, command: str | None = None) -> tuple[int, int]:
        self._process_id = 4242
        self._process_name = command or "fake-shell"
        self._started = True
        return 4242, 0

    async def terminate(self) -> None:
        self.terminated = True
        self._running = False
        self.release_read.set()

    def is_running(self) -> bool:
        return self._started and self._running

    def update_window_size(self, rows: int, cols: int) -> None:
        self.window_sizes.append((rows, cols))

    async def read_data(self, size: int) -> bytes:
        if self._output:
            return self._output.pop(0)

        # Hold the read until the test lets the process end
        await self.release_read.wait()
        self._running = False
        raise EOFError

    async def write_data(self, data: bytes) -> None:
        self.written.append(data)


class _SlowProcess(_FakeProcess):
    """A fake process whose writes take long enough for later input to arrive meanwhile."""

    def __init__(self) -> None:
        super().__init__([])

    async def write_data(self, data: bytes) -> None:
        for byte in data:
            await asyncio.sleep(0.001 * (byte % 3))
            self.written.append(bytes([byte]))


class _RecordingView:
    """A terminal view that counts what it is told."""

    def __init__(self) -> None:
        self.outputs = 0
        self.starts = 0

    def terminal_output(self) -> None:
        self.outputs += 1

    def process_started(self) -> None:
        self.starts += 1


async def _settle() -> None:
    """Let the terminal's tasks run until they are waiting on the process."""
    for _ in range(10):
        await asyncio.sleep(0)


def _running_context(
    process: _FakeProcess, activity: list[str] | None = None, exits: list[str] | None = None
) -> TerminalContext:
    """Return a terminal context on a fake process, recording activity and exits."""
    activity = activity if activity is not None else []
    exits = exits if exits is not None else []
    return TerminalContext(
        "ctx-1",
        process,
        TerminalState(24, 80),
        None,
        lambda: activity.append("activity"),
        lambda: exits.append("exit"),
    )


class TestRunningWithoutAView:
    """A terminal runs, and its output is kept, whether or not a view shows it."""

    def test_output_reaches_the_state_with_no_view(self) -> None:
        """The process's output is read into the emulator state with no view attached."""
        async def run() -> str:
            process = _FakeProcess([b"hello\r\n"])
            context = _running_context(process)
            context.start()
            await _settle()
            content = context.get_buffer_content()
            context.close()
            return content

        assert asyncio.run(run()).startswith("hello")

    def test_a_view_is_told_about_output_and_the_start(self) -> None:
        """An attached view is told when the process starts and when output arrives."""
        async def run() -> _RecordingView:
            process = _FakeProcess([b"one", b"two"])
            context = _running_context(process)
            view = _RecordingView()
            context.attach_view(view)
            context.start()
            await _settle()
            context.close()
            return view

        view = asyncio.run(run())
        assert view.starts == 1
        assert view.outputs == 2

    def test_a_detached_view_is_told_nothing(self) -> None:
        """Output arriving after a view detaches reaches the state but not the view."""
        async def run() -> tuple[_RecordingView, str]:
            process = _FakeProcess([b"later"])
            context = _running_context(process)
            view = _RecordingView()
            context.attach_view(view)
            context.detach_view(view)
            context.start()
            await _settle()
            content = context.get_buffer_content()
            context.close()
            return view, content

        view, content = asyncio.run(run())
        assert view.outputs == 0
        assert content == "later"

    def test_the_process_is_told_the_terminal_size(self) -> None:
        """Once started, the process is told the size of the emulator it writes to."""
        async def run() -> _FakeProcess:
            process = _FakeProcess([])
            context = _running_context(process)
            context.start()
            await _settle()
            context.close()
            return process

        assert asyncio.run(run()).window_sizes[0] == (24, 80)


class TestInput:
    """Input reaches the process, and is reported as activity first."""

    def test_written_input_reaches_the_process(self) -> None:
        """Input from a view is written to the process and reported as activity."""
        async def run() -> tuple[_FakeProcess, list[str]]:
            process = _FakeProcess([])
            activity: list[str] = []
            context = _running_context(process, activity)
            context.start()
            await _settle()
            context.write_input(b"ls\r")
            await _settle()
            context.close()
            return process, activity

        process, activity = asyncio.run(run())
        assert process.written == [b"ls\r"]
        assert activity == ["activity"]

    def test_input_reaches_the_process_in_the_order_it_was_given(self) -> None:
        """Input given while an earlier write is still in progress follows it, in order."""
        async def run() -> list[bytes]:
            process = _SlowProcess()
            context = _running_context(process, [])
            context.start()
            await _settle()
            for key in b"echo hi\r":
                context.write_input(bytes([key]))

            await asyncio.sleep(0.05)
            context.close()
            return process.written

        assert b"".join(asyncio.run(run())) == b"echo hi\r"

    def test_keystrokes_from_the_ai_are_reported_as_activity(self) -> None:
        """The AI's keystrokes are reported as activity, as the user's input is."""
        async def run() -> tuple[_FakeProcess, list[str]]:
            process = _FakeProcess([])
            activity: list[str] = []
            context = _running_context(process, activity)
            context.start()
            await _settle()
            await context.send_keystrokes("pwd\r")
            context.close()
            return process, activity

        process, activity = asyncio.run(run())
        assert process.written == [b"pwd\r"]
        assert activity == ["activity"]

    def test_keystrokes_to_a_closed_terminal_are_refused(self) -> None:
        """A closed terminal refuses keystrokes rather than dropping them silently."""
        async def run() -> None:
            context = _running_context(_FakeProcess([]))
            context.start()
            await _settle()
            context.close()
            await context.send_keystrokes("pwd\r")

        with pytest.raises(RuntimeError):
            asyncio.run(run())


class TestEnding:
    """How a terminal ends, and what is shown when it does."""

    def test_a_process_that_ends_is_reported_and_marked_completed(self) -> None:
        """When the process ends, the exit is reported and the terminal says it completed."""
        async def run() -> tuple[list[str], str]:
            process = _FakeProcess([b"bye"])
            exits: list[str] = []
            context = _running_context(process, exits=exits)
            context.start()
            await _settle()
            process.release_read.set()
            await _settle()
            return exits, context.get_buffer_content()

        exits, content = asyncio.run(run())
        assert exits == ["exit"]
        assert "[Process completed]" in content

    def test_closing_terminates_the_process_without_reporting_an_exit(self) -> None:
        """Closing the context terminates the process, and that is not reported as the process ending."""
        async def run() -> tuple[_FakeProcess, list[str], str]:
            process = _FakeProcess([b"busy"])
            exits: list[str] = []
            context = _running_context(process, exits=exits)
            context.start()
            await _settle()
            context.close()
            await _settle()
            return process, exits, context.get_buffer_content()

        process, exits, content = asyncio.run(run())
        assert process.terminated
        assert not exits
        assert "[Process completed]" not in content

    def test_a_process_that_fails_to_start_says_so(self) -> None:
        """A process that cannot start leaves the reason in the terminal."""
        async def run() -> str:
            process = _FakeProcess([])

            async def fail(command: str | None = None) -> tuple[int, int]:
                raise OSError("no shell")

            process.start = fail  # type: ignore[method-assign]
            context = _running_context(process)
            context.start()
            await _settle()
            return context.get_buffer_content()

        assert "Failed to start terminal: no shell" in asyncio.run(run())


class TestCreateTerminalContext:
    """The factory builds and starts a terminal from the mindspace's settings."""

    def _mindspace(self, close_on_exit: bool) -> MagicMock:
        """Return a mindspace whose settings ask for close-on-exit or not."""
        mindspace = MagicMock()
        mindspace.mindspace_path.return_value = "/tmp"
        settings = mindspace.settings.return_value
        settings.terminal_scrollback_enabled = True
        settings.terminal_scrollback_lines = 500
        settings.terminal_fixed_width_enabled = True
        settings.terminal_fixed_width = 100
        settings.terminal_close_on_exit = close_on_exit
        return mindspace

    def _info(self) -> ContextInfo:
        return ContextInfo(
            context_id="ctx-1", context_type="terminal", path="", title="Terminal", is_modified=False,
        )

    def test_the_restored_command_is_run(self, monkeypatch) -> None:
        """A terminal restored with a command runs that command, at the configured width."""
        process = _FakeProcess([])
        monkeypatch.setattr(terminal_context_module, "create_terminal", lambda _path: process)

        async def run() -> TerminalContext:
            context = create_terminal_context(self._info(), {"command": "top"}, self._mindspace(False), lambda: None)
            await _settle()
            context.close()
            return context

        context = asyncio.run(run())
        assert context.command() == "top"
        assert context.process_name() == "top"
        assert context.terminal_state().get_terminal_size() == (24, 100)
        assert context.save_content_state() == {"command": "top"}

    def test_the_context_closes_when_its_process_ends_if_the_settings_ask(self, monkeypatch) -> None:
        """With close-on-exit set, a process that ends closes its context."""
        process = _FakeProcess([])
        monkeypatch.setattr(terminal_context_module, "create_terminal", lambda _path: process)
        mindspace = self._mindspace(True)

        async def run() -> None:
            create_terminal_context(self._info(), {}, mindspace, lambda: None)
            await _settle()
            process.release_read.set()
            await _settle()

        asyncio.run(run())
        mindspace.contexts.return_value.close.assert_called_once_with("ctx-1")

    def test_the_context_stays_open_when_the_settings_do_not_ask(self, monkeypatch) -> None:
        """Without close-on-exit, a process that ends leaves its context open."""
        process = _FakeProcess([])
        monkeypatch.setattr(terminal_context_module, "create_terminal", lambda _path: process)
        mindspace = self._mindspace(False)

        async def run() -> None:
            create_terminal_context(self._info(), {}, mindspace, lambda: None)
            await _settle()
            process.release_read.set()
            await _settle()

        asyncio.run(run())
        mindspace.contexts.return_value.close.assert_not_called()
