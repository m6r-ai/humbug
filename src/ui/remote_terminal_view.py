import asyncio
from collections.abc import Callable
from typing import Any

from terminal.terminal_buffer import TerminalBuffer
from terminal.terminal_line import TerminalCharacterAttributes, TerminalLine
from terminal_context.terminal_context import TerminalContext

from ui.terminal_keys import key_input


FRAME_SECONDS = 1 / 60

_CUSTOM_FG = TerminalCharacterAttributes.CUSTOM_FG.value
_CUSTOM_BG = TerminalCharacterAttributes.CUSTOM_BG.value
_STYLE_BITS = ~(_CUSTOM_FG | _CUSTOM_BG)

Span = list[Any]


def encode_line(line: TerminalLine) -> list[Span]:
    """
    Return a terminal line as the window receives it: runs of characters that look the same.

    Each run is [text, attributes, foreground, background].  The attributes are
    the TerminalCharacterAttributes bits that change how text looks; a colour is
    an RGB number, or None for the window's own default.  Trailing blank cells
    in the default style are left out.

    Args:
        line: The line to encode.

    Returns:
        The line's runs.
    """
    data = line.data
    spans: list[Span] = []
    for index in range(line.width):
        base = index * 4
        code = data[base]
        attributes = data[base + 1]
        foreground = data[base + 2] if attributes & _CUSTOM_FG else None
        background = data[base + 3] if attributes & _CUSTOM_BG else None
        style = attributes & _STYLE_BITS
        char = chr(code) if code else ""
        if spans and spans[-1][1] == style and spans[-1][2] == foreground and spans[-1][3] == background:
            spans[-1][0] += char

        else:
            spans.append([char, style, foreground, background])

    if spans and spans[-1][1:] == [0, None, None]:
        spans[-1][0] = spans[-1][0].rstrip(" ")
        if not spans[-1][0]:
            spans.pop()

    return spans


class RemoteTerminalView:
    """
    Show a terminal in the window, and pass the user's keys and size to its process.

    The terminal's emulator state stays on the server.  The window is sent the
    lines of the buffer that have changed, at most once a frame.  A line that
    has scrolled into the history never changes again, so it is sent once:
    each frame remembers the last history line (the anchor), and only lines
    after it are compared.  When the history is trimmed from the front, the
    anchor's position falls, and the window is told how many lines to drop
    rather than being sent everything again.  Anything that invalidates the
    lines the window holds, such as a resize that reflows them or a switch to
    the alternate screen, sends every line.
    """

    def __init__(self, context_id: str, model: TerminalContext, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Initialise the view.

        Args:
            context_id: The context the view shows.
            model: The terminal's model.
            send: Sends a message to the window.
        """
        self._context_id = context_id
        self._model = model
        self._state = model.terminal_state()
        self._send = send
        self._frame: asyncio.TimerHandle | None = None
        self._buffer: TerminalBuffer | None = None
        self._anchor: TerminalLine | None = None
        self._anchor_index = -1
        self._sent: dict[int, tuple[TerminalLine, bytes]] = {}
        self._last_header: dict[str, Any] | None = None

    def show(self) -> None:
        """Attach to the model and send every line."""
        self._model.attach_view(self)
        self._buffer = None
        self._flush()

    def hide(self) -> None:
        """Detach from the model and stop sending frames."""
        if self._frame is not None:
            self._frame.cancel()
            self._frame = None

        self._model.detach_view(self)

    def terminal_output(self) -> None:
        """Send what the output changed with the next frame."""
        self._schedule()

    def process_started(self) -> None:
        """Send the process's name with the next frame."""
        self._schedule()

    def key(self, key: str, ctrl: bool, alt: bool, shift: bool) -> None:
        """
        Pass a key the user pressed to the process.

        Args:
            key: The key's name, as the browser names it, or the character it types.
            ctrl: Whether Control was held.
            alt: Whether Alt was held.
            shift: Whether Shift was held.
        """
        data = key_input(key, ctrl, alt, shift, self._state.application_cursor_mode())
        if data is not None:
            self._model.write_input(data)

    def paste(self, text: str) -> None:
        """
        Pass pasted text to the process, marked as a paste if the program asked for that.

        Args:
            text: The pasted text.
        """
        data = text.replace("\r\n", "\r").replace("\n", "\r").encode()
        if self._state.bracketed_paste_mode():
            data = b"\x1b[200~" + data + b"\x1b[201~"

        self._model.write_input(data)

    def resize(self, rows: int, cols: int) -> None:
        """
        Make the terminal the size the window has room for.

        Args:
            rows: Number of rows.
            cols: Number of columns.
        """
        if (rows, cols) == self._state.get_terminal_size():
            return

        self._state.resize(rows, cols)
        self._model.update_window_size(rows, cols)
        self._schedule()

    def _schedule(self) -> None:
        """Send a frame soon, if one is not already due."""
        if self._frame is None:
            self._frame = asyncio.get_running_loop().call_later(FRAME_SECONDS, self._flush)

    def _flush(self) -> None:
        """Send the lines that have changed since the last frame, and where the cursor is."""
        self._frame = None
        buffer = self._state.current_buffer()
        lines = buffer.lines()
        total = len(lines)
        rows = buffer.rows()

        reset = buffer is not self._buffer
        trim = 0
        start = 0
        if not reset and self._anchor is not None:
            position = self._find_anchor(lines)
            if position < 0:
                reset = True

            else:
                trim = self._anchor_index - position
                start = position + 1

        if reset:
            self._sent.clear()

        changed: list[list[Any]] = []
        sent: dict[int, tuple[TerminalLine, bytes]] = {}
        for index in range(start, total):
            line = lines[index]
            raw = line.data.tobytes()
            previous = self._sent.get(index + trim)
            sent[index] = (line, raw)
            if previous is None or previous[0] is not line or previous[1] != raw:
                changed.append([index, encode_line(line)])

        self._sent = sent
        self._buffer = buffer
        anchor_index = total - rows - 1
        self._anchor = lines[anchor_index] if anchor_index >= 0 else None
        self._anchor_index = anchor_index

        cursor = buffer.cursor()
        header = {
            "total": total,
            "rows": rows,
            "cols": buffer.cols(),
            "cursor": [total - rows + cursor.row, cursor.col, cursor.visible],
            "reverse": self._state.screen_reverse_mode(),
            "title": self._state.terminal_title() or self._model.process_name(),
        }
        if not reset and not changed and trim == 0 and header == self._last_header:
            return

        self._last_header = header
        self._send({
            "type": "terminal",
            "context_id": self._context_id,
            "reset": reset,
            "trim": trim,
            "lines": changed,
            **header,
        })

    def _find_anchor(self, lines: list[TerminalLine]) -> int:
        """Return where the last frame's anchor line is now, or -1 if it is gone."""
        for index in range(min(self._anchor_index, len(lines) - 1), -1, -1):
            if lines[index] is self._anchor:
                return index

        return -1
