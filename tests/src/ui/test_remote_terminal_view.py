"""Tests for a terminal shown in the window."""

import asyncio
from unittest.mock import MagicMock

from terminal.terminal_line import TerminalCharacterAttributes, TerminalLine
from terminal.terminal_state import DEFAULT_ANSI_COLORS, TerminalState
from terminal_context.terminal_context import TerminalContext
from ui.remote_terminal_view import RemoteTerminalView, encode_line


class _Shown:
    """A terminal shown in a window that records what it is sent, with a process that records its input."""

    def __init__(self, rows: int = 3, cols: int = 10, scrollback_limit: int | None = None) -> None:
        self.sent: list[dict] = []
        self.input: list[bytes] = []
        self.state = TerminalState(rows, cols, scrollback_limit)
        process = MagicMock()
        process.get_process_name.return_value = "zsh"
        process.get_terminal_size = None
        self.model = TerminalContext("t1", process, self.state, None, lambda: None, lambda: None)
        self.model.write_input = self.input.append  # type: ignore[method-assign]
        self.view = RemoteTerminalView("t1", self.model, self.sent.append)

    def write(self, text: str) -> None:
        self.state.put_data(text.encode())

    def frame(self) -> dict | None:
        """Send a frame now, returning it, or None if nothing had changed."""
        before = len(self.sent)
        self.view._flush()  # pylint: disable=protected-access
        return self.sent[-1] if len(self.sent) > before else None


def _text(spans: list) -> str:
    return "".join(span[0] for span in spans)


class TestEncodeLine:
    """Lines as the window receives them."""

    def test_runs_that_look_the_same_are_joined_and_trailing_blanks_dropped(self):
        """Characters with the same look form one run, and blank cells at the end are left out."""
        line = TerminalLine(8)
        for index, char in enumerate("ab"):
            line.set_character(index, char, TerminalCharacterAttributes.NONE, None, None)

        line.set_character(2, "c", TerminalCharacterAttributes.BOLD | TerminalCharacterAttributes.CUSTOM_FG, 0xFF0000, None)
        for index in range(3, 8):
            line.set_character(index, " ", TerminalCharacterAttributes.NONE, None, None)

        assert encode_line(line) == [["ab", 0, None, None], ["c", TerminalCharacterAttributes.BOLD.value, 0xFF0000, None]]

    def test_a_colour_without_its_flag_is_the_default(self):
        """A colour is sent only when the cell says it has one of its own."""
        line = TerminalLine(1)
        line.set_character(0, "x", TerminalCharacterAttributes.NONE, 0x123456, 0x654321)

        assert encode_line(line) == [["x", 0, None, None]]

    def test_coloured_blanks_at_the_end_are_kept(self):
        """Blank cells with a background colour are visible, so they are sent."""
        line = TerminalLine(2)
        line.set_character(0, " ", TerminalCharacterAttributes.CUSTOM_BG, None, 0x00FF00)
        line.set_character(1, " ", TerminalCharacterAttributes.CUSTOM_BG, None, 0x00FF00)

        assert encode_line(line) == [["  ", 0, None, 0x00FF00]]


class TestFrames:
    """The lines sent as the terminal changes."""

    def test_showing_sends_every_line(self):
        """The first frame sends every line, with the size, cursor and title."""
        shown = _Shown()
        shown.write("hi")
        shown.view.show()
        frame = shown.sent[0]

        assert (frame["reset"], frame["total"], frame["rows"], frame["cols"], frame["title"]) == (True, 3, 3, 10, "zsh")
        assert [index for index, _ in frame["lines"]] == [0, 1, 2]
        assert _text(frame["lines"][0][1]) == "hi"
        assert frame["cursor"] == [0, 2, True]

    def test_only_changed_lines_are_sent(self):
        """Output changes only the lines it writes to."""
        shown = _Shown()
        shown.view.show()
        shown.write("\r\nsecond")
        frame = shown.frame()

        assert frame is not None and frame["reset"] is False
        assert [(index, _text(spans)) for index, spans in frame["lines"]] == [(1, "second")]

    def test_nothing_is_sent_when_nothing_changed(self):
        """A frame with nothing new is not sent."""
        shown = _Shown()
        shown.view.show()

        assert shown.frame() is None

    def test_lines_in_the_history_are_sent_once(self):
        """Lines that scroll into the history are not sent again; only the screen's new lines are."""
        shown = _Shown(rows=2)
        shown.view.show()
        shown.write("1\r\n2\r\n3\r\n4")
        first = shown.frame()
        shown.write("\r\n5")
        second = shown.frame()

        assert first is not None and second is not None
        assert first["total"] == 4
        assert second["total"] == 5
        assert all(index >= 3 for index, _ in second["lines"])
        assert second["trim"] == 0

    def test_a_trimmed_history_is_dropped_rather_than_sent_again(self):
        """When the oldest history is trimmed, the window is told how many lines to drop."""
        shown = _Shown(rows=2, scrollback_limit=6)
        shown.view.show()
        shown.write("1\r\n2\r\n3\r\n4\r\n5\r\n6")
        shown.frame()
        shown.write("\r\n7\r\n8")
        frame = shown.frame()

        assert frame is not None and frame["reset"] is False
        assert frame["total"] == 6
        assert frame["trim"] == 2
        assert [(index, _text(spans)) for index, spans in frame["lines"]] == [(4, "7"), (5, "8")]

    def test_a_history_trimmed_past_the_last_frame_is_sent_again(self):
        """When more output arrives than the history keeps, every line is sent again."""
        shown = _Shown(rows=2, scrollback_limit=4)
        shown.view.show()
        shown.write("1\r\n2\r\n3\r\n4")
        shown.frame()
        shown.write("\r\n5\r\n6\r\n7")
        frame = shown.frame()

        assert frame is not None and frame["reset"] is True
        assert [_text(spans) for _, spans in frame["lines"]] == ["4", "5", "6", "7"]

    def test_switching_to_the_alternate_screen_sends_every_line(self):
        """A full-screen program's screen replaces what the window holds."""
        shown = _Shown()
        shown.view.show()
        shown.write("\x1b[?1049hfull")
        frame = shown.frame()

        assert frame is not None and frame["reset"] is True
        assert frame["total"] == 3

    def test_output_is_sent_with_the_next_frame(self):
        """Output reported by the model is sent shortly, many changes as one frame."""
        async def run():
            shown = _Shown()
            shown.view.show()
            shown.write("a")
            shown.view.terminal_output()
            shown.write("b")
            shown.view.terminal_output()
            await asyncio.sleep(0.05)
            return shown

        shown = asyncio.run(run())
        assert len(shown.sent) == 2
        assert _text(shown.sent[1]["lines"][0][1]) == "ab"

    def test_colours_written_before_showing_use_the_standard_palette(self):
        """Coloured output resolves even though no view had given the terminal its colours."""
        shown = _Shown()
        shown.write("\x1b[32mok")
        shown.view.show()

        assert shown.sent[0]["lines"][0][1][0][2] == DEFAULT_ANSI_COLORS[2]


class TestInput:
    """What the user does reaches the process."""

    def test_keys_follow_the_programs_cursor_mode(self):
        """A cursor key is sent as the program asked for it."""
        shown = _Shown()
        shown.view.key("ArrowUp", False, False, False)
        shown.write("\x1b[?1h")
        shown.view.key("ArrowUp", False, False, False)
        shown.view.key("Shift", False, False, True)

        assert shown.input == [b"\x1b[A", b"\x1bOA"]

    def test_a_paste_is_marked_when_the_program_asks(self):
        """Pasted lines end with carriage returns, and are bracketed when the program asks."""
        shown = _Shown()
        shown.view.paste("a\nb")
        shown.write("\x1b[?2004h")
        shown.view.paste("c")

        assert shown.input == [b"a\rb", b"\x1b[200~c\x1b[201~"]

    def test_a_resize_changes_the_terminal_and_tells_the_process(self):
        """A new size resizes the emulator and the process's terminal."""
        async def run():
            shown = _Shown()
            shown.view.resize(5, 20)
            shown.view.resize(5, 20)
            return shown

        shown = asyncio.run(run())
        assert shown.state.get_terminal_size() == (5, 20)
        shown.model._process.update_window_size.assert_called_once_with(5, 20)  # pylint: disable=protected-access

    def test_hiding_detaches(self):
        """Once hidden, output is no longer sent."""
        async def run():
            shown = _Shown()
            shown.view.show()
            shown.view.hide()
            shown.write("x")
            shown.model._show(b"y")  # pylint: disable=protected-access
            await asyncio.sleep(0.05)
            return shown

        assert len(asyncio.run(run()).sent) == 1
