"""Tests for a diff shown in the window."""

import pytest

import syntax.parser_imports  # pylint: disable=unused-import

from diff_context.diff_context import DiffContext
from diff_context.diff_loader import DiffLoad
from diff_context.diff_row import DiffRow, DiffRowType, DiffViewMode
from mindspace.mindspace_settings import MindspaceSettings
from syntax.programming_language_utils import ProgrammingLanguageUtils
from ui import remote_diff_view as remote_diff_view_module
from ui.remote_diff_view import RemoteDiffView, colour, diff_sides


ROWS = [
    DiffRow(DiffRowType.CONTEXT, "one", "one", 1, 1),
    DiffRow(DiffRowType.CHANGED, "two", "TWO", 2, 2),
    DiffRow(DiffRowType.REMOVED, "gone", "", 3, None),
    DiffRow(DiffRowType.ADDED, "", "new", None, 3),
]


class _FakeWatcher:
    """Records what is watched."""

    def __init__(self) -> None:
        self.watched: dict = {}

    def watch_file(self, path, callback) -> None:
        self.watched[path] = callback

    def unwatch_file(self, path, callback) -> None:
        assert self.watched.pop(path) == callback


class _Mindspace:
    """A mindspace whose settings lay its diffs out side by side or not."""

    def __init__(self, side_by_side: bool) -> None:
        self._settings = MindspaceSettings(enabled_tools={}, diff_side_by_side=side_by_side)

    def settings(self) -> MindspaceSettings:
        return self._settings


class _Fixture:
    """A view of a diff, with the messages it sends and the loads it asks for."""

    def __init__(
        self,
        monkeypatch,
        load: DiffLoad,
        initial_line: int | None = None,
        journal_sequence: int | None = None,
        side_by_side: bool = False,
    ):
        self.load = load
        self.loads: list[tuple] = []
        self.sent: list[dict] = []
        self.watcher = _FakeWatcher()
        self.model = DiffContext("d1", "/m/notes.txt", journal_sequence=journal_sequence, initial_line=initial_line)
        self.mindspace = _Mindspace(side_by_side)

        def fake_load(path, sequence, mindspace, mode):
            self.loads.append((path, sequence, mindspace, mode))
            return self.load

        monkeypatch.setattr(remote_diff_view_module, "load_diff", fake_load)
        self.view = RemoteDiffView("d1", "/m/notes.txt", self.model, self.mindspace, self.watcher, self.sent.append)


@pytest.fixture
def shown(monkeypatch):
    fixture = _Fixture(monkeypatch, DiffLoad(rows=ROWS, message=None), initial_line=2, journal_sequence=7)
    fixture.view.show()
    return fixture


class TestDiffSides:
    """The two versions a diff compares."""

    def test_each_version_is_its_sides_lines_in_order(self):
        """The old version holds the left lines, the new one the right, each without the other's gaps."""
        assert diff_sides(ROWS) == ("one\ntwo\ngone", "one\nTWO\nnew")

    def test_no_rows_is_two_empty_versions(self):
        """A diff with no rows compares nothing."""
        assert diff_sides([]) == ("", "")


class TestColour:
    """A version's colours."""

    def test_a_version_is_coloured_by_its_files_language(self):
        """A Python file's lines are coloured in more than one style, with runs covering each line."""
        lines = colour("/m/a.py", "x = 1\nprint(x)")

        assert [sum(length for length, _ in line) for line in lines] == [5, 8]
        assert len({style for line in lines for _, style in line}) > 1


class TestShow:
    """Showing a diff."""

    def test_sends_both_versions_their_colours_and_the_line_to_show_first(self, shown):
        """The window is sent the two versions compared, coloured, and the line it was opened at."""
        assert shown.loads == [("/m/notes.txt", 7, shown.mindspace, DiffViewMode.SIDE_BY_SIDE)]
        assert shown.sent == [{
            "type": "diff",
            "context_id": "d1",
            "language": ProgrammingLanguageUtils.get_display_name(ProgrammingLanguageUtils.from_file_extension("/m/notes.txt")),
            "old_text": "one\ntwo\ngone",
            "new_text": "one\nTWO\nnew",
            "old_colours": colour("/m/notes.txt", "one\ntwo\ngone"),
            "new_colours": colour("/m/notes.txt", "one\nTWO\nnew"),
            "message": None,
            "initial_line": 2,
            "side_by_side": False,
        }]

    def test_a_diff_is_laid_out_as_the_mindspace_says(self, monkeypatch):
        """The mindspace's diff setting says whether a diff is first shown side by side."""
        fixture = _Fixture(monkeypatch, DiffLoad(rows=ROWS, message=None), side_by_side=True)
        fixture.view.show()

        assert fixture.sent[0]["side_by_side"] is True

    def test_attaches_to_the_model(self, shown):
        """While shown, the model's scroll requests reach the window."""
        assert shown.model.scroll_to_line(3) is True
        assert shown.sent[-1] == {"type": "diff_scroll", "context_id": "d1", "line": 3}

    def test_a_change_to_the_file_sends_the_diff_again(self, shown):
        """When the file changes the diff is sent again, keeping the window's place."""
        shown.watcher.watched["/m/notes.txt"]("/m/notes.txt")

        assert len(shown.sent) == 2
        assert shown.sent[1]["initial_line"] is None

    def test_a_message_is_sent_in_place_of_versions(self, monkeypatch):
        """A diff with nothing to show sends its message, and cannot be scrolled."""
        fixture = _Fixture(monkeypatch, DiffLoad(rows=[], message="No differences"))
        fixture.view.show()

        assert (fixture.sent[0]["old_text"], fixture.sent[0]["new_text"]) == ("", "")
        assert fixture.sent[0]["new_colours"] == []
        assert fixture.sent[0]["message"] == "No differences"
        assert fixture.model.scroll_to_line(1) is False
        assert len(fixture.sent) == 1


class TestHide:
    """Hiding a diff."""

    def test_detaches_and_stops_watching(self, shown):
        """Once hidden, the model has no view and the file is no longer watched."""
        shown.view.hide()

        assert shown.watcher.watched == {}
        assert shown.model.scroll_to_line(1) is False
