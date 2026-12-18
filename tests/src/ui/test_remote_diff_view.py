"""Tests for a diff shown in the window."""

import pytest

from diff_context.diff_context import DiffContext
from diff_context.diff_loader import DiffLoad
from diff_context.diff_row import DiffRow, DiffRowType, DiffViewMode
from ui import remote_diff_view as remote_diff_view_module
from ui.remote_diff_view import RemoteDiffView, encode_row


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


class _Fixture:
    """A view of a diff, with the messages it sends and the loads it asks for."""

    def __init__(self, monkeypatch, load: DiffLoad, initial_line: int | None = None, journal_sequence: int | None = None):
        self.load = load
        self.loads: list[tuple] = []
        self.sent: list[dict] = []
        self.watcher = _FakeWatcher()
        self.model = DiffContext("d1", "/m/notes.txt", journal_sequence=journal_sequence, initial_line=initial_line)
        self.mindspace = object()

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


class TestEncodeRow:
    """Rows as the window receives them."""

    def test_a_row_is_its_type_texts_and_line_numbers(self):
        """Each row is a list of its type name, both texts, and both line numbers."""
        assert [encode_row(row) for row in ROWS] == [
            ["context", "one", "one", 1, 1],
            ["changed", "two", "TWO", 2, 2],
            ["removed", "gone", "", 3, None],
            ["added", "", "new", None, 3],
        ]


class TestShow:
    """Showing a diff."""

    def test_sends_the_rows_and_the_line_to_show_first(self, shown):
        """The window is sent the diff's side-by-side rows and the line it was opened at."""
        assert shown.loads == [("/m/notes.txt", 7, shown.mindspace, DiffViewMode.SIDE_BY_SIDE)]
        assert shown.sent == [{
            "type": "diff",
            "context_id": "d1",
            "rows": [encode_row(row) for row in ROWS],
            "message": None,
            "initial_line": 2,
        }]

    def test_attaches_to_the_model(self, shown):
        """While shown, the model's scroll requests reach the window."""
        assert shown.model.scroll_to_line(3) is True
        assert shown.sent[-1] == {"type": "diff_scroll", "context_id": "d1", "line": 3}

    def test_a_change_to_the_file_sends_the_diff_again(self, shown):
        """When the file changes the diff is sent again, keeping the window's place."""
        shown.watcher.watched["/m/notes.txt"]("/m/notes.txt")

        assert len(shown.sent) == 2
        assert shown.sent[1]["initial_line"] is None

    def test_a_message_is_sent_in_place_of_rows(self, monkeypatch):
        """A diff with nothing to show sends its message, and cannot be scrolled."""
        fixture = _Fixture(monkeypatch, DiffLoad(rows=[], message="No differences"))
        fixture.view.show()

        assert fixture.sent[0]["rows"] == []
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
