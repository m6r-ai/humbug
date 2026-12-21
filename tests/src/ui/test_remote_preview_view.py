"""Tests for a preview shown in the window."""

import os

import pytest

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

from mindspace.mindspace import Mindspace
from preview_context.preview_content import PreviewContent, PreviewContentType
from preview_context.preview_context import PreviewContext
from ui.remote_preview_view import RemotePreviewView, encode_block


class _FakeWatcher:
    """Records what is watched."""

    def __init__(self) -> None:
        self.watched: dict = {}

    def watch_file(self, path, callback) -> None:
        self.watched[path] = callback

    def unwatch_file(self, path, callback) -> None:
        assert self.watched.pop(path) == callback


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace model with a real mindspace open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _write(mindspace: Mindspace, name: str, text: str) -> str:
    path = os.path.join(mindspace.mindspace_path(), name)
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)

    return path


class _Shown:
    """A preview of a path, shown in a window that records what it is sent."""

    def __init__(self, mindspace: Mindspace, path: str, initial_line: int | None = None) -> None:
        self.sent: list[dict] = []
        self.watcher = _FakeWatcher()
        self.model = PreviewContext("p1", path, PreviewContent(mindspace), initial_line=initial_line)
        self.view = RemotePreviewView("p1", self.model, self.watcher, self.sent.append)
        self.view.show()


class TestEncodeBlock:
    """Blocks as the window receives them."""

    def test_markdown_is_sent_parsed(self):
        """A Markdown block is sent as its tree."""
        block = encode_block(PreviewContentType.MARKDOWN_PREVIEW, "# Hi\n", "/m/a.md", True)

        assert block["kind"] == "markdown"
        assert block["source"] is True
        assert block["tree"]["children"][0]["kind"] == "heading"

    def test_a_file_is_sent_as_its_text(self):
        """A file block is sent as plain text."""
        assert encode_block(PreviewContentType.FILE, "x = 1\n", "/m/a.py", False) == {
            "kind": "file", "text": "x = 1\n", "source": False,
        }


class TestShow:
    """Showing a preview."""

    def test_a_markdown_file_is_sent_as_its_source_block(self, mindspace):
        """A Markdown file is sent as one block, marked as the file's own lines, with the line to show first."""
        shown = _Shown(mindspace, _write(mindspace, "notes.md", "# Notes\n"), initial_line=3)
        message = shown.sent[0]

        assert (message["type"], message["context_id"], message["message"], message["initial_line"]) == (
            "preview", "p1", None, 3,
        )
        assert [(block["kind"], block["source"]) for block in message["blocks"]] == [("markdown", True)]

    def test_a_file_with_notes_has_its_own_lines_last(self, mindspace):
        """A file's companion notes come first, and only the file itself is its source block."""
        path = _write(mindspace, "code.py", "x = 1\n")
        _write(mindspace, "code.py.md", "Some notes\n")
        shown = _Shown(mindspace, path)

        blocks = shown.sent[0]["blocks"]
        assert [block["source"] for block in blocks] == [False, False, True]
        assert blocks[-1] == {"kind": "file", "text": "x = 1\n", "source": True}

    def test_a_folder_has_no_source_block(self, mindspace):
        """A folder's listing is not a file's lines, so it cannot be scrolled to a line."""
        shown = _Shown(mindspace, mindspace.mindspace_path())

        assert all(not block["source"] for block in shown.sent[0]["blocks"])
        assert shown.model.scroll_to_line(1) is False

    def test_a_missing_path_sends_a_message(self, mindspace):
        """A path that cannot be read is sent as a message with no blocks."""
        shown = _Shown(mindspace, os.path.join(mindspace.mindspace_path(), "missing.md"))
        message = shown.sent[0]

        assert message["blocks"] == []
        assert "does not exist" in message["message"]

    def test_watches_every_file_the_content_comes_from(self, mindspace):
        """The file and its notes are both watched, and a change to either sends the content again."""
        path = _write(mindspace, "code.py", "x = 1\n")
        notes = _write(mindspace, "code.py.md", "Some notes\n")
        shown = _Shown(mindspace, path)

        assert set(shown.watcher.watched) == {path, notes}
        _write(mindspace, "code.py", "x = 2\n")
        shown.watcher.watched[path](path)

        assert len(shown.sent) == 2
        assert shown.sent[1]["blocks"][-1]["text"] == "x = 2\n"
        assert shown.sent[1]["initial_line"] is None

    def test_notes_removed_are_no_longer_watched(self, mindspace):
        """When the content stops depending on a file, that file stops being watched."""
        path = _write(mindspace, "code.py", "x = 1\n")
        notes = _write(mindspace, "code.py.md", "Some notes\n")
        shown = _Shown(mindspace, path)
        os.remove(notes)
        shown.watcher.watched[notes](notes)

        assert set(shown.watcher.watched) == {path}


class TestScrolling:
    """The model's scroll requests."""

    def test_a_line_is_passed_to_the_window(self, mindspace):
        """A line of the previewed file is sent to the window to bring into view."""
        shown = _Shown(mindspace, _write(mindspace, "notes.md", "# Notes\n"))

        assert shown.model.scroll_to_line(4) is True
        assert shown.sent[-1] == {"type": "preview_scroll_line", "context_id": "p1", "line": 4}

    def test_a_block_is_passed_to_the_window(self, mindspace):
        """A content position is sent to the window as the block holding it."""
        shown = _Shown(mindspace, _write(mindspace, "notes.md", "# Notes\n"))

        assert shown.model.scroll_to(0, 0, 5, "top") is True
        assert shown.sent[-1] == {"type": "preview_scroll_block", "context_id": "p1", "block": 0, "viewport": "top"}

    def test_a_block_out_of_range_is_refused(self, mindspace):
        """A block the content does not have cannot be scrolled to."""
        shown = _Shown(mindspace, _write(mindspace, "notes.md", "# Notes\n"))

        assert shown.view.scroll_to_content_position(1, 0, 0, "top") is False


class TestHide:
    """Hiding a preview."""

    def test_detaches_and_stops_watching(self, mindspace):
        """Once hidden, nothing is watched and the model has no view."""
        shown = _Shown(mindspace, _write(mindspace, "notes.md", "# Notes\n"))
        shown.view.hide()

        assert shown.watcher.watched == {}
        assert shown.model.scroll_to_line(1) is False
