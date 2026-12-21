"""Tests for an editor shown in the window."""

import os

import pytest

import syntax.parser_imports  # pylint: disable=unused-import

from context.context_registry import ContextRegistry
from editor_context.editor_context import create_editor_context
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace
from syntax.lexer import TokenType
from syntax.token_style import TOKEN_STYLES
from ui.remote_editor_view import RemoteEditorView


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


def _sent(shown: "_Shown", message_type: str) -> list[dict]:
    """Return the messages of one type the window was sent, oldest first."""
    return [message for message in shown.sent if message["type"] == message_type]


def _read(path: str) -> str:
    with open(path, encoding="utf-8") as f:
        return f.read()


class _Shown:
    """An editor of a path, shown in a window that records what it is sent."""

    def __init__(self, mindspace: Mindspace, path: str, parameters: dict | None = None, read_only: bool = False):
        self.sent: list[dict] = []
        self.watcher = _FakeWatcher()
        self.registry = ContextRegistry()
        self.registry.register_model_factory(
            "editor", lambda info, params: create_editor_context(info, params, mindspace)
        )
        self.context_id = self.registry.open(
            "editor", path=path, title=os.path.basename(path), parameters=parameters, read_only=read_only
        )
        self.model = self.registry.get_model(self.context_id, object)
        self.view = RemoteEditorView(self.context_id, self.model, self.registry, self.watcher, "    ", self.sent.append)
        self.view.show()

    def text(self) -> str:
        return self.model.document().to_plain_text()

    def modified(self) -> bool:
        return self.registry.get(self.context_id).is_modified


class TestShow:
    """Showing an editor."""

    def test_the_text_is_sent_with_how_to_edit_it(self, mindspace):
        """The editor's text is sent with its version, language, indent and the place to show first."""
        path = _write(mindspace, "a.py", "x = 1\n")
        shown = _Shown(mindspace, path, {"line": 3, "column": 2})

        assert shown.sent[0] == {
            "type": "editor", "context_id": shown.context_id, "text": "x = 1\n", "version": 0, "read_only": False,
            "language": "Python", "indent": "    ", "line": 3, "column": 2,
        }
        assert list(shown.watcher.watched) == [path]

    def test_plain_text_is_shown_with_no_language_named(self, mindspace):
        """A plain text file is sent with an empty language, so no language is named for it."""
        path = _write(mindspace, "data.unknownext", "x\n")
        shown = _Shown(mindspace, path)

        assert shown.sent[0]["language"] == ""

    def test_a_read_only_view_is_not_watched(self, mindspace):
        """A read-only view of an earlier version does not follow the file."""
        path = _write(mindspace, "a.py", "now\n")
        shown = _Shown(mindspace, path, {"content": "before\n"}, read_only=True)

        assert (shown.sent[0]["text"], shown.sent[0]["read_only"]) == ("before\n", True)
        assert shown.watcher.watched == {}

    def test_hiding_stops_watching_and_detaches(self, mindspace):
        """Once hidden, the file is not watched and the model has no view."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "x\n"))
        shown.view.hide()

        assert shown.watcher.watched == {}
        assert shown.model.get_cursor_info() == {"line": 1, "column": 1, "has_selection": False}


class TestEdits:
    """Edits the user makes in the window."""

    def test_an_edit_changes_the_document_and_marks_it_modified(self, mindspace):
        """An edit replaces the range it names, and the editor then has unsaved changes."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "hello world\n"))
        shown.view.edit(0, 6, 11, "there")

        assert shown.text() == "hello there\n"
        assert shown.modified() is True

    def test_undoing_an_edit_by_hand_clears_modified(self, mindspace):
        """Returning the text to what is saved leaves no unsaved changes."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "abc"))
        shown.view.edit(0, 3, 3, "d")
        shown.view.edit(0, 3, 4, "")

        assert shown.modified() is False

    def test_an_edit_to_an_older_version_is_dropped(self, mindspace):
        """An edit made before the window received newer text no longer applies, and is dropped."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        shown.view.apply_unified_diff("--- a/a.py\n+++ b/a.py\n@@ -1 +1 @@\n-one\n+two\n")
        shown.view.edit(0, 0, 0, "x")

        assert shown.text() == "two\n"

    def test_an_edit_outside_the_text_sends_the_text_again(self, mindspace):
        """An edit that does not fit the document means the window is out of step, so it is sent the text."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "abc"))
        shown.view.edit(0, 2, 10, "x")

        assert shown.text() == "abc"
        assert shown.sent[-1] == {"type": "editor_text", "context_id": shown.context_id, "text": "abc", "version": 1}

    def test_a_read_only_view_is_not_edited(self, mindspace):
        """A read-only view ignores edits."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "now"), {"content": "before"}, read_only=True)
        shown.view.edit(0, 0, 0, "x")

        assert shown.text() == "before"


class TestServerChanges:
    """Changes that start on the server."""

    def test_an_ai_diff_is_sent_as_a_new_version(self, mindspace):
        """A diff applied by the AI changes the document and is sent to the window as new text."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "one\n"))

        result = shown.model.apply_diff("--- a/a.py\n+++ b/a.py\n@@ -1 +1 @@\n-one\n+two\n")

        assert result["success"] is True
        assert _sent(shown, "editor_text")[-1] == {
            "type": "editor_text", "context_id": shown.context_id, "text": "two\n", "version": 1,
        }
        assert shown.modified() is True

    def test_a_diff_that_does_not_apply_changes_nothing(self, mindspace):
        """A diff that does not match leaves the document and the window as they were."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "one\n"))

        result = shown.model.apply_diff("--- a/a.py\n+++ b/a.py\n@@ -1 +1 @@\n-zzz\n+two\n")

        assert result["success"] is False
        assert [message["type"] for message in shown.sent] == ["editor", "editor_highlight"]

    def test_a_file_changed_on_disk_is_loaded_again(self, mindspace):
        """A file changed outside the editor is loaded again when there are no unsaved changes."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        _write(mindspace, "a.py", "changed\n")
        shown.watcher.watched[path](path)

        assert shown.text() == "changed\n"
        assert _sent(shown, "editor_text")[-1]["text"] == "changed\n"
        assert shown.modified() is False

    def test_unsaved_changes_are_never_overwritten_by_the_file(self, mindspace):
        """A change on disk does not replace edits the user has not saved."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        shown.view.edit(0, 0, 0, "my ")
        _write(mindspace, "a.py", "changed\n")
        shown.watcher.watched[path](path)

        assert shown.text() == "my one\n"

    def test_a_renamed_file_keeps_its_text_and_is_watched_where_it_is_now(self, mindspace):
        """When the file is renamed, the editor keeps its text and edits, watches the new path, and saves there."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        shown.view.edit(0, 0, 0, "my ")
        new_path = os.path.join(mindspace.mindspace_path(), "b.py")
        os.rename(path, new_path)
        shown.model.document().set_path(new_path)
        shown.watcher.watched[path](path)

        assert shown.text() == "my one\n"
        assert list(shown.watcher.watched) == [new_path]
        assert shown.view.save() is None
        assert _read(new_path) == "my one\n"
        assert not os.path.exists(path)

    def test_the_cursor_is_moved_in_the_window(self, mindspace):
        """Moving to a line asks the window to move its cursor there."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "a\nb\n"))
        shown.model.goto_line(2, 1)

        assert shown.sent[-1] == {"type": "editor_goto", "context_id": shown.context_id, "line": 2, "column": 1}


class TestHighlighting:
    """The colours the window is sent."""

    def test_showing_sends_every_lines_colours(self, mindspace):
        """Showing an editor sends the colours of every line, replacing any the window held."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "def f():\n    pass\n"))
        highlight = _sent(shown, "editor_highlight")[0]

        assert (highlight["reset"], highlight["start"], highlight["removed"], len(highlight["lines"])) == (True, 0, 0, 3)
        assert highlight["lines"][0][0] == [3, TOKEN_STYLES[TokenType.KEYWORD]]

    def test_an_edit_sends_the_colours_of_the_lines_it_changed(self, mindspace):
        """An edit in the window sends the colours of the changed lines only."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "a = 1\nb = 2\nc = 3\n"))
        shown.view.edit(0, 6, 6, "x = 0\n")
        highlight = _sent(shown, "editor_highlight")[-1]

        assert (highlight["reset"], highlight["start"], highlight["removed"], len(highlight["lines"])) == (False, 1, 0, 1)

    def test_new_text_from_the_server_is_followed_by_its_colours(self, mindspace):
        """Text the server sends is followed by the colours of the lines that changed."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "one\n"))
        shown.model.apply_diff("--- a/a.py\n+++ b/a.py\n@@ -1 +1 @@\n-one\n+'two'\n")

        assert shown.sent[-1]["type"] == "editor_highlight"
        assert shown.sent[-1]["lines"] == [[[5, TOKEN_STYLES[TokenType.STRING]]]]

    def test_a_file_in_no_known_language_is_coloured_as_text(self, mindspace):
        """A file whose extension names no language is still sent colours, as plain text."""
        shown = _Shown(mindspace, _write(mindspace, "notes.unknownext", "hello"))

        assert len(_sent(shown, "editor_highlight")[0]["lines"]) == 1


class TestSaving:
    """Saving the editor."""

    def test_saving_writes_the_file_and_records_it(self, mindspace):
        """Saving writes the text to the file, records it in the journal, and clears modified."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        shown.view.edit(0, 0, 3, "two")

        assert shown.view.save() is None
        assert _read(path) == "two\n"
        assert shown.modified() is False
        entries = mindspace.file_journal().all_entries()
        assert entries[-1].actor == JournalActor.HUMAN
        assert list(shown.watcher.watched) == [path]

    def test_an_ai_save_is_recorded_as_the_ai(self, mindspace):
        """A save made for a conversation is attributed to the AI."""
        path = _write(mindspace, "a.py", "one\n")
        shown = _Shown(mindspace, path)
        shown.view.edit(0, 0, 3, "two")

        assert shown.model.save(JournalActor.AI, "conv") is True
        assert mindspace.file_journal().all_entries()[-1].actor == JournalActor.AI

    def test_a_read_only_view_cannot_be_saved(self, mindspace):
        """A read-only view says why it cannot be saved."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "now"), {"content": "before"}, read_only=True)

        assert shown.view.save() == "This is a read-only view and cannot be saved"

    def test_an_untitled_editor_cannot_be_saved_yet(self, mindspace):
        """An editor with no file says it cannot be saved from the window."""
        shown = _Shown(mindspace, "")

        assert shown.view.save() == "This window cannot save a file that has no name yet"


class TestCursor:
    """What the window reports of its cursor."""

    def test_the_reported_cursor_and_selection_are_what_the_ai_sees(self, mindspace):
        """The cursor and selection the window reports are returned to the AI."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "abc\n"))
        cursor = {"line": 1, "column": 2, "has_selection": True, "selected_text": "bc"}
        shown.view.report_cursor(cursor)

        assert shown.model.get_cursor_info() == cursor
        assert shown.model.get_selected_text() == "bc"

    def test_editor_info_names_the_language(self, mindspace):
        """The editor's information names the file's language and its state."""
        shown = _Shown(mindspace, _write(mindspace, "a.py", "abc\ndef"))
        info = shown.model.get_editor_info()

        assert (info["language"], info["is_modified"], info["read_only"], info["line_count"]) == (
            "Python", False, False, 2,
        )
