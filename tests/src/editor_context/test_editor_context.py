"""Tests for the editor context model and its factory."""

import os
from typing import Any

import pytest

from context.context_info import ContextInfo
from editor_context.editor_context import create_editor_context
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace model with a real mindspace open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _info(path: str, read_only: bool = False) -> ContextInfo:
    """Return the ContextInfo of an editor context."""
    return ContextInfo(
        context_id="ctx-1", context_type="editor", path=path, title="", is_modified=False, read_only=read_only,
    )


def _file(mindspace: Mindspace, text: str) -> str:
    """Write a file into the mindspace and return its absolute path."""
    path = os.path.join(mindspace.mindspace_path(), "notes.txt")
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)

    return path


class _RecordingView:
    """An editor view that records what it is asked to do."""

    def __init__(self, saved: bool = True) -> None:
        self._saved = saved
        self.saves: list[tuple[JournalActor, str]] = []
        self.gotos: list[tuple[int, int]] = []
        self.diffs: list[str] = []

    def get_cursor_info(self) -> dict[str, Any]:
        return {"line": 3, "column": 2, "has_selection": False}

    def get_selected_text(self) -> str:
        return "selected"

    def get_editor_info(self) -> dict[str, Any]:
        return {"language": "Python"}

    def goto_line(self, line: int, column: int = 1) -> None:
        self.gotos.append((line, column))

    def apply_unified_diff(self, diff_text: str) -> dict[str, Any]:
        self.diffs.append(diff_text)
        return {"success": True, "message": "", "hunks_applied": 1, "error_details": None}

    def save_for_actor(self, actor: JournalActor, conversation: str) -> bool:
        self.saves.append((actor, conversation))
        return self._saved


class TestCreateEditorContext:
    """The factory builds an editor model without any frontend."""

    def test_the_file_is_read(self, mindspace) -> None:
        """An editor opened on a file holds the file's content, unmodified."""
        context = create_editor_context(_info(_file(mindspace, "on disk\n")), {}, mindspace)

        assert context.get_text_range(None, None) == "on disk\n"
        assert not context.document().is_modified()

    def test_supplied_content_is_shown_instead_of_the_file(self, mindspace) -> None:
        """An earlier version arrives as content, and the file is not read."""
        path = _file(mindspace, "current\n")

        context = create_editor_context(_info(path, read_only=True), {"content": "earlier\n"}, mindspace)

        assert context.get_text_range(None, None) == "earlier\n"
        assert context.document().read_only()

    def test_an_untitled_editor_is_empty(self, mindspace) -> None:
        """An editor with no path starts empty."""
        context = create_editor_context(_info(""), {}, mindspace)

        assert context.get_text_range(None, None) == ""

    def test_the_position_to_show_first_is_kept(self, mindspace) -> None:
        """A line and column given when opening are kept for the view."""
        path = _file(mindspace, "a\nb\n")

        assert create_editor_context(_info(path), {"line": 2, "column": 3}, mindspace).initial_position() == (2, 3)
        assert create_editor_context(_info(path), {"line": 2}, mindspace).initial_position() == (2, 1)
        assert create_editor_context(_info(path), {}, mindspace).initial_position() is None


class TestWrite:
    """An editor's content reaches its file through the change journal."""

    def test_a_write_is_recorded_in_the_journal(self, mindspace) -> None:
        """A write records the replaced content, attributed to its actor and conversation."""
        path = _file(mindspace, "before\n")
        context = create_editor_context(_info(path), {}, mindspace)
        context.document().set_text("after\n")

        context.write_to_file(JournalActor.AI, "conversation-1")

        with open(path, encoding="utf-8") as f:
            assert f.read() == "after\n"

        entries = mindspace.file_journal().all_entries()
        assert len(entries) == 1
        assert entries[0].actor == JournalActor.AI
        assert entries[0].conversation == "conversation-1"
        assert not context.document().is_modified()

    def test_save_without_a_view_writes_through_the_journal(self, mindspace) -> None:
        """With no view attached, saving still records the change."""
        path = _file(mindspace, "before\n")
        context = create_editor_context(_info(path), {}, mindspace)
        context.document().set_text("after\n")

        assert context.save(JournalActor.AI, "conversation-1") is True
        assert len(mindspace.file_journal().all_entries()) == 1

    def test_a_read_only_view_is_not_written(self, mindspace) -> None:
        """An earlier version cannot be written back over the file."""
        path = _file(mindspace, "current\n")
        context = create_editor_context(_info(path, read_only=True), {"content": "earlier\n"}, mindspace)

        assert context.save(JournalActor.AI, "") is False

        with open(path, encoding="utf-8") as f:
            assert f.read() == "current\n"

        assert not mindspace.file_journal().all_entries()

    def test_an_untitled_editor_is_not_written(self, mindspace) -> None:
        """An editor with no path has nowhere to write."""
        context = create_editor_context(_info(""), {}, mindspace)

        with pytest.raises(ValueError):
            context.write_to_file(JournalActor.HUMAN, "")


class TestView:
    """The context acts on the view a frontend has attached."""

    def test_saving_goes_through_the_attached_view(self, mindspace) -> None:
        """With a view attached, a save is the view's, so it joins the view's own handling."""
        context = create_editor_context(_info(_file(mindspace, "x\n")), {}, mindspace)
        view = _RecordingView(saved=False)
        context.attach_view(view)

        assert context.save(JournalActor.AI, "conversation-1") is False
        assert view.saves == [(JournalActor.AI, "conversation-1")]
        assert not mindspace.file_journal().all_entries()

    def test_edits_go_through_the_attached_view(self, mindspace) -> None:
        """With a view attached, a diff is applied by the view, so it joins its undo history."""
        context = create_editor_context(_info(_file(mindspace, "x\n")), {}, mindspace)
        view = _RecordingView()
        context.attach_view(view)

        assert context.apply_diff("a diff")["success"] is True
        assert view.diffs == ["a diff"]

    def test_cursor_and_selection_come_from_the_view(self, mindspace) -> None:
        """What only a view knows is asked of it."""
        context = create_editor_context(_info(_file(mindspace, "x\n")), {}, mindspace)
        context.attach_view(_RecordingView())

        assert context.get_cursor_info()["line"] == 3
        assert context.get_selected_text() == "selected"
        assert context.get_editor_info() == {"language": "Python"}

    def test_goto_line_is_validated_then_passed_to_the_view(self, mindspace) -> None:
        """A position in the document is passed to the view; one outside it is refused."""
        context = create_editor_context(_info(_file(mindspace, "ab\ncd\n")), {}, mindspace)
        view = _RecordingView()
        context.attach_view(view)

        context.goto_line(2, 2)

        assert view.gotos == [(2, 2)]
        with pytest.raises(ValueError):
            context.goto_line(9)

    def test_a_replaced_view_cannot_detach_its_replacement(self, mindspace) -> None:
        """A view going away after another has been attached leaves the new one attached."""
        context = create_editor_context(_info(_file(mindspace, "x\n")), {}, mindspace)
        old_view = _RecordingView()
        new_view = _RecordingView()
        context.attach_view(old_view)
        context.attach_view(new_view)
        context.detach_view(old_view)

        context.goto_line(1)

        assert new_view.gotos == [(1, 1)]
        assert not old_view.gotos


def test_without_a_view_edits_change_the_document(mindspace) -> None:
    """With no view attached, a diff is applied to the document itself."""
    context = create_editor_context(_info(_file(mindspace, "one\n")), {}, mindspace)

    result = context.apply_diff("--- a\n+++ b\n@@ -1,1 +1,1 @@\n-one\n+two\n")

    assert result["success"] is True
    assert context.get_text_range(None, None) == "two\n"

