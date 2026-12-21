"""Tests for making, renaming, duplicating and deleting files from the window's Files panel."""

import asyncio
import os

import pytest

from editor_context.editor_context import EditorContext, create_editor_context
from mindspace.journal_entry import JournalEntry
from mindspace.mindspace import Mindspace
from ui.file_actions import FileActions
from ui.ui_tabs import UITabs


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace whose editors are built by their factory."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    model.contexts().register_model_factory(
        "editor", lambda info, parameters: create_editor_context(info, parameters, model)
    )
    yield model

    model.close_mindspace()


def _act(mindspace: Mindspace, action: str, path: str, **data) -> list[dict]:
    """Carry out an action, returning what was sent to the window."""
    sent: list[dict] = []

    async def run():
        FileActions(mindspace, UITabs(mindspace), sent.append).act(action, path, data)

    asyncio.run(run())
    return sent


def _path(mindspace: Mindspace, *parts: str) -> str:
    return os.path.join(mindspace.mindspace_path(), *parts)


def _write(mindspace: Mindspace, name: str, text: str) -> str:
    path = _path(mindspace, name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)

    return path


def _read(path: str) -> str:
    with open(path, encoding="utf-8") as f:
        return f.read()


def _undo_last(mindspace: Mindspace) -> None:
    """Undo the newest change in the journal, with the rest of its group, as the Journal panel's Revert does."""
    entries = mindspace.file_journal().all_entries()
    last = entries[-1]
    group: list[JournalEntry] = [entry for entry in entries if entry.group == last.group] if last.group else [last]
    result = mindspace.revert_journal_entries(group)
    assert not result.failed_outcomes()


class TestMaking:
    """New files and folders."""

    def test_a_new_file_is_made_opened_and_can_be_undone(self, mindspace):
        """A new file is empty, opens in an editor, and undoing it removes it."""
        os.makedirs(_path(mindspace, "docs"))
        _act(mindspace, "new_file", "docs", name="notes.md")
        path = _path(mindspace, "docs", "notes.md")

        assert _read(path) == ""
        assert [info.path for info in mindspace.contexts().list_all()] == [os.path.realpath(path)]
        _undo_last(mindspace)
        assert not os.path.exists(path)

    def test_a_new_folder_is_made_and_can_be_undone(self, mindspace):
        """A new folder is made in the mindspace, and undoing it removes it."""
        _act(mindspace, "new_folder", "", name="src")

        assert os.path.isdir(_path(mindspace, "src"))
        _undo_last(mindspace)
        assert not os.path.exists(_path(mindspace, "src"))

    def test_a_name_already_taken_is_refused(self, mindspace):
        """Nothing is made over something already there, and nothing is recorded."""
        _write(mindspace, "a.txt", "keep")
        count = len(mindspace.file_journal().all_entries())
        with pytest.raises(ValueError, match="already exists"):
            _act(mindspace, "new_file", "", name="a.txt")

        assert _read(_path(mindspace, "a.txt")) == "keep"
        assert len(mindspace.file_journal().all_entries()) == count


    @pytest.mark.skipif(os.name == "nt" or os.geteuid() == 0, reason="needs a folder its owner cannot write to")
    def test_a_creation_that_fails_is_not_left_recorded(self, mindspace):
        """If a file cannot be made, the journal does not claim it was."""
        folder = _path(mindspace, "locked")
        os.makedirs(folder)
        count = len(mindspace.file_journal().all_entries())
        os.chmod(folder, 0o500)
        try:
            with pytest.raises(ValueError, match="Could not make"):
                _act(mindspace, "new_file", "locked", name="a.txt")

        finally:
            os.chmod(folder, 0o700)

        assert len(mindspace.file_journal().all_entries()) == count


class TestRenaming:
    """Renaming files and folders."""

    def test_a_file_is_renamed_its_tab_follows_and_it_can_be_undone(self, mindspace):
        """A renamed file keeps its content, a tab showing it follows with its editor, and undoing puts it back."""
        old = _write(mindspace, "a.txt", "hello")
        UITabs(mindspace).open_path(old, "editor", False)
        _act(mindspace, "rename", "a.txt", name="b.txt")
        new = _path(mindspace, "b.txt")

        assert _read(new) == "hello"
        [info] = mindspace.contexts().list_all()
        assert info.path == os.path.realpath(new)
        editor = mindspace.contexts().get_model(info.context_id, EditorContext)
        assert editor.document().path() == os.path.realpath(new)
        _undo_last(mindspace)
        assert _read(old) == "hello"
        assert not os.path.exists(new)

    def test_changing_an_extension_is_confirmed_first(self, mindspace):
        """A rename that changes a file's extension asks first, and is made once confirmed."""
        _write(mindspace, "a.txt", "x")
        sent = _act(mindspace, "rename", "a.txt", name="a.md")

        assert sent == [{
            "type": "file_confirm", "action": "rename", "path": "a.txt", "name": "a.md",
            "old_extension": ".txt", "new_extension": ".md",
        }]
        assert os.path.exists(_path(mindspace, "a.txt"))
        _act(mindspace, "rename", "a.txt", name="a.md", confirmed=True)
        assert os.path.exists(_path(mindspace, "a.md"))

    def test_a_folder_is_renamed_with_what_is_in_it(self, mindspace):
        """A renamed folder keeps what is in it."""
        _write(mindspace, "docs/a.txt", "x")
        _act(mindspace, "rename", "docs", name="notes")

        assert os.path.isfile(_path(mindspace, "notes", "a.txt"))

    def test_renaming_onto_another_file_is_refused(self, mindspace):
        """A file is not renamed over another."""
        _write(mindspace, "a.txt", "a")
        _write(mindspace, "b.txt", "b")
        with pytest.raises(ValueError, match="already exists"):
            _act(mindspace, "rename", "a.txt", name="b.txt")

        assert _read(_path(mindspace, "b.txt")) == "b"


class TestMoving:
    """Moving files and folders into another folder, as by dragging them in the Files panel."""

    def test_a_move_is_confirmed_first(self, mindspace):
        """Moving asks the window first, naming the item and the folder, and moves nothing until confirmed."""
        _write(mindspace, "a.txt", "x")
        os.makedirs(_path(mindspace, "docs"))
        sent = _act(mindspace, "move", "a.txt", target="docs")

        assert sent == [{"type": "file_confirm", "action": "move", "path": "a.txt", "target": "docs", "name": "a.txt", "kind": "file"}]
        assert os.path.isfile(_path(mindspace, "a.txt"))

    def test_a_moved_file_keeps_its_tab_and_can_be_undone(self, mindspace):
        """A moved file keeps its content, a tab showing it follows, and undoing puts it back."""
        old = _write(mindspace, "a.txt", "hello")
        os.makedirs(_path(mindspace, "docs"))
        UITabs(mindspace).open_path(old, "editor", False)
        _act(mindspace, "move", "a.txt", target="docs", confirmed=True)
        new = _path(mindspace, "docs", "a.txt")

        assert _read(new) == "hello"
        [info] = mindspace.contexts().list_all()
        assert info.path == os.path.realpath(new)
        _undo_last(mindspace)
        assert _read(old) == "hello"
        assert not os.path.exists(new)

    def test_a_folder_is_moved_with_what_is_in_it(self, mindspace):
        """A moved folder keeps what is in it."""
        _write(mindspace, "notes/a.txt", "x")
        os.makedirs(_path(mindspace, "archive"))
        _act(mindspace, "move", "notes", target="archive", confirmed=True)

        assert os.path.isfile(_path(mindspace, "archive", "notes", "a.txt"))

    def test_a_folder_is_not_moved_into_itself(self, mindspace):
        """A folder cannot be moved into a folder inside it."""
        _write(mindspace, "notes/inner/a.txt", "x")
        with pytest.raises(ValueError, match="into itself"):
            _act(mindspace, "move", "notes", target="notes/inner", confirmed=True)

    def test_a_move_onto_another_item_is_refused(self, mindspace):
        """Nothing is moved over an item of the same name in the folder."""
        _write(mindspace, "a.txt", "a")
        _write(mindspace, "docs/a.txt", "b")
        with pytest.raises(ValueError, match="already exists"):
            _act(mindspace, "move", "a.txt", target="docs", confirmed=True)

        assert _read(_path(mindspace, "docs", "a.txt")) == "b"

    def test_nothing_is_moved_into_humbugs_own_folder(self, mindspace):
        """The .humbug folder is never a place to move to."""
        _write(mindspace, "a.txt", "a")
        with pytest.raises(ValueError):
            _act(mindspace, "move", "a.txt", target=".humbug", confirmed=True)

    def test_moving_into_the_folder_it_is_in_does_nothing(self, mindspace):
        """Dropping an item on its own folder neither asks nor moves."""
        _write(mindspace, "docs/a.txt", "a")

        assert not _act(mindspace, "move", "docs/a.txt", target="docs")
        assert os.path.isfile(_path(mindspace, "docs", "a.txt"))


class TestCopyingIn:
    """Copying in files and folders dragged into the Files panel from outside Humbug."""

    def test_a_file_from_outside_is_copied_into_a_folder_and_can_be_undone(self, mindspace, tmp_path):
        """A dropped file is copied, leaving the original, and undoing the copy removes it."""
        outside = tmp_path / "outside.txt"
        outside.write_text("hello", encoding="utf-8")
        os.makedirs(_path(mindspace, "docs"))
        _act(mindspace, "copy_in", "docs", sources=[str(outside)])

        assert _read(_path(mindspace, "docs", "outside.txt")) == "hello"
        assert outside.exists()
        _undo_last(mindspace)
        assert not os.path.exists(_path(mindspace, "docs", "outside.txt"))

    def test_a_folder_from_outside_is_copied_with_what_is_in_it_and_undone_as_a_whole(self, mindspace, tmp_path):
        """A dropped folder is copied with its folders and files, and one undo removes all of it."""
        (tmp_path / "project" / "src").mkdir(parents=True)
        (tmp_path / "project" / "README.md").write_text("# P", encoding="utf-8")
        (tmp_path / "project" / "src" / "app.py").write_text("x = 1", encoding="utf-8")
        _act(mindspace, "copy_in", "", sources=[str(tmp_path / "project")])

        assert _read(_path(mindspace, "project", "src", "app.py")) == "x = 1"
        _undo_last(mindspace)
        assert not os.path.exists(_path(mindspace, "project"))

    def test_nothing_is_copied_over_what_is_already_there(self, mindspace, tmp_path):
        """A dropped file whose name is taken in the folder is refused, and the file there is kept."""
        outside = tmp_path / "notes.md"
        outside.write_text("new", encoding="utf-8")
        _write(mindspace, "notes.md", "old")
        with pytest.raises(ValueError, match="already exists"):
            _act(mindspace, "copy_in", "", sources=[str(outside)])

        assert _read(_path(mindspace, "notes.md")) == "old"

    def test_nothing_is_copied_into_humbugs_own_folder(self, mindspace, tmp_path):
        """The .humbug folder is never a place to copy to."""
        outside = tmp_path / "a.txt"
        outside.write_text("a", encoding="utf-8")
        with pytest.raises(ValueError):
            _act(mindspace, "copy_in", ".humbug", sources=[str(outside)])

    def test_a_folder_is_not_copied_into_itself(self, mindspace):
        """A folder of the mindspace dropped into a folder inside it is refused."""
        os.makedirs(_path(mindspace, "docs", "inner"))
        with pytest.raises(ValueError, match="into itself"):
            _act(mindspace, "copy_in", "docs/inner", sources=[_path(mindspace, "docs")])

    def test_only_full_paths_are_copied_in(self, mindspace):
        """A source given relative to somewhere is refused."""
        with pytest.raises(ValueError):
            _act(mindspace, "copy_in", "", sources=["relative.txt"])


class TestDuplicating:
    """Duplicating files."""

    def test_a_copy_is_named_as_the_qt_desktop_names_it_and_can_be_undone(self, mindspace):
        """A copy is "name - copy", then "name - copy (2)", and undoing one removes it."""
        _write(mindspace, "a.txt", "hello")
        _act(mindspace, "duplicate", "a.txt")
        _act(mindspace, "duplicate", "a.txt")

        assert _read(_path(mindspace, "a - copy.txt")) == "hello"
        assert os.path.exists(_path(mindspace, "a - copy (2).txt"))
        _undo_last(mindspace)
        assert not os.path.exists(_path(mindspace, "a - copy (2).txt"))

    def test_a_folder_is_not_duplicated(self, mindspace):
        """Only files are duplicated."""
        os.makedirs(_path(mindspace, "docs"))
        with pytest.raises(ValueError, match="Only a file"):
            _act(mindspace, "duplicate", "docs")


class TestDeleting:
    """Deleting files and folders."""

    def test_deleting_is_confirmed_then_closes_tabs_and_can_be_undone(self, mindspace):
        """Deleting asks first; then the file is gone, its tab closed, and undoing brings it back."""
        path = _write(mindspace, "a.txt", "hello")
        UITabs(mindspace).open_path(path, "editor", False)
        sent = _act(mindspace, "delete", "a.txt")

        assert sent == [{"type": "file_confirm", "action": "delete", "path": "a.txt", "name": "a.txt", "kind": "file"}]
        assert os.path.exists(path)
        _act(mindspace, "delete", "a.txt", confirmed=True)
        assert not os.path.exists(path)
        assert mindspace.contexts().list_all() == []
        _undo_last(mindspace)
        assert _read(path) == "hello"

    def test_an_empty_folder_is_confirmed_as_a_folder(self, mindspace):
        """Deleting an empty folder asks about a folder, not a file."""
        os.makedirs(_path(mindspace, "empty"))
        assert _act(mindspace, "delete", "empty") == [
            {"type": "file_confirm", "action": "delete", "path": "empty", "name": "empty", "kind": "folder"}
        ]

    def test_a_folder_that_is_not_empty_is_not_deleted(self, mindspace):
        """Only an empty folder can be deleted."""
        _write(mindspace, "docs/a.txt", "x")
        with pytest.raises(ValueError, match="not empty"):
            _act(mindspace, "delete", "docs", confirmed=True)

        assert os.path.exists(_path(mindspace, "docs", "a.txt"))


class TestBoundaries:
    """What the actions refuse to touch."""

    @pytest.mark.parametrize("action, path", [
        ("delete", "../outside.txt"),
        ("delete", ".humbug/settings.json"),
        ("rename", ".humbug"),
        ("delete", ""),
        ("rename", ""),
        ("delete", "missing.txt"),
    ])
    def test_paths_outside_the_mindspace_in_humbug_or_the_mindspace_itself_are_refused(self, mindspace, action, path):
        """Nothing outside the mindspace, in .humbug, or the mindspace itself is changed."""
        with pytest.raises(ValueError):
            _act(mindspace, action, path, name="x", confirmed=True)

        assert os.path.exists(_path(mindspace, ".humbug", "settings.json"))

    @pytest.mark.parametrize("name", ["", "  ", ".", "..", "a/b", "a\\\\b"])
    def test_names_that_name_another_folder_are_refused(self, mindspace, name):
        """A name must name one thing in the folder."""
        with pytest.raises(ValueError, match="cannot be used as a name"):
            _act(mindspace, "new_file", "", name=name)

    def test_an_unknown_action_is_refused(self, mindspace):
        """Only the panel's actions are done."""
        _write(mindspace, "a.txt", "x")
        with pytest.raises(ValueError, match="Unknown file action"):
            _act(mindspace, "shred", "a.txt")
