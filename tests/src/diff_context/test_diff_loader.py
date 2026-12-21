"""Tests for loading the rows a diff view shows."""

import os
import subprocess

import pytest

from diff_context.diff_loader import load_diff
from diff_context.diff_row import DiffRowType, DiffViewMode
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace
from mindspace.mindspace_settings import MindspaceSettings


def _run(args: list[str], cwd: str) -> None:
    """Run a command, raising on failure."""
    subprocess.run(args, cwd=cwd, capture_output=True, text=True, check=True)


@pytest.fixture
def mindspace(tmp_path) -> Mindspace:
    """Open a mindspace that is also a git repository with one committed file."""
    root = os.path.join(str(tmp_path), "ms")
    os.makedirs(os.path.join(root, ".humbug"))
    MindspaceSettings(enabled_tools={}).save(os.path.join(root, ".humbug", "settings.json"))
    _run(["git", "init"], cwd=root)
    _run(["git", "config", "user.email", "test@test.com"], cwd=root)
    _run(["git", "config", "user.name", "Test User"], cwd=root)
    with open(os.path.join(root, "notes.txt"), "w", encoding="utf-8") as f:
        f.write("one\ntwo\nthree\n")

    _run(["git", "add", "notes.txt"], cwd=root)
    _run(["git", "commit", "-m", "Initial commit"], cwd=root)

    opened = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    opened.open_mindspace(root)
    yield opened
    opened.close_mindspace()


def _notes(mindspace: Mindspace) -> str:
    return os.path.join(mindspace.mindspace_path(), "notes.txt")


def _write(path: str, text: str) -> None:
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)


class TestLoadDiff:
    """What a diff view is given to show."""

    def test_a_changed_file_gives_rows_pairing_each_change(self, mindspace):
        """Side by side, a changed line is one row holding both versions, between unchanged rows."""
        _write(_notes(mindspace), "one\nTWO\nthree\n")

        load = load_diff(_notes(mindspace), None, mindspace, DiffViewMode.SIDE_BY_SIDE)

        assert load.message is None
        assert [(row.row_type, row.left_text, row.right_text) for row in load.rows] == [
            (DiffRowType.CONTEXT, "one", "one"),
            (DiffRowType.CHANGED, "two", "TWO"),
            (DiffRowType.CONTEXT, "three", "three"),
        ]

    def test_inline_rows_split_a_change_into_removal_and_addition(self, mindspace):
        """Inline, a changed line is a removed row followed by an added row."""
        _write(_notes(mindspace), "one\nTWO\nthree\n")

        load = load_diff(_notes(mindspace), None, mindspace, DiffViewMode.INLINE)

        assert [row.row_type for row in load.rows] == [
            DiffRowType.CONTEXT, DiffRowType.REMOVED, DiffRowType.ADDED, DiffRowType.CONTEXT,
        ]

    def test_an_unchanged_file_gives_a_message(self, mindspace):
        """A file identical to HEAD has no rows, and says so."""
        load = load_diff(_notes(mindspace), None, mindspace, DiffViewMode.SIDE_BY_SIDE)

        assert load.rows == []
        assert load.message == "No differences — 'notes.txt' is identical to HEAD."

    def test_a_file_outside_any_repository_gives_a_message(self, tmp_path):
        """A file git cannot compare has no rows, and says why."""
        path = tmp_path / "loose" / "file.txt"
        path.parent.mkdir()
        path.write_text("content", encoding="utf-8")
        outside = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)

        load = load_diff(str(path), None, outside, DiffViewMode.SIDE_BY_SIDE)

        assert load.rows == []
        assert load.message == "This file is not inside a git repository."

    def test_a_journal_entry_compares_the_version_it_replaced(self, mindspace):
        """With a journal entry, the old side is the version that entry replaced."""
        path = _notes(mindspace)
        entry = mindspace.file_journal().record_write(path, "notes.txt", b"one\nnew\nthree\n", JournalActor.AI, "conv")
        assert entry is not None
        _write(path, "one\nnew\nthree\n")

        load = load_diff(path, entry.sequence, mindspace, DiffViewMode.SIDE_BY_SIDE)

        assert [(row.left_text, row.right_text) for row in load.rows if row.row_type == DiffRowType.CHANGED] == [
            ("two", "new"),
        ]

    def test_a_missing_journal_entry_gives_a_message(self, mindspace):
        """A journal entry that cannot be found has no rows, and says so."""
        load = load_diff(_notes(mindspace), 9999, mindspace, DiffViewMode.SIDE_BY_SIDE)

        assert load.rows == []
        assert load.message == "The recorded change can no longer be found."
