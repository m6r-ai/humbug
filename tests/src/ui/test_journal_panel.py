"""Tests for the Journal panel: listing recorded changes and acting on them."""

import asyncio
import os

import pytest

from diff_context.diff_context import create_diff_context
from editor_context.editor_context import create_editor_context
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace
from ui.journal_panel import JournalPanel
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_tabs import UITabs


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace whose diffs and editors are built by their factories."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    model.contexts().register_model_factory("diff", create_diff_context)
    model.contexts().register_model_factory(
        "editor", lambda info, parameters: create_editor_context(info, parameters, model)
    )
    yield model

    model.close_mindspace()


def _write(mindspace: Mindspace, name: str, text: str) -> None:
    """Write a file as a human would through Humbug, recording it in the journal."""
    path = os.path.join(mindspace.mindspace_path(), name)
    entry = mindspace.file_journal().record_write(path, name, text.encode(), JournalActor.HUMAN, "")
    assert entry is not None
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)


def _with_panel(mindspace: Mindspace, action) -> list[dict]:
    """Start a panel, run action(panel), and return what the panel sent."""
    sent: list[dict] = []

    async def run():
        panel = JournalPanel(mindspace, UIFileWatcher(), UITabs(mindspace), sent.append)
        panel.start()
        try:
            result = action(panel)
            if asyncio.iscoroutine(result):
                await result

        finally:
            panel.stop()

    asyncio.run(run())
    return sent


def test_entries_are_sent_newest_first(mindspace):
    """The recorded changes are sent newest first, each with its path, kind and who made it."""
    _write(mindspace, "a.txt", "one\n")
    _write(mindspace, "b.txt", "two\n")
    sent = _with_panel(mindspace, lambda _panel: None)
    entries = sent[-1]["entries"]

    assert [entry["path"] for entry in entries] == ["b.txt", "a.txt"]
    assert (entries[0]["operation"], entries[0]["actor"], entries[0]["revertable"]) == ("write", "human", True)
    assert sent[-1]["older"] == 0


def test_new_entries_are_sent_as_the_journal_grows(mindspace):
    """A change recorded while the panel is shown is sent."""
    _write(mindspace, "a.txt", "one\n")

    async def grow(_panel):
        await asyncio.sleep(1.1)
        _write(mindspace, "b.txt", "two\n")
        await asyncio.sleep(2.5)

    sent = _with_panel(mindspace, grow)
    assert [entry["path"] for entry in sent[-1]["entries"]] == ["b.txt", "a.txt"]


def test_reverting_asks_first_then_restores_the_file(mindspace):
    """A revert is confirmed with the number of changes it undoes, then puts the file back."""
    path = os.path.join(mindspace.mindspace_path(), "a.txt")
    with open(path, "w", encoding="utf-8") as f:
        f.write("before\n")

    _write(mindspace, "a.txt", "after\n")
    sequence = mindspace.file_journal().all_entries()[-1].sequence

    def revert(panel):
        panel.act("revert", sequence, False)
        panel.act("revert", sequence, True)

    sent = _with_panel(mindspace, revert)
    confirm = next(message for message in sent if message["type"] == "journal_confirm")
    result = next(message for message in sent if message["type"] == "journal_result")

    assert (confirm["action"], confirm["path"], confirm["count"]) == ("revert", "a.txt", 1)
    assert result["message"].startswith("Reverted 1 of 1 files.")
    with open(path, encoding="utf-8") as f:
        assert f.read() == "before\n"


def test_comparing_opens_a_diff_against_the_entry(mindspace):
    """Comparing opens a diff tab of the file against what the entry recorded."""
    _write(mindspace, "a.txt", "one\n")
    sequence = mindspace.file_journal().all_entries()[-1].sequence
    _with_panel(mindspace, lambda panel: panel.act("compare", sequence, False))
    [info] = mindspace.contexts().list_all()

    assert (info.context_type, info.title) == ("diff", "a.txt")


@pytest.mark.parametrize("action, sequence, expected", [
    ("compare", 999, "no longer in the journal"),
    ("restore", None, "Nothing has changed since that change"),
    ("dance", None, "Unknown journal action"),
])
def test_actions_that_cannot_be_done_are_refused(mindspace, action, sequence, expected):
    """An action on an entry that is gone, a restore with nothing after it, or an unknown action is refused."""
    _write(mindspace, "a.txt", "one\n")
    newest = mindspace.file_journal().all_entries()[-1].sequence

    def act(panel):
        with pytest.raises(ValueError, match=expected):
            panel.act(action, sequence if sequence is not None else newest, True)

    _with_panel(mindspace, act)
