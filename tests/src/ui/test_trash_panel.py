"""Tests for the Trash panel: listing what was deleted, and restoring or destroying it."""

import asyncio
import json
import os

import pytest

from conversation_context.conversation_context import create_conversation_context
from mindspace.mindspace import Mindspace
from ui.trash_panel import PROMPT_CHARACTERS, TrashPanel
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_tabs import UITabs


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace whose conversations are built by their factory."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    model.contexts().register_model_factory(
        "conversation",
        lambda info, parameters: create_conversation_context(info, parameters, None, lambda _c, _t, _e: None),
    )
    yield model

    model.close_mindspace()


def _trashed(mindspace: Mindspace, name: str, prompt: str = "hello") -> str:
    """Write a conversation and move it to the trash, returning its name there."""
    path = os.path.join(mindspace.conversations_dir(), name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        json.dump({"metadata": {}, "conversation": [{"id": "m1", "type": "user_message", "content": prompt}]}, f)

    return os.path.basename(mindspace.move_to_trash(path))


def _with_panel(mindspace: Mindspace, action=lambda _panel, _tabs: None) -> list[dict]:
    """Start a panel, run action(panel, tabs), and return what the panel sent."""
    sent: list[dict] = []

    async def run():
        tabs = UITabs(mindspace)
        panel = TrashPanel(mindspace, UIFileWatcher(), tabs, sent.append)
        panel.start()
        try:
            action(panel, tabs)

        finally:
            panel.stop()

    asyncio.run(run())
    return sent


def test_the_trash_is_listed_newest_first_with_where_each_came_from(mindspace):
    """Each item is sent with its old name, the folder it was deleted from and its first prompt."""
    _trashed(mindspace, "Work/old.conv", "Plan   the\nrelease")
    _trashed(mindspace, "new.conv")
    entries = _with_panel(mindspace)[-1]["entries"]

    assert [entry["title"] for entry in entries] == ["new.conv", "old.conv"]
    assert entries[1]["location"] == ".humbug/conversations/Work"
    assert entries[1]["prompt"] == "Plan the release"
    assert entries[1]["is_conversation"] is True


def test_a_long_prompt_is_cut_short(mindspace):
    """Only the opening of a long prompt is sent."""
    _trashed(mindspace, "long.conv", "word " * 200)
    prompt = _with_panel(mindspace)[-1]["entries"][0]["prompt"]

    assert len(prompt) == PROMPT_CHARACTERS + 1
    assert prompt.endswith("…")


def test_restoring_puts_it_back_and_its_tab_follows(mindspace):
    """A restored conversation is back where it was deleted from, and a tab showing it shows it there."""
    name = _trashed(mindspace, "Work/plan.conv")
    original = os.path.join(mindspace.conversations_dir(), "Work", "plan.conv")

    def act(panel, _tabs):
        panel.act("open", name, False, False)
        panel.act("restore", name, False, False)

    sent = _with_panel(mindspace, act)

    assert os.path.isfile(original)
    assert sent[-1]["entries"] == []
    assert [info.path for info in mindspace.contexts().list_all()] == [os.path.realpath(original)]


def test_deleting_forever_asks_first_then_destroys_it_and_closes_its_tab(mindspace):
    """Deleting forever is confirmed first; then the item is gone and a tab showing it is closed."""
    name = _trashed(mindspace, "plan.conv")
    trash_path = os.path.join(os.path.realpath(mindspace.trash_dir()), name)

    def act(panel, _tabs):
        panel.act("open", name, True, False)
        panel.act("delete", name, False, False)
        assert os.path.exists(trash_path)
        panel.act("delete", name, False, True)

    sent = _with_panel(mindspace, act)

    assert {"type": "trash_confirm", "action": "delete", "name": name, "title": "plan.conv"} in sent
    assert not os.path.exists(trash_path)
    assert mindspace.contexts().list_all() == []
    assert mindspace.list_trashed() == []


def test_emptying_asks_first_then_destroys_everything(mindspace):
    """Emptying the trash is confirmed first; then nothing is left in it."""
    _trashed(mindspace, "a.conv")
    _trashed(mindspace, "b.conv")

    def act(panel, _tabs):
        panel.act("empty", "", False, False)
        assert len(mindspace.list_trashed()) == 2
        panel.act("empty", "", False, True)

    sent = _with_panel(mindspace, act)

    assert {"type": "trash_confirm", "action": "empty", "name": "", "title": ""} in sent
    assert mindspace.list_trashed() == []
    assert sent[-1]["entries"] == []


def test_restoring_over_something_that_is_there_is_refused(mindspace):
    """An item is not restored over a file now at the same place, and stays in the trash."""
    name = _trashed(mindspace, "plan.conv")
    with open(os.path.join(mindspace.conversations_dir(), "plan.conv"), "w", encoding="utf-8") as f:
        f.write("{}")

    def act(panel, _tabs):
        with pytest.raises(ValueError, match="already exists"):
            panel.act("restore", name, False, False)

    _with_panel(mindspace, act)
    assert len(mindspace.list_trashed()) == 1


@pytest.mark.parametrize("name", ["", "..", "../settings.json", "a/b", "missing.conv"])
def test_names_that_are_not_items_in_the_trash_are_refused(mindspace, name):
    """Only an item in the trash folder itself can be acted on."""
    def act(panel, _tabs):
        with pytest.raises(ValueError):
            panel.act("delete", name, False, True)

    _with_panel(mindspace, act)
    assert os.path.exists(os.path.join(mindspace.mindspace_path(), ".humbug", "settings.json"))


def test_an_unknown_action_is_refused(mindspace):
    """Only open, restore, delete and empty are done."""
    name = _trashed(mindspace, "plan.conv")

    def act(panel, _tabs):
        with pytest.raises(ValueError, match="Unknown trash action"):
            panel.act("shred", name, False, True)

    _with_panel(mindspace, act)
