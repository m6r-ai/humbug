"""Tests for the Conversations panel's tree of conversations."""

import asyncio
import json
import os

import pytest

from mindspace.mindspace import Mindspace
from ui.conversation_panel import ConversationPanel, conversation_file
from ui.ui_file_watcher import UIFileWatcher
from user.user_file_sort_order import UserFileSortOrder
from user.user_settings import UserSettings


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _conversation(mindspace: Mindspace, name: str, ids: list[str], parent: str | None = None) -> str:
    path = os.path.join(mindspace.conversations_dir(), name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    data = {
        "metadata": {"parent": {"message_id": parent, "tool_call_id": "t"}} if parent else {},
        "conversation": [{"id": message_id, "type": "user_message", "content": "hi"} for message_id in ids],
    }
    with open(path, "w", encoding="utf-8") as f:
        json.dump(data, f)

    return path


def _names(tree: list[dict]) -> list:
    return [(node["name"], _names(node["children"])) if node["children"] else node["name"] for node in tree]


def _tree(mindspace: Mindspace, order: UserFileSortOrder = UserFileSortOrder.DIRECTORIES_FIRST) -> list[dict]:
    sent: list[dict] = []

    async def run():
        panel = ConversationPanel(mindspace, UIFileWatcher(), lambda: UserSettings(file_sort_order=order), sent.append)
        panel.start()
        panel.stop()

    asyncio.run(run())
    return sent[-1]["tree"]


def test_delegated_conversations_are_shown_beneath_the_one_that_delegated_them(mindspace):
    """A delegated conversation appears under its parent, not in its folder, and names lose their suffix."""
    _conversation(mindspace, "parent.conv", ["m1"])
    _conversation(mindspace, "child.conv", ["c1"], parent="m1")
    tree = _tree(mindspace)

    assert _names(tree) == [("parent", ["child"])]
    assert tree[0]["path"] == "parent.conv"
    assert tree[0]["children"][0]["path"] == "child.conv"


def test_folders_come_first_and_conversations_newest_first(mindspace):
    """Folders are listed before conversations, and conversations are newest first."""
    older = _conversation(mindspace, "older.conv", ["a"])
    newer = _conversation(mindspace, "newer.conv", ["b"])
    _conversation(mindspace, "folder/inside.conv", ["c"])
    times = {older: 100.0, newer: 200.0}

    with pytest.MonkeyPatch.context() as patch:
        patch.setattr("ui.conversation_panel._created", lambda path: times.get(path, 0.0))
        tree = _tree(mindspace)

    assert _names(tree) == [("folder", ["inside"]), "newer", "older"]
    assert tree[0]["is_dir"] is True
    assert tree[0]["children"][0]["path"] == "folder/inside.conv"


def test_the_tree_is_sent_again_when_a_conversation_is_added(mindspace):
    """Adding a conversation sends the tree again."""
    _conversation(mindspace, "first.conv", ["a"])
    sent: list[dict] = []

    async def run():
        panel = ConversationPanel(mindspace, UIFileWatcher(), UserSettings, sent.append)
        panel.start()
        await asyncio.sleep(1.1)
        _conversation(mindspace, "second.conv", ["b"])
        for _ in range(40):
            await asyncio.sleep(0.1)
            if len(sent) > 1:
                break

        panel.stop()

    asyncio.run(run())
    assert sorted(_names(sent[-1]["tree"])) == ["first", "second"]


def test_pinned_conversations_are_sent_apart_and_left_out_of_their_folder(mindspace):
    """A pinned conversation is in the Pinned section and not its folder; a pinned folder is in both."""
    pinned = _conversation(mindspace, "pinned.conv", ["a"])
    _conversation(mindspace, "other.conv", ["b"])
    _conversation(mindspace, "Work/inside.conv", ["c"])
    mindspace.set_path_pinned(pinned, True)
    mindspace.set_path_pinned(os.path.join(mindspace.conversations_dir(), "Work"), True)
    sent: list[dict] = []

    async def run():
        panel = ConversationPanel(mindspace, UIFileWatcher(), UserSettings, sent.append)
        panel.start()
        panel.stop()

    asyncio.run(run())
    message = sent[-1]
    assert sorted(node["name"] for node in message["pinned"]) == ["Work", "pinned"]
    assert sorted(node["name"] for node in message["tree"]) == ["Work", "other"]
    assert all(node["pinned"] for node in message["pinned"])
    assert [node["can_pin"] for node in message["tree"]] == [True, True]


def test_a_conversation_tab_names_its_file_as_the_panel_does(mindspace):
    """A conversation in the conversations folder is named from that folder, with "/" between its parts."""
    path = _conversation(mindspace, os.path.join("work", "a.conv"), ["1"])

    assert conversation_file(mindspace, path) == "work/a.conv"


def test_a_file_outside_the_conversations_folder_names_no_conversation(mindspace):
    """A conversation file elsewhere in the mindspace, or a file that is not one, is not in the panel."""
    elsewhere = os.path.join(mindspace.mindspace_path(), "saved.conv")

    assert conversation_file(mindspace, elsewhere) == ""
    assert conversation_file(mindspace, os.path.join(mindspace.conversations_dir(), "notes.txt")) == ""
