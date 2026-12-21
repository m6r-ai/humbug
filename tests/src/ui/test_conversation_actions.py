"""Tests for pinning, renaming, duplicating, deleting and adding to conversations from the window."""

import asyncio
import json
import os

import pytest

from ai_transcript_conversation import AIConversationTranscriptHandler
from conversation_context.conversation_context import ConversationContext, create_conversation_context
from mindspace.mindspace import Mindspace
from ui.conversation_actions import ConversationActions, duplicate_name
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


def _act(mindspace: Mindspace, action: str, path: str, **data) -> list[dict]:
    """Carry out an action, returning what was sent to the window."""
    sent: list[dict] = []

    async def run():
        ConversationActions(mindspace, UITabs(mindspace), sent.append).act(action, path, data)

    asyncio.run(run())
    return sent


def _names(mindspace: Mindspace, folder: str = "") -> list[str]:
    return sorted(os.listdir(os.path.join(mindspace.conversations_dir(), folder)))


class TestDuplicateName:
    """Naming a copy."""

    def test_copies_are_numbered_from_the_original_name(self):
        """A copy is "- copy", then "- copy (2)", and a copy of a copy counts on from the original."""
        taken = {"a - copy", "a - copy (2)"}

        assert duplicate_name("b", taken.__contains__) == "b - copy"
        assert duplicate_name("a", taken.__contains__) == "a - copy (3)"
        assert duplicate_name("a - copy (2)", taken.__contains__) == "a - copy (3)"


class TestActions:
    """The actions themselves."""

    def test_renaming_keeps_the_suffix_and_follows_open_tabs(self, mindspace):
        """A renamed conversation keeps its .conv suffix, and a tab showing it takes the new path and title, writing there."""
        path = os.path.join(mindspace.conversations_dir(), "old.conv")
        AIConversationTranscriptHandler(path)
        context_id = mindspace.contexts().open("conversation", path=path, title="old.conv")
        _act(mindspace, "rename", "old.conv", name="new")
        info = mindspace.contexts().get(context_id)

        assert _names(mindspace) == ["new.conv"]
        assert (info.title, os.path.basename(info.path)) == ("new.conv", "new.conv")
        model = mindspace.contexts().get_model(context_id, ConversationContext)
        assert model.ai_transcript_conversation().path() == info.path

    @pytest.mark.parametrize("name", ["", "..", "a/b", "taken"])
    def test_a_rename_to_a_bad_or_taken_name_is_refused(self, mindspace, name):
        """An empty name, one with a slash, or one already used is refused, and nothing changes."""
        _conversation(mindspace, "old.conv", ["a"])
        _conversation(mindspace, "taken.conv", ["b"])
        with pytest.raises(ValueError):
            _act(mindspace, "rename", "old.conv", name=name)

        assert _names(mindspace) == ["old.conv", "taken.conv"]

    def test_duplicating_makes_a_copy_with_a_new_identity(self, mindspace):
        """A duplicate is a new conversation named as a copy."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        AIConversationTranscriptHandler(os.path.join(mindspace.conversations_dir(), "a.conv"))
        _act(mindspace, "duplicate", "a.conv")

        assert _names(mindspace) == ["a - copy.conv", "a.conv"]

    def test_deleting_asks_first_naming_delegated_conversations_then_trashes_them(self, mindspace):
        """Deleting a conversation is confirmed with those delegated from it, which go to the trash with it."""
        parent = _conversation(mindspace, "parent.conv", ["m1"])
        _conversation(mindspace, "child.conv", ["c1"], parent="m1")
        context_id = mindspace.contexts().open("conversation", path=parent, title="parent.conv")
        asked = _act(mindspace, "delete", "parent.conv")

        assert asked == [
            {"type": "conversation_confirm", "kind": "conversation", "path": "parent.conv", "also": ["child"], "kept": []}
        ]
        assert _names(mindspace) == ["child.conv", "parent.conv"]

        _act(mindspace, "delete", "parent.conv", confirmed=True)
        assert _names(mindspace) == []
        assert sorted(os.path.basename(entry.original_path) for entry in mindspace.list_trashed()) == [
            "child.conv", "parent.conv",
        ]
        assert mindspace.contexts().get(context_id) is None

    def test_only_an_empty_folder_can_be_deleted(self, mindspace):
        """A folder with conversations in it is not deleted; an empty one is confirmed as a folder, then trashed."""
        _conversation(mindspace, "full/a.conv", ["a"])
        os.makedirs(os.path.join(mindspace.conversations_dir(), "empty"))
        with pytest.raises(ValueError, match="Only an empty folder"):
            _act(mindspace, "delete", "full")

        assert _act(mindspace, "delete", "empty") == [
            {"type": "conversation_confirm", "kind": "folder", "path": "empty", "also": [], "kept": []}
        ]
        _act(mindspace, "delete", "empty", confirmed=True)
        assert _names(mindspace) == ["full"]

    def test_pinning_and_unpinning(self, mindspace):
        """A conversation can be pinned and unpinned; one delegated from another cannot be pinned."""
        path = _conversation(mindspace, "a.conv", ["m1"])
        _conversation(mindspace, "child.conv", ["c1"], parent="m1")
        _act(mindspace, "pin", "a.conv")
        assert mindspace.is_path_pinned(path)

        _act(mindspace, "unpin", "a.conv")
        assert not mindspace.is_path_pinned(path)
        with pytest.raises(ValueError, match="cannot be pinned"):
            _act(mindspace, "pin", "child.conv")

    def test_folders_and_conversations_can_be_made_in_a_folder(self, mindspace):
        """A new folder is made, and a new conversation started in it opens in a tab."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        _act(mindspace, "new_folder", "", name="Work")
        _act(mindspace, "new_conversation", "Work")
        [info] = mindspace.contexts().list_all()

        assert _names(mindspace) == ["Work"]
        assert os.path.dirname(info.path) == os.path.join(mindspace.conversations_dir(), "Work")

    @pytest.mark.parametrize("action, path", [("rename", "../x"), ("dance", ""), ("duplicate", "missing.conv")])
    def test_paths_outside_or_missing_and_unknown_actions_are_refused(self, mindspace, action, path):
        """Nothing outside the conversations folder, nothing missing, and no unknown action is done."""
        os.makedirs(mindspace.conversations_dir(), exist_ok=True)
        with pytest.raises(ValueError):
            _act(mindspace, action, path, name="x")
