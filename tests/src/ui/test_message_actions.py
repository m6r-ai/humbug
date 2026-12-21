"""Tests for acting on a conversation's messages from the window: forking, editing, deleting and asking again."""

import os

import pytest

from ai import AIConversationHistory, AIMessage, AIMessageSource
from conversation_context.conversation_context import ConversationContext, create_conversation_context
from mindspace.mindspace import Mindspace
from ui.attachments import Attachments
from ui.message_actions import MessageActions, fork_path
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


class _Window:
    """Records what the window is sent and which conversations are sent again."""

    def __init__(self) -> None:
        self.sent: list[dict] = []
        self.resent: list[str] = []


def _actions(mindspace: Mindspace) -> tuple[MessageActions, UITabs, _Window]:
    window = _Window()
    tabs = UITabs(mindspace)
    attachments = Attachments(mindspace, window.sent.append)
    return MessageActions(tabs, attachments, window.sent.append, window.resent.append), tabs, window


def _conversation(mindspace: Mindspace, messages: list[AIMessage]) -> ConversationContext:
    path = os.path.join(mindspace.conversations_dir(), "chat.conv")
    context_id = mindspace.contexts().open("conversation", path=path, title="chat")
    model = mindspace.contexts().get_model(context_id, ConversationContext)
    model.ai_transcript_conversation().set_conversation_history(AIConversationHistory(messages=messages))
    return model


def _turns() -> list[AIMessage]:
    return [
        AIMessage.create(AIMessageSource.USER, "First question"),
        AIMessage.create(AIMessageSource.AI, "First answer"),
        AIMessage.create(AIMessageSource.USER, "Second question"),
        AIMessage.create(AIMessageSource.AI, "Second answer"),
    ]


def _contents(model: ConversationContext) -> list[str]:
    return [message.content for message in model.ai_transcript_conversation().get_conversation_history().get_messages()]


class TestForkPath:
    """Where a fork is kept."""

    def test_forks_are_named_as_the_qt_desktop_names_them(self):
        """A first fork is "name - fork", later ones are numbered, and a fork of a fork is named from the original."""
        taken = {"/c/notes - fork.conv", "/c/notes - fork (2).conv"}

        assert fork_path("/c/notes.conv", lambda path: False) == "/c/notes - fork.conv"
        assert fork_path("/c/notes.conv", taken.__contains__) == "/c/notes - fork (3).conv"
        assert fork_path("/c/notes - fork (2).conv", taken.__contains__) == "/c/notes - fork (3).conv"


class TestForking:
    """Forking a conversation from a message."""

    def test_forking_at_a_prompt_opens_the_conversation_before_it_with_the_same_settings(self, mindspace):
        """A fork at a prompt holds the messages before it, opens in a tab, and keeps the conversation's settings."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        settings = model.ai_transcript_conversation().conversation_settings()
        settings.temperature = 0.3
        model.ai_transcript_conversation().update_conversation_settings(settings)
        actions.act(model, "fork", messages[2].id, False)

        fork = mindspace.contexts().get_by_path_and_type(os.path.join(mindspace.conversations_dir(), "chat - fork.conv"), "conversation")
        assert fork is not None
        forked = mindspace.contexts().get_model(fork.context_id, ConversationContext).ai_transcript_conversation()
        assert [message.content for message in forked.get_conversation_history().get_messages()] == ["First question", "First answer"]
        kept = forked.conversation_settings()
        assert (kept.model, kept.provider, kept.temperature) == (settings.model, settings.provider, 0.3)
        assert _contents(model) == [message.content for message in messages]

    def test_forking_at_a_reply_keeps_the_reply(self, mindspace):
        """A fork at a reply holds everything up to and including that reply."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        actions.act(model, "fork", messages[1].id, False)

        fork = mindspace.contexts().get_by_path_and_type(os.path.join(mindspace.conversations_dir(), "chat - fork.conv"), "conversation")
        forked = mindspace.contexts().get_model(fork.context_id, ConversationContext).ai_transcript_conversation()
        assert [message.content for message in forked.get_conversation_history().get_messages()] == ["First question", "First answer"]


class TestDeleting:
    """Deleting a conversation from a prompt."""

    def test_deleting_is_confirmed_first_with_how_many_messages_go(self, mindspace):
        """Nothing is deleted until the window confirms, and it is told how many messages follow the prompt."""
        actions, _tabs, window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        actions.act(model, "delete", messages[2].id, False)

        assert window.sent[-1] == {
            "type": "message_confirm", "context_id": model.context_id(), "message_id": messages[2].id, "action": "delete", "count": 1,
        }
        assert len(_contents(model)) == 4

    def test_a_confirmed_delete_takes_the_prompt_and_everything_after_it(self, mindspace):
        """Once confirmed, the prompt and what follows it are gone, and the window is sent the conversation again."""
        actions, _tabs, window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        actions.act(model, "delete", messages[2].id, True)

        assert _contents(model) == ["First question", "First answer"]
        assert window.resent == [model.context_id()]

    def test_only_a_prompt_can_be_deleted_from(self, mindspace):
        """A reply cannot be deleted from, as in the Qt desktop."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        with pytest.raises(ValueError, match="Only a prompt"):
            actions.act(model, "delete", messages[1].id, True)

    def test_a_message_no_longer_there_is_refused(self, mindspace):
        """An action on a message the conversation no longer has is refused."""
        actions, _tabs, _window = _actions(mindspace)
        model = _conversation(mindspace, _turns())
        with pytest.raises(ValueError, match="no longer in the conversation"):
            actions.act(model, "delete", "gone", True)


class TestEditing:
    """Editing a prompt."""

    def test_editing_puts_the_prompt_and_its_files_back_in_the_input_and_takes_nothing_yet(self, mindspace):
        """The window is sent the prompt's text, its files are attached again, and the conversation is unchanged."""
        actions, _tabs, window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        history = model.ai_transcript_conversation().get_conversation_history()
        messages[2].attachments = [history.add_attachment("data", "notes.md", "file")]
        actions.act(model, "edit", messages[2].id, False)

        assert window.sent[-1] == {
            "type": "conversation_edit", "context_id": model.context_id(), "message_id": messages[2].id, "text": "Second question",
        }
        attached = [message for message in window.sent if message["type"] == "attachments"][-1]
        assert [item["name"] for item in attached["attachments"]] == ["notes.md"]
        assert len(_contents(model)) == 4

    def test_sending_an_edit_replaces_the_prompt_and_everything_after_it(self, mindspace):
        """Truncating at an edited prompt leaves what came before it."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        actions.truncate(model, messages[2].id, "Human edited a prompt")

        assert _contents(model) == ["First question", "First answer"]


class TestAskingAgain:
    """Asking again for a reply."""

    def test_the_last_reply_is_asked_for_again_at_once_with_its_prompt_and_files(self, mindspace):
        """The prompt that led to the last reply is sent again, with its files, in place of it and the reply."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        history = model.ai_transcript_conversation().get_conversation_history()
        messages[2].attachments = [history.add_attachment("data", "notes.md", "file")]
        turn = actions.act(model, "regenerate", messages[3].id, False)

        assert turn is not None
        arguments = turn.cr_frame.f_locals
        turn.close()
        assert (arguments["content"], _contents(model)) == ("Second question", ["First question", "First answer"])
        stored = model.ai_transcript_conversation().get_conversation_history().get_attachment(arguments["attachment_guids"][0])
        assert (stored["filename"], stored["content"]) == ("notes.md", "data")

    def test_an_earlier_reply_is_asked_for_again_only_once_confirmed(self, mindspace):
        """Asking again for a reply with messages after it first asks the window, saying how many would go."""
        actions, _tabs, window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)

        assert actions.act(model, "regenerate", messages[1].id, False) is None
        assert (window.sent[-1]["action"], window.sent[-1]["count"]) == ("regenerate", 2)
        assert len(_contents(model)) == 4

    def test_only_a_reply_is_asked_for_again(self, mindspace):
        """A prompt cannot be asked for again; it is edited instead."""
        actions, _tabs, _window = _actions(mindspace)
        messages = _turns()
        model = _conversation(mindspace, messages)
        with pytest.raises(ValueError, match="Only a reply"):
            actions.act(model, "regenerate", messages[0].id, True)
