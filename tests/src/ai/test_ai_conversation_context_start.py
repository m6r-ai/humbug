"""Tests for a conversation whose AI context starts afresh part way through its history, and for messages kept waiting."""

import asyncio

from ai import AIConversation, AIMessage, AIMessageSource
from ai.ai_conversation_history import AIConversationHistory


def _message(text: str) -> AIMessage:
    return AIMessage.create(AIMessageSource.USER, text)


def _conversation_with_stub_turns() -> AIConversation:
    """Return a conversation whose AI turns do nothing."""
    conversation = AIConversation()

    async def start_ai() -> None:
        """Stand in for the AI request."""

    setattr(conversation, "_start_ai", start_ai)
    return conversation


class TestRequestView:
    """The AI is sent the history from its context start on; the whole history is kept."""

    def test_history_without_a_start_is_sent_whole(self) -> None:
        """With no context start, the AI is sent every message."""
        history = AIConversationHistory(messages=[_message("a"), _message("b")])
        assert history.request_view() is history

    def test_history_is_sent_from_the_start(self) -> None:
        """With a context start, the AI is sent that message and those after it, with the same attachments."""
        first, second, third = _message("a"), _message("b"), _message("c")
        history = AIConversationHistory(messages=[first, second, third])
        guid = history.add_attachment("text", "notes.md", "file")
        history.set_context_start(second.id)

        view = history.request_view()
        assert [m.content for m in view.get_messages()] == ["b", "c"]
        assert view.get_attachment(guid) is not None
        assert [m.content for m in history.get_messages()] == ["a", "b", "c"]

    def test_start_no_longer_in_the_history_sends_it_whole(self) -> None:
        """A context start whose message has gone, as after a truncation, leaves the whole history sent."""
        history = AIConversationHistory(messages=[_message("a")])
        history.set_context_start("gone")
        assert history.request_view() is history

    def test_clearing_forgets_the_start_and_waiting_messages(self) -> None:
        """A cleared history is sent whole and has nothing waiting."""
        message = _message("a")
        history = AIConversationHistory(messages=[message], context_start=message.id, pending_messages=[_message("w")])
        history.clear()
        assert history.context_start() == "" and history.pending_messages() == []


class TestFreshContext:
    """A message can start the AI's context afresh."""

    def test_message_sent_with_a_fresh_context_starts_it(self) -> None:
        """The message becomes the context start, and only it and what follows are sent."""
        conversation = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "first")
            conversation.cancel_current_tasks(notify=False)
            await conversation.submit_message(None, "second", fresh_context=True)

        asyncio.run(run())
        history = conversation.get_conversation_history()
        assert history.context_start() == history.get_messages()[-1].id
        assert [m.content for m in history.request_view().get_messages()] == ["second"]

    def test_ordinary_message_leaves_the_context_as_it_was(self) -> None:
        """Without a fresh context the whole history is still sent."""
        conversation = _conversation_with_stub_turns()
        asyncio.run(conversation.submit_message(None, "first"))
        assert conversation.get_conversation_history().context_start() == ""


class TestWaitingMessages:
    """Messages queued for a busy conversation are kept with its history until they are read."""

    def test_queued_message_is_kept_with_the_history(self) -> None:
        """A message sent while the AI is busy is recorded in the history as waiting, and cleared once read."""
        conversation = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "start")
            await conversation.submit_message("Helper", "report", interrupts=False)

        asyncio.run(run())
        assert [m.content for m in conversation.get_conversation_history().pending_messages()] == ["report"]

    def test_restored_waiting_messages_come_with_the_next_message(self) -> None:
        """Messages kept from before are delivered ahead of the next message the conversation is sent."""
        conversation = _conversation_with_stub_turns()
        conversation.restore_saved_state(AIConversationHistory(pending_messages=[_message("helper report")]))
        assert conversation.has_queued_messages()

        asyncio.run(conversation.submit_message(None, "carry on"))
        last = conversation.get_conversation_history().get_messages()[-1]
        assert last.content == "helper report\n\ncarry on"
        assert not conversation.has_queued_messages()
        assert conversation.get_conversation_history().pending_messages() == []

    def test_restoring_takes_up_the_context_start(self) -> None:
        """A restored history keeps where the AI's context starts."""
        conversation = AIConversation()
        message = _message("brief")
        conversation.load_history(AIConversationHistory(messages=[_message("old"), message], context_start=message.id))
        assert [m.content for m in conversation.get_conversation_history().request_view().get_messages()] == ["brief"]
