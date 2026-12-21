"""Tests for a conversation shown in the window."""

import asyncio
import os

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

from ai import AIConversationEvent, AIConversationHistory, AIConversationSettings, AIMessage, AIMessageSource
from ai_tool import AIToolApprovalKind, AIToolCall
from ai_transcript_conversation import AITranscriptConversation
from conversation_context.conversation_context import ConversationContext
from ui.remote_conversation_view import RemoteConversationView, encode_message

_TOOL_CALL = AIToolCall(id="call-1", name="filesystem", arguments={"operation": "write_file"})


class _Shown:
    """A conversation shown in a window that records what it is sent."""

    def __init__(self, tmp_path, messages: list[AIMessage] | None = None) -> None:
        self.sent: list[dict] = []
        self.transcript = AITranscriptConversation(os.path.join(str(tmp_path), "c.conv"))
        if messages:
            self.transcript.set_conversation_history(AIConversationHistory(messages=messages))

        self.model = ConversationContext("c1", self.transcript, lambda _conversation, _content, _error: None)
        self.view = RemoteConversationView("c1", self.model, self.sent.append)

    def types(self) -> list[str]:
        return [message["type"] for message in self.sent]

    async def emit(self, event: AIConversationEvent, *args) -> None:
        """Raise one of the conversation's events, as it does when it changes."""
        await self.transcript.inner_conversation()._trigger_event(event, *args)  # pylint: disable=protected-access


async def _settle() -> None:
    """Let everything scheduled to be sent be sent."""
    for _ in range(3):
        await asyncio.sleep(0)


def test_a_message_is_sent_as_markdown_with_who_it_is_from():
    """A message is sent with its source and its content parsed as Markdown."""
    encoded = encode_message(AIMessage.create(AIMessageSource.AI, "**Hi**", model="m-1"), "/m/c.conv", AIConversationHistory())

    assert (encoded["source"], encoded["model"], encoded["shown"], encoded["completed"]) == ("ai", "m-1", True, True)
    assert encoded["tree"]["children"][0]["children"][0]["kind"] == "bold"


def test_an_empty_response_is_not_shown():
    """A response with nothing in it yet is sent as not shown."""
    assert encode_message(AIMessage.create(AIMessageSource.AI, "", completed=False), "/m/c.conv", AIConversationHistory())["shown"] is False


def test_a_prompt_is_sent_with_the_names_of_its_attached_files():
    """A prompt carries the names of the files attached to it, from the conversation's history."""
    history = AIConversationHistory()
    guid = history.add_attachment("x = 1", "app.py", "file")
    prompt = AIMessage.create(AIMessageSource.USER, "Look at this", attachments=[guid, "missing"])

    assert encode_message(prompt, "/m/c.conv", history)["attachments"] == ["app.py"]


def test_showing_sends_the_conversation_without_hidden_messages(tmp_path):
    """The whole conversation is sent when it is shown, leaving out messages that are never shown."""
    shown = _Shown(tmp_path, [
        AIMessage.create(AIMessageSource.USER, "a question"),
        AIMessage.create(AIMessageSource.AI_CONNECTED, ""),
        AIMessage.create(AIMessageSource.AI, "an answer"),
    ])
    shown.view.show()
    message = shown.sent[0]

    assert (message["type"], message["context_id"], message["busy"], message["approval"], message["wait"]) == (
        "conversation", "c1", False, None, None,
    )
    assert [m["source"] for m in message["messages"]] == ["user", "ai"]


def test_a_prompt_and_its_failure_are_sent_as_they_happen(tmp_path):
    """A prompt is sent as it is added; with no AI to answer, the error that follows is sent and the turn ends."""
    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        await shown.model.submit("Hello")
        await _settle()
        return shown

    shown = asyncio.run(run())
    messages = [m["message"] for m in shown.sent if m["type"] == "conversation_message"]

    assert [(m["source"], m["error"]) for m in messages] == [("user", False), ("system", True)]
    assert shown.sent[-1]["type"] == "conversation_state"
    assert shown.sent[-1]["busy"] is False


def test_streamed_changes_are_gathered(tmp_path):
    """Many changes to a streamed message arrive as one, holding its latest content."""
    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        message = AIMessage.create(AIMessageSource.AI, "", completed=False)
        for text in ("He", "Hell", "Hello"):
            message.content = text
            await shown.emit(AIConversationEvent.MESSAGE_UPDATED, message)

        await asyncio.sleep(0.1)
        return shown

    shown = asyncio.run(run())
    updates = [m["message"] for m in shown.sent if m["type"] == "conversation_message"]

    assert len(updates) == 1
    assert updates[0]["tree"]["children"][0]["children"][0]["text"] == "Hello"


def test_a_tool_call_waiting_for_approval_is_sent(tmp_path):
    """A tool call waiting for approval is sent with what it would do."""
    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        message = AIMessage.create(AIMessageSource.TOOL_CALL, "{}", tool_calls=[_TOOL_CALL])
        await shown.emit(
            AIConversationEvent.TOOL_APPROVAL_REQUIRED, message, _TOOL_CALL, "Write a.md", "diff", False,
            AIToolApprovalKind.MINDSPACE_FILE_CHANGE,
        )
        await _settle()
        return shown, message

    shown, message = asyncio.run(run())

    assert shown.sent[-1] == {
        "type": "conversation_state", "context_id": "c1", "busy": False, "wait": None, "can_retry": False, "model": shown.sent[-1]["model"],
        "approval": {
            "message_id": message.id, "tool": "filesystem", "operation": "write_file", "reason": "Write a.md",
            "context": "diff", "destructive": False, "file_change": True,
        },
    }


def test_an_unchanged_state_is_not_sent_again(tmp_path):
    """The turn's state is sent only when it changes."""
    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        await shown.emit(AIConversationEvent.COMPLETED)
        await _settle()
        return shown

    assert asyncio.run(run()).types() == ["conversation"]


def test_a_message_is_brought_into_view(tmp_path):
    """A request to scroll to a shown message is sent to the window."""
    shown = _Shown(tmp_path, [AIMessage.create(AIMessageSource.USER, "a"), AIMessage.create(AIMessageSource.AI, "b")])
    shown.view.show()
    target = shown.transcript.get_conversation_history().get_messages()[1]

    result = shown.model.scroll_to_message(message_index=1)

    assert result["success"] is True
    assert shown.sent[-1] == {"type": "conversation_scroll", "context_id": "c1", "message_id": target.id}


def test_a_hidden_message_cannot_be_brought_into_view(tmp_path):
    """A message the window does not show cannot be scrolled to."""
    shown = _Shown(tmp_path, [AIMessage.create(AIMessageSource.AI_CONNECTED, "")])
    shown.view.show()

    assert shown.model.scroll_to_message(message_index=0)["success"] is False


def test_hiding_stops_sending(tmp_path):
    """Once hidden, the view sends nothing and the model has no view."""
    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        shown.view.hide()
        await shown.emit(AIConversationEvent.MESSAGE_ADDED, AIMessage.create(AIMessageSource.USER, "x"))
        await _settle()
        return shown

    shown = asyncio.run(run())

    assert shown.types() == ["conversation"]
    assert shown.model.scroll_to_message(message_index=0)["success"] is False


def test_a_message_can_be_named_by_its_identifier(tmp_path):
    """A message named only by its identifier is found and brought into view."""
    shown = _Shown(tmp_path, [AIMessage.create(AIMessageSource.USER, "a")])
    shown.view.show()
    target = shown.transcript.get_conversation_history().get_messages()[0]

    assert shown.view.scroll_to_message(message_id=target.id)["actual_index"] == 0
    assert shown.view.scroll_to_message(message_id="missing")["success"] is False


def test_a_failed_turn_is_sent_as_one_that_can_be_retried(tmp_path):
    """A conversation that ends in an error is sent as one that can be retried."""
    shown = _Shown(tmp_path, [
        AIMessage.create(AIMessageSource.USER, "Hi"),
        AIMessage.create(AIMessageSource.SYSTEM, "Failed", error={"code": "x"}),
    ])
    shown.view.show()

    assert shown.sent[0]["can_retry"] is True


def test_sending_the_conversation_again_replaces_what_the_window_shows(tmp_path):
    """The whole conversation can be sent again, as it now is, without the changes already gathered."""
    async def run():
        shown = _Shown(tmp_path, [AIMessage.create(AIMessageSource.USER, "Hi")])
        shown.view.show()
        await shown.emit(AIConversationEvent.MESSAGE_ADDED, AIMessage.create(AIMessageSource.AI, "Partial"))
        shown.view.send_conversation()
        await _settle()
        return shown

    shown = asyncio.run(run())
    assert shown.types() == ["conversation", "conversation"]
    assert [message["source"] for message in shown.sent[-1]["messages"]] == ["user"]


def test_new_settings_send_the_model_now_used(tmp_path):
    """Changing the conversation's settings sends the name of the model it now uses."""
    model, provider = next(iter(AIConversationSettings.MODELS))

    async def run():
        shown = _Shown(tmp_path)
        shown.view.show()
        shown.model.update_conversation_settings(AIConversationSettings(model=model, provider=provider))
        await _settle()
        return shown

    shown = asyncio.run(run())
    assert shown.sent[-1]["type"] == "conversation_state"
    assert shown.sent[-1]["model"] == AIConversationSettings.get_display_name(model, provider)
