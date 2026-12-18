"""Tests for what a conversation context does for the user, and records in the interaction log."""

import asyncio
from collections.abc import Callable
from typing import Any

import pytest

from ai import AIConversationEvent, AIConversationHistory, AIMessage, AIMessageSource
from ai_tool import AIToolApprovalKind, AIToolCall, AIToolResult
from conversation_context.conversation_context import (
    LOG_PREVIEW_CHARS, ConversationContext, PendingToolApproval, sanitize_prompt
)

_TOOL_CALL = AIToolCall(id="call-1", name="filesystem", arguments={"operation": "write_file"})


class _FakeTranscript:
    """A conversation that records what it is asked to do, and lets a test raise its events."""

    def __init__(self) -> None:
        self.callbacks: dict[AIConversationEvent, list[Callable]] = {}
        self.calls: list[tuple[Any, ...]] = []
        self.inner = object()
        self.history = AIConversationHistory()

    def get_conversation_history(self) -> AIConversationHistory:
        return self.history

    async def retry_last_request(self) -> list[str]:
        self.calls.append(("retry",))
        return [self.history.get_messages()[-1].id]

    def register_callback(self, event: AIConversationEvent, callback: Callable) -> None:
        self.callbacks.setdefault(event, []).append(callback)

    def unregister_callback(self, event: AIConversationEvent, callback: Callable) -> None:
        self.callbacks[event].remove(callback)

    def inner_conversation(self) -> object:
        return self.inner

    def emit(self, event: AIConversationEvent, *args: Any) -> None:
        for callback in list(self.callbacks.get(event, [])):
            asyncio.run(callback(*args))

    async def submit_message(self, requester: str | None, content: str, attachment_guids: Any = None) -> None:
        self.calls.append(("submit", requester, content, attachment_guids))

    async def approve_pending_tool_calls(self) -> None:
        self.calls.append(("approve",))

    async def reject_pending_tool_calls(self, reason: str) -> None:
        self.calls.append(("reject", reason))

    async def interrupt_pending_wait(self) -> None:
        self.calls.append(("interrupt",))

    def set_auto_approve_file_changes(self, enabled: bool) -> None:
        self.calls.append(("auto_approve", enabled))

    def cancel_current_tasks(self, notify: bool) -> None:
        self.calls.append(("cancel", notify))


class _Shown:
    """A conversation context over a fake transcript, with the log entries it records."""

    def __init__(self) -> None:
        self.transcript = _FakeTranscript()
        self.entries: list[tuple[object, str, bool]] = []
        self.context = ConversationContext(
            "c1",
            self.transcript,  # type: ignore[arg-type]
            lambda conversation, content, is_error: self.entries.append((conversation, content, is_error)),
        )

    def texts(self) -> list[str]:
        return [content for _, content, _ in self.entries]

    def complete(self, message: AIMessage) -> None:
        self.transcript.emit(AIConversationEvent.MESSAGE_COMPLETED, message)

    def request_approval(self, kind: AIToolApprovalKind = AIToolApprovalKind.STANDARD) -> AIMessage:
        message = AIMessage.create(AIMessageSource.TOOL_CALL, "{}", tool_calls=[_TOOL_CALL])
        self.transcript.emit(
            AIConversationEvent.TOOL_APPROVAL_REQUIRED, message, _TOOL_CALL, "Write a file", "ctx", True, kind
        )
        return message


@pytest.fixture
def shown() -> _Shown:
    return _Shown()


class TestCompletedMessageLogging:
    """The entries a completed message produces."""

    def test_a_human_prompt_is_recorded_against_the_conversation(self, shown):
        """A human prompt is logged and attributed to the conversation that received it."""
        shown.complete(AIMessage.create(AIMessageSource.USER, "How do I open a file?"))

        assert shown.entries == [(shown.transcript.inner, "Human submitted prompt: 'How do I open a file?'", False)]

    def test_a_prompt_that_is_added_complete_is_recorded(self, shown):
        """A prompt that arrives already complete is recorded too."""
        shown.transcript.emit(
            AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED, AIMessage.create(AIMessageSource.USER_QUEUED, "And another")
        )

        assert shown.texts() == ["Human queued prompt: 'And another'"]

    def test_prompt_attachments_are_counted(self, shown):
        """A prompt carrying attachments records how many were attached."""
        shown.complete(AIMessage.create(AIMessageSource.USER, "Summarise this", attachments=["a", "b"]))

        assert shown.texts() == ["Human submitted prompt: 'Summarise this'\nattachments: 2"]

    def test_a_prompt_from_another_ai_names_the_requester(self, shown):
        """A prompt submitted by another AI is recorded as that AI's prompt, not a human's."""
        shown.complete(AIMessage.create(AIMessageSource.USER, "Draft a plan", user_name="Claude Sonnet 4.5"))

        assert shown.texts() == ["AI 'Claude Sonnet 4.5' submitted prompt: 'Draft a plan'"]

    def test_responses_and_reasoning_are_recorded_separately(self, shown):
        """Reasoning is recorded as reasoning, and a response as a response."""
        shown.complete(AIMessage.create(AIMessageSource.REASONING, "The user wants the files panel."))
        shown.complete(AIMessage.create(AIMessageSource.AI, "Open the file from the Files panel."))

        assert shown.texts() == [
            "AI reasoning: 'The user wants the files panel.'",
            "AI response: 'Open the file from the Files panel.'",
        ]

    def test_a_response_with_only_tool_calls_names_the_tools(self, shown):
        """A response that consists only of tool calls records the tools it asked for."""
        shown.complete(AIMessage.create(
            AIMessageSource.AI, "", tool_calls=[_TOOL_CALL, AIToolCall(id="2", name="clock", arguments={})]
        ))

        assert shown.texts() == ["AI requested tool calls: filesystem.write_file, clock"]

    def test_empty_messages_and_tool_results_produce_no_entry(self, shown):
        """A message with nothing in it, or the internal message carrying tool results, is not recorded."""
        shown.complete(AIMessage.create(AIMessageSource.REASONING, ""))
        shown.complete(AIMessage.create(AIMessageSource.AI, ""))
        shown.complete(AIMessage.create(
            AIMessageSource.USER, "", tool_results=[AIToolResult(id="1", name="filesystem", content="ok")]
        ))

        assert shown.entries == []

    def test_long_content_is_shortened_to_one_line(self, shown):
        """Long or multi-line content is shortened to a single readable excerpt."""
        shown.complete(AIMessage.create(AIMessageSource.AI, "first line\n" + ("x" * 200)))
        flat = "first line " + ("x" * 200)

        assert shown.texts() == [f"AI response: '{flat[:LOG_PREVIEW_CHARS]}...'"]

    def test_a_response_that_fails_for_good_is_recorded_as_an_error(self, shown):
        """A failure after the last retry is recorded as an error; one that will be retried is not."""
        shown.transcript.emit(AIConversationEvent.ERROR, False, AIMessage.create(AIMessageSource.SYSTEM, "retrying"))
        shown.transcript.emit(AIConversationEvent.ERROR, True, AIMessage.create(AIMessageSource.SYSTEM, "gave up"))

        assert shown.entries == [(shown.transcript.inner, "AI response failed: gave up", True)]

    def test_nothing_is_recorded_once_closed(self, shown):
        """A closed context stops following the conversation."""
        shown.context.close()
        shown.complete(AIMessage.create(AIMessageSource.AI, "late"))

        assert shown.entries == []


class TestPrompts:
    """Sending prompts."""

    def test_a_prompt_is_sent_without_control_characters(self, shown):
        """Control characters are removed from a prompt, but newlines and tabs are kept."""
        asyncio.run(shown.context.submit("a\x00b\x1b\n\tc\x7f", attachment_guids=["g"]))

        assert shown.transcript.calls == [("submit", None, "ab\n\tc", ["g"])]

    def test_sanitize_prompt_keeps_ordinary_text(self):
        """Ordinary text is unchanged."""
        assert sanitize_prompt("Hello, world — ünïcode") == "Hello, world — ünïcode"

    def test_a_prompt_rejects_a_tool_call_waiting_for_approval(self, shown):
        """Saying something else while a tool call waits for approval rejects that tool call first."""
        shown.request_approval()
        asyncio.run(shown.context.submit("No, do this instead"))

        assert shown.transcript.calls == [
            ("reject", "User interrupted with new message"),
            ("submit", None, "No, do this instead", None),
        ]
        assert shown.context.pending_tool_approval() is None


class TestToolApproval:
    """Answering a tool call waiting for approval."""

    def test_the_waiting_tool_call_is_remembered(self, shown):
        """The tool call waiting for approval is available to show, with what it would change."""
        message = shown.request_approval(AIToolApprovalKind.MINDSPACE_FILE_CHANGE)

        assert shown.context.pending_tool_approval() == PendingToolApproval(
            message_id=message.id, tool_call=_TOOL_CALL, reason="Write a file", context="ctx",
            destructive=True, file_change=True,
        )

    def test_approving_is_recorded_and_passed_on(self, shown):
        """Approval is recorded with the tool call it approved."""
        shown.request_approval()
        asyncio.run(shown.context.approve_tool_call())

        assert shown.transcript.calls == [("approve",)]
        assert shown.texts() == ["Human approved tool call: filesystem.write_file"]
        assert shown.context.pending_tool_approval() is None

    def test_rejecting_is_recorded_with_the_reason(self, shown):
        """A rejection is recorded with its reason, which the AI is told."""
        shown.request_approval()
        asyncio.run(shown.context.reject_tool_call("Not that file"))

        assert shown.transcript.calls == [("reject", "Not that file")]
        assert shown.texts() == ["Human denied tool call: filesystem.write_file\nreason: Not that file"]

    def test_being_unsure_rejects_and_asks_to_discuss(self, shown):
        """Being unsure rejects the tool call and opens a discussion of it."""
        shown.request_approval()
        asyncio.run(shown.context.answer_unsure())

        assert shown.transcript.calls == [
            ("reject", "User is unsure about this tool request and wants to discuss"),
            ("submit", None, "I'm not sure about this tool request. Let's discuss.", None),
        ]
        assert shown.texts() == ["Human indicated uncertainty about tool call: filesystem.write_file"]

    def test_a_standing_approval_is_recorded(self, shown):
        """Granting and withdrawing a standing approval are both recorded."""
        shown.context.set_auto_approve_file_changes(True)
        shown.context.set_auto_approve_file_changes(False)
        shown.transcript.emit(AIConversationEvent.TOOL_APPROVAL_AUTO_APPROVED, None, "Write a.md")

        assert shown.transcript.calls == [("auto_approve", True), ("auto_approve", False)]
        assert shown.texts() == [
            "Human enabled auto-approval of file changes for the rest of this turn",
            "Human withdrew auto-approval of file changes",
            "Human's standing approval authorised tool call: Write a.md",
        ]

    def test_a_finished_turn_has_nothing_waiting(self, shown):
        """Once the turn completes, no tool call is waiting."""
        shown.request_approval()
        shown.transcript.emit(AIConversationEvent.COMPLETED)

        assert shown.context.pending_tool_approval() is None


class TestWaitsAndCancelling:
    """A tool's wait, and cancelling a turn."""

    def test_a_wait_is_remembered_until_it_ends(self, shown):
        """A tool's interruptible wait is known while it lasts."""
        shown.transcript.emit(AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_STARTED, None, 30.0)
        assert shown.context.interruptible_wait() == 30.0

        shown.transcript.emit(AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_ENDED)
        assert shown.context.interruptible_wait() is None

    def test_interrupting_a_wait_is_recorded(self, shown):
        """Interrupting a wait is recorded and passed on."""
        asyncio.run(shown.context.interrupt_wait())

        assert shown.transcript.calls == [("interrupt",)]
        assert shown.texts() == ["Human interrupted tool wait"]

    def test_cancelling_forgets_what_was_waiting(self, shown):
        """Cancelling a turn leaves nothing waiting for the user."""
        shown.request_approval()
        shown.transcript.emit(AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_STARTED, None, 30.0)
        shown.context.cancel()

        assert shown.transcript.calls == [("cancel", True)]
        assert shown.context.pending_tool_approval() is None
        assert shown.context.interruptible_wait() is None


class TestBusy:
    """Whether a turn is in progress."""

    def test_a_prompt_starts_a_turn_and_completion_ends_it(self, shown):
        """A turn is in progress from the prompt until the response completes."""
        assert shown.context.is_busy() is False

        shown.transcript.emit(
            AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED, AIMessage.create(AIMessageSource.USER, "Hello")
        )
        assert shown.context.is_busy() is True

        shown.transcript.emit(AIConversationEvent.COMPLETED)
        assert shown.context.is_busy() is False

    def test_a_connection_means_a_turn_is_in_progress(self, shown):
        """A response arriving shows a turn is in progress, whoever started it."""
        shown.transcript.emit(AIConversationEvent.AI_CONNECTED, AIMessage.create(AIMessageSource.AI_CONNECTED, ""))

        assert shown.context.is_busy() is True

    def test_a_final_failure_or_a_cancel_ends_the_turn(self, shown):
        """A turn ends when it fails for good, or is cancelled; a failure that will be retried does not end it."""
        shown.transcript.emit(AIConversationEvent.AI_CONNECTED, None)
        shown.transcript.emit(AIConversationEvent.ERROR, False, AIMessage.create(AIMessageSource.SYSTEM, "retrying"))
        assert shown.context.is_busy() is True

        shown.transcript.emit(AIConversationEvent.ERROR, True, AIMessage.create(AIMessageSource.SYSTEM, "gave up"))
        assert shown.context.is_busy() is False

        shown.transcript.emit(AIConversationEvent.AI_CONNECTED, None)
        shown.context.cancel()
        assert shown.context.is_busy() is False


class TestRetry:
    """Trying a failed turn again."""

    def _fail(self, shown: _Shown) -> None:
        shown.transcript.history.add_message(AIMessage.create(AIMessageSource.USER, "Hello"))
        shown.transcript.history.add_message(AIMessage.create(AIMessageSource.SYSTEM, "Failed", error={"code": "x"}))

    def test_a_turn_that_ended_in_an_error_can_be_retried(self, shown):
        """A conversation whose last message is an error, with nothing in progress, can be retried."""
        self._fail(shown)

        assert shown.context.can_retry() is True

    def test_a_turn_that_did_not_fail_cannot_be_retried(self, shown):
        """A conversation that is empty, ended normally, or is busy cannot be retried."""
        assert shown.context.can_retry() is False

        shown.transcript.history.add_message(AIMessage.create(AIMessageSource.SYSTEM, "Just a note"))
        assert shown.context.can_retry() is False

        self._fail(shown)
        shown.transcript.emit(AIConversationEvent.AI_CONNECTED, None)
        assert shown.context.can_retry() is False

    def test_retrying_asks_the_conversation_to_retry_and_records_it(self, shown):
        """A retry is recorded, starts a turn, and reports the messages removed."""
        self._fail(shown)
        error_id = shown.transcript.history.get_messages()[-1].id

        assert asyncio.run(shown.context.retry()) == [error_id]
        assert shown.transcript.calls == [("retry",)]
        assert shown.texts() == ["Human retried the failed request"]
        assert shown.context.is_busy() is True

    def test_retrying_when_nothing_failed_does_nothing(self, shown):
        """A retry with nothing to retry asks nothing of the conversation and records nothing."""
        assert asyncio.run(shown.context.retry()) == []
        assert not shown.transcript.calls
        assert not shown.entries
