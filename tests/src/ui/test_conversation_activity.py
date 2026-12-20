"""Tests for following what each open conversation is doing, which the window's title bar counts."""

import asyncio

from ai.ai_conversation import AIConversationEvent
from context.context_registry import ContextEvent
from ui.conversation_activity import EVENTS, ConversationActivity, conversation_activity


class _Transcript:
    """A transcript that keeps the callbacks registered with it, and can fire them."""

    def __init__(self) -> None:
        self.callbacks: dict[AIConversationEvent, list] = {}

    def register_callback(self, event, callback) -> None:
        """Keep a callback."""
        self.callbacks.setdefault(event, []).append(callback)

    def unregister_callback(self, event, callback) -> None:
        """Forget a callback."""
        self.callbacks[event].remove(callback)

    def fire(self, event: AIConversationEvent) -> None:
        """Run the callbacks for an event, as the conversation does."""
        for callback in list(self.callbacks.get(event, [])):
            asyncio.run(callback())


class _Conversation:
    """A conversation whose turn the test sets."""

    def __init__(self) -> None:
        self.transcript = _Transcript()
        self.busy = False
        self.pending: object | None = None

    def ai_transcript_conversation(self) -> _Transcript:
        """Return the transcript."""
        return self.transcript

    def is_busy(self) -> bool:
        """Return whether a turn is in progress."""
        return self.busy

    def pending_tool_approval(self) -> object | None:
        """Return the tool call waiting, or None."""
        return self.pending


class _Info:
    def __init__(self, context_id: str) -> None:
        self.context_id = context_id


class _Registry:
    """A registry with conversations open in it, which can open and close more."""

    def __init__(self) -> None:
        self.models: dict[str, _Conversation] = {}
        self.callbacks: dict[ContextEvent, list] = {}

    def register_callback(self, event, callback) -> None:
        """Keep a callback."""
        self.callbacks.setdefault(event, []).append(callback)

    def unregister_callback(self, event, callback) -> None:
        """Forget a callback."""
        self.callbacks[event].remove(callback)

    def list_all(self) -> list[_Info]:
        """Return the open contexts."""
        return [_Info(context_id) for context_id in self.models]

    def get_model(self, context_id: str, _model_type):
        """Return a context's model."""
        return self.models.get(context_id)

    def open(self, context_id: str) -> _Conversation:
        """Open a conversation."""
        model = _Conversation()
        self.models[context_id] = model
        for callback in self.callbacks.get(ContextEvent.OPENED, []):
            callback(_Info(context_id), False, "")

        return model

    def close(self, context_id: str) -> None:
        """Close a conversation."""
        del self.models[context_id]
        for callback in self.callbacks.get(ContextEvent.CLOSED, []):
            callback(context_id)


def test_a_conversation_is_idle_responding_or_waiting_for_approval():
    """A conversation waiting for a tool call's approval says so, ahead of responding."""
    model = _Conversation()
    assert conversation_activity(model) == ""
    model.busy = True
    assert conversation_activity(model) == "responding"
    model.pending = object()
    assert conversation_activity(model) == "approval"


def test_every_conversation_open_or_opened_later_reports_its_turns():
    """A turn starting, ending or stopping for an approval, in any open conversation, is reported."""
    registry = _Registry()
    first = registry.open("first")
    changes: list[int] = []
    activity = ConversationActivity(registry, lambda: changes.append(1))
    activity.start()
    later = registry.open("later")

    for event in EVENTS:
        first.transcript.fire(event)
        later.transcript.fire(event)

    assert len(changes) == 2 * len(EVENTS)


def test_a_closed_conversation_and_a_stopped_watcher_report_nothing():
    """Once a conversation closes, or the watcher stops, its callbacks are gone."""
    registry = _Registry()
    closing = registry.open("closing")
    staying = registry.open("staying")
    activity = ConversationActivity(registry, lambda: None)
    activity.start()
    registry.close("closing")
    assert all(not callbacks for callbacks in closing.transcript.callbacks.values())

    activity.stop()
    assert all(not callbacks for callbacks in staying.transcript.callbacks.values())
    assert all(not callbacks for callbacks in registry.callbacks.values())
