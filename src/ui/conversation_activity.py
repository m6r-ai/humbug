from collections.abc import Callable
from typing import Any

from ai.ai_conversation import AIConversationEvent
from ai_transcript_conversation import AITranscriptConversation
from context.context_registry import ContextEvent, ContextInfo, ContextRegistry
from conversation_context.conversation_context import ConversationContext


EVENTS = (
    AIConversationEvent.AI_CONNECTED,
    AIConversationEvent.COMPLETED,
    AIConversationEvent.ERROR,
    AIConversationEvent.TOOL_APPROVAL_REQUIRED,
    AIConversationEvent.MESSAGE_COMPLETED,
    AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED,
)


def conversation_activity(model: ConversationContext) -> str:
    """
    Return what a conversation is doing, as the window's title bar counts it.

    Returns:
        "approval" while a tool call waits for the user, "responding" while a
        turn is otherwise in progress, and "" when the conversation is idle.
    """
    if model.pending_tool_approval() is not None:
        return "approval"

    return "responding" if model.is_busy() else ""


class ConversationActivity:
    """
    Tells the server when any open conversation starts or stops responding, or comes to wait for an approval.

    Every open conversation is followed, whether or not the window shows it.
    """

    def __init__(self, registry: ContextRegistry, on_change: Callable[[], None]) -> None:
        """
        Args:
            registry: The open mindspace's contexts.
            on_change: Called when a conversation's activity may have changed.
        """
        self._registry = registry
        self._on_change = on_change
        self._followed: dict[str, AITranscriptConversation] = {}

    def start(self) -> None:
        """Follow the conversations open now and those opened later."""
        self._registry.register_callback(ContextEvent.OPENED, self._on_opened)
        self._registry.register_callback(ContextEvent.CLOSED, self._on_closed)
        for info in self._registry.list_all():
            self._follow(info)

    def stop(self) -> None:
        """Stop following every conversation."""
        self._registry.unregister_callback(ContextEvent.OPENED, self._on_opened)
        self._registry.unregister_callback(ContextEvent.CLOSED, self._on_closed)
        for context_id in list(self._followed):
            self._unfollow(context_id)

    def _on_opened(self, info: ContextInfo, _is_ephemeral: bool, _requester_id: str) -> None:
        """Follow a conversation that has opened."""
        self._follow(info)

    def _on_closed(self, context_id: str) -> None:
        """Stop following a conversation that has closed."""
        self._unfollow(context_id)

    def _follow(self, info: ContextInfo) -> None:
        """Be told of a conversation's turns starting and ending."""
        model = self._registry.get_model(info.context_id, ConversationContext)
        if model is None or info.context_id in self._followed:
            return

        transcript = model.ai_transcript_conversation()
        for event in EVENTS:
            transcript.register_callback(event, self._changed)

        self._followed[info.context_id] = transcript

    def _unfollow(self, context_id: str) -> None:
        """Stop being told of a conversation's turns."""
        transcript = self._followed.pop(context_id, None)
        if transcript is None:
            return

        for event in EVENTS:
            transcript.unregister_callback(event, self._changed)

    async def _changed(self, *_args: Any, **_kwargs: Any) -> None:
        """Report that a conversation's activity may have changed."""
        self._on_change()
