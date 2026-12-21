from typing import Any

from ai.ai_conversation_history import AIConversationHistory
from ai.ai_conversation_settings import AIConversationSettings
from context.context_registry import ContextEvent, ContextInfo
from conversation_context.conversation_context import ConversationContext
from mindspace.mindspace import Mindspace


LOG_PAGE = 200


def log_page(mindspace: Mindspace, before: int | None, limit: int = LOG_PAGE) -> dict[str, Any]:
    """
    Return a page of the mindspace's interaction log, newest first, as the Qt desktop's Mindspace Log shows it.

    Args:
        mindspace: The open mindspace.
        before: Return the entries before this sequence number, or the newest when None.
        limit: The most entries to return.

    Returns:
        The entries, each with its sequence number, level, time, text and the
        conversation it belongs to, if any; and whether there are older ones.
    """
    interactions = mindspace.interactions()
    if before is None:
        messages = interactions.newest(limit)

    else:
        start = max(1, before - limit)
        messages = interactions.read(start, before - start) if before > 1 else []

    entries = [
        {
            "sequence": message.sequence,
            "level": message.level.value,
            "timestamp": message.timestamp.isoformat(),
            "content": message.content,
            "conversation": message.context.get(message.CONVERSATION_CONTEXT, ""),
        }
        for message in reversed(messages)
    ]
    return {"entries": entries, "has_older": bool(messages) and messages[0].sequence > 1}


def usage_report(mindspace: Mindspace) -> dict[str, Any]:
    """
    Return the tokens the mindspace's conversations have used, by model, as the Qt desktop's Token Usage shows them.

    Returns:
        Each model's provider, its name as Humbug shows it, and its input,
        output, cache write and cache read tokens, most used first.
    """
    entries = sorted(mindspace.usage().entries(), key=lambda entry: -(entry.input_tokens + entry.output_tokens))
    return {
        "models": [
            {
                "provider": entry.provider,
                "model": entry.model,
                "name": AIConversationSettings.get_display_name(entry.model, entry.provider),
                "input_tokens": entry.input_tokens,
                "output_tokens": entry.output_tokens,
                "cache_write_tokens": entry.cache_write_tokens,
                "cache_read_tokens": entry.cache_read_tokens,
            }
            for entry in entries
        ],
    }


class UsageRecorder:
    """
    Records the tokens each open conversation uses in the mindspace's usage, as the Qt desktop's conversations do.

    Usage is recorded as each AI message completes, including every tool
    call's round trip, as the change in the conversation's totals since the
    last one; what the conversation had used before it was opened is not
    counted again.  It is recorded whether or not the window shows the
    conversation.
    """

    def __init__(self, mindspace: Mindspace) -> None:
        """
        Args:
            mindspace: The open mindspace, whose usage is recorded.
        """
        self._mindspace = mindspace
        self._registry = mindspace.contexts()

    def start(self) -> None:
        """Record the usage of the conversations open now and of those opened later."""
        self._registry.register_callback(ContextEvent.OPENED, self._on_opened)
        for info in self._registry.list_all():
            self._watch(info)

    def stop(self) -> None:
        """Stop recording, leaving the conversations as they are."""
        self._registry.unregister_callback(ContextEvent.OPENED, self._on_opened)
        for info in self._registry.list_all():
            model = self._registry.get_model(info.context_id, ConversationContext)
            if model is not None:
                model.ai_transcript_conversation().get_conversation_history().set_on_usage_changed(None)

    def _on_opened(self, info: ContextInfo, _is_ephemeral: bool, _requester_id: str) -> None:
        """Record the usage of a conversation that has opened."""
        self._watch(info)

    def _watch(self, info: ContextInfo) -> None:
        """Start counting a conversation's usage from its totals now."""
        model = self._registry.get_model(info.context_id, ConversationContext)
        if model is None:
            return

        transcript = model.ai_transcript_conversation()
        history = transcript.get_conversation_history()
        baseline = [self._totals(history)]

        def record() -> None:
            current = self._totals(history)
            previous, baseline[0] = baseline[0], current
            delta = [now - then for now, then in zip(current, previous)]
            if not any(delta):
                return

            settings = transcript.conversation_settings()
            self._mindspace.update_usage(
                provider=settings.provider,
                model=settings.model,
                input_tokens=delta[0],
                output_tokens=delta[1],
                cache_write_tokens=delta[2],
                cache_read_tokens=delta[3],
            )

        history.set_on_usage_changed(record)

    @staticmethod
    def _totals(history: AIConversationHistory) -> tuple[int, int, int, int]:
        """Return a conversation's input, output, cache write and cache read totals so far."""
        counts = history.get_token_counts()
        cache = history.get_cache_totals()
        return counts["input_total"], counts["output_total"], cache["cache_write_total"], cache["cache_read_total"]
