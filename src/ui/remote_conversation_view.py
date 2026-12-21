import asyncio
from collections.abc import Callable
from typing import Any

from ai import AIConversationEvent, AIConversationHistory, AIConversationSettings, AIMessage, AIMessageSource
from conversation_context.conversation_context import ConversationContext, PendingToolApproval, is_displayable

from ui.markdown_tree import markdown_tree


STREAMING_SEND_INTERVAL_SECONDS = 0.05


_TEXT_SOURCES = (AIMessageSource.USER, AIMessageSource.AI, AIMessageSource.REASONING)


def encode_message(message: AIMessage, source_path: str, history: AIConversationHistory) -> dict[str, Any]:
    """
    Return a conversation message as the window receives it.

    Args:
        message: The message.
        source_path: The path relative links and images in the message are resolved against.
        history: The conversation's history, which holds the files attached to its messages.

    Returns:
        The message's identity, who it is from, its content as a tree of
        Markdown nodes, the names of the files attached to it, the Markdown of
        a prompt, reply or reasoning, and whether it is shown and complete.
    """
    attached = [history.get_attachment(guid) for guid in message.attachments or []]
    return {
        "id": message.id,
        "source": message.source.value,
        "tree": markdown_tree(message.content, source_path),
        "shown": is_displayable(message),
        "completed": message.completed,
        "model": message.model,
        "user_name": message.user_name,
        "error": message.error is not None,
        "attachments": [str(attachment["filename"]) for attachment in attached if attachment is not None],
        # The Markdown a prompt, reply or reasoning was written in, for copying, saving and sharing it.
        "text": message.content if message.source in _TEXT_SOURCES else "",
    }


def encode_approval(approval: PendingToolApproval | None) -> dict[str, Any] | None:
    """Return a tool call waiting for approval as the window receives it, or None."""
    if approval is None:
        return None

    return {
        "message_id": approval.message_id,
        "tool": approval.tool_call.name,
        "operation": approval.tool_call.arguments.get("operation"),
        "reason": approval.reason,
        "context": approval.context,
        "destructive": approval.destructive,
        "file_change": approval.file_change,
    }


class RemoteConversationView:
    """
    Show a conversation in the window, and keep it up to date as it changes.

    The view attaches to the context's model while the window shows the
    conversation.  It sends the whole conversation when it is first shown, each
    message as it is added, streamed or completed, and the turn's state whenever
    it changes.  A streamed message changes many times a second, so its
    changes are gathered and sent at most every STREAMING_SEND_INTERVAL_SECONDS.

    Everything is sent once the conversation's event has finished being
    handled, so the state sent is the model's state after the event, whatever
    order its callbacks ran in.
    """

    def __init__(self, context_id: str, model: ConversationContext, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Initialise the view.

        Args:
            context_id: The context the view shows.
            model: The conversation's model.
            send: Sends a message to the window.
        """
        self._context_id = context_id
        self._model = model
        self._send = send
        self._transcript = model.ai_transcript_conversation()
        self._changed: dict[str, AIMessage] = {}
        self._flush_handle: asyncio.Handle | asyncio.TimerHandle | None = None
        self._last_state: dict[str, Any] | None = None
        self._callbacks: list[tuple[AIConversationEvent, Callable]] = [
            (AIConversationEvent.MESSAGE_ADDED, self._on_message_now),
            (AIConversationEvent.MESSAGE_COMPLETED, self._on_message_now),
            (AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED, self._on_message_now),
            (AIConversationEvent.MESSAGE_UPDATED, self._on_message_streamed),
            (AIConversationEvent.ERROR, self._on_error),
            (AIConversationEvent.COMPLETED, self._on_state_changed),
            (AIConversationEvent.AI_CONNECTED, self._on_state_changed),
            (AIConversationEvent.TOOL_APPROVAL_REQUIRED, self._on_state_changed),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_STARTED, self._on_state_changed),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_ENDED, self._on_state_changed),
        ]

    def show(self) -> None:
        """Attach to the model and send the whole conversation."""
        self._model.attach_view(self)
        for event, callback in self._callbacks:
            self._transcript.register_callback(event, callback)

        self.send_conversation()

    def send_conversation(self) -> None:
        """Send the whole conversation, replacing what the window shows, as after messages are removed."""
        self._changed.clear()
        source_path = self._transcript.path()
        history = self._transcript.get_conversation_history()
        messages = history.get_messages()
        self._last_state = self._state()
        self._send({
            "type": "conversation",
            "context_id": self._context_id,
            "messages": [encode_message(message, source_path, history) for message in messages if is_displayable(message)],
            **self._last_state,
        })

    def hide(self) -> None:
        """Detach from the model and stop sending changes."""
        for event, callback in self._callbacks:
            self._transcript.unregister_callback(event, callback)

        if self._flush_handle is not None:
            self._flush_handle.cancel()
            self._flush_handle = None

        self._changed.clear()
        self._model.detach_view(self)

    def scroll_to_message(self, message_id: str | None = None, message_index: int | None = None) -> dict[str, Any]:
        """
        Ask the window to bring a message into view.

        Args:
            message_id: The message's identifier.
            message_index: The message's position in the history.

        Returns:
            A result saying whether the message can be shown.
        """
        messages = self._transcript.get_conversation_history().get_messages()
        if message_index is None and message_id is not None:
            message_index = next((index for index, message in enumerate(messages) if message.id == message_id), None)

        if message_index is None or not 0 <= message_index < len(messages):
            return {"success": False, "error": "Message not found"}

        message = messages[message_index]
        if not is_displayable(message):
            return {"success": False, "error": "That message is not shown in the conversation"}

        self._send({"type": "conversation_scroll", "context_id": self._context_id, "message_id": message.id})
        return {"success": True, "target_index": message_index, "actual_index": message_index, "message_id": message.id}

    def update_conversation_settings(self, _new_settings: AIConversationSettings) -> None:
        """Send the model the conversation now uses."""
        self._schedule(None)

    def _state(self) -> dict[str, Any]:
        """Return the turn's state as the window receives it."""
        return {
            "busy": self._model.is_busy(),
            "approval": encode_approval(self._model.pending_tool_approval()),
            "wait": self._model.interruptible_wait(),
            "can_retry": self._model.can_retry(),
            "model": self._model_name(),
        }

    def _model_name(self) -> str:
        """Return the name of the model the conversation uses."""
        settings = self._transcript.conversation_settings()
        return AIConversationSettings.get_display_name(settings.model, settings.provider)

    def _schedule(self, delay: float | None) -> None:
        """Send what has changed soon: once the current event is handled, or after a delay."""
        if delay is None and isinstance(self._flush_handle, asyncio.TimerHandle):
            self._flush_handle.cancel()
            self._flush_handle = None

        if self._flush_handle is not None:
            return

        loop = asyncio.get_running_loop()
        if delay is None:
            self._flush_handle = loop.call_soon(self._flush)

        else:
            self._flush_handle = loop.call_later(delay, self._flush)

    def _flush(self) -> None:
        """Send the messages that have changed, in the order they first changed, then any change of state."""
        self._flush_handle = None
        source_path = self._transcript.path()
        history = self._transcript.get_conversation_history()
        for message in self._changed.values():
            self._send({
                "type": "conversation_message",
                "context_id": self._context_id,
                "message": encode_message(message, source_path, history),
            })

        self._changed.clear()
        state = self._state()
        if state != self._last_state:
            self._last_state = state
            self._send({"type": "conversation_state", "context_id": self._context_id, **state})

    async def _on_message_now(self, message: AIMessage) -> None:
        """Send a message that has been added or completed as soon as the event is handled."""
        self._changed[message.id] = message
        self._schedule(None)

    async def _on_message_streamed(self, message: AIMessage) -> None:
        """Gather a streamed message's changes, to send shortly."""
        self._changed[message.id] = message
        self._schedule(STREAMING_SEND_INTERVAL_SECONDS)

    async def _on_error(self, _retries_exhausted: bool, message: AIMessage) -> None:
        """Send the error message, which the conversation adds to its history."""
        self._changed[message.id] = message
        self._schedule(None)

    async def _on_state_changed(self, *_args: Any) -> None:
        """Send the turn's state once the event is handled."""
        self._schedule(None)
