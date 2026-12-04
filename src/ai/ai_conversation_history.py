"""AI conversation state management."""

from dataclasses import dataclass
import uuid
from collections.abc import Callable

from ai.ai_message import AIMessage
from ai.ai_usage import AIUsage


@dataclass
class AIConversationParent:
    """Identifies the parent delegation relationship for a child conversation."""
    message_id: str
    tool_call_id: str


class AIConversationHistory:
    """Manages the conversation history and state."""

    def __init__(
        self,
        messages: list[AIMessage] | None = None,
        version: str = "0.1",
        parent: AIConversationParent | None = None,
        attachments: dict[str, dict] | None = None,
        conversation_uuid: str = "",
        forked_from: dict | None = None,
        context_start: str = "",
        pending_messages: list[AIMessage] | None = None,
    ) -> None:
        """Initialize conversation history with optional metadata."""
        self._messages: list[AIMessage] = messages if messages is not None else []
        self._version = version
        self._parent = parent
        self._attachments: dict[str, dict] = attachments if attachments is not None else {}
        self._conversation_uuid = conversation_uuid
        self._forked_from = forked_from
        self._last_response_tokens = {"input": 0, "output": 0, "input_total": 0, "output_total": 0}
        self._cache_totals = {"cache_write_total": 0, "cache_read_total": 0}
        self._on_usage_changed: Callable[[], None] | None = None
        self._loading = False
        self._context_start = context_start
        self._pending_messages: list[AIMessage] = list(pending_messages or [])

    def version(self) -> str:
        """Get the transcript version."""
        return self._version

    def parent(self) -> AIConversationParent | None:
        """Get the parent delegation reference."""
        return self._parent

    def conversation_uuid(self) -> str:
        """
        Get the identifier that names this conversation independently of its file.

        The value is stored in the transcript and survives renaming and moving,
        so it is what activity should be attributed to.  It is empty when the
        transcript has not supplied one.
        """
        return self._conversation_uuid

    def forked_from(self) -> dict | None:
        """
        Get the conversation this one was forked from, if it was.

        Provenance is recorded so that a fork's origin is a fact rather than an
        inference from shared message history.  It grants no rights over the
        conversation it names; delegation is the relationship that does.
        """
        return self._forked_from

    def add_attachment(self, content: str, filename: str, attachment_type: str) -> str:
        """
        Store an attachment and return its GUID.

        The content is frozen at call time. The returned GUID can be stored
        on an AIMessage to reference this attachment.

        Args:
            content: Full text content of the attachment
            filename: Original filename for display and language detection
            attachment_type: Type identifier e.g. "file" or "blueprint"

        Returns:
            GUID string identifying this attachment
        """
        guid = str(uuid.uuid4())
        self._attachments[guid] = {
            "filename": filename,
            "type": attachment_type,
            "content": content
        }
        return guid

    def get_attachment(self, guid: str) -> dict | None:
        """
        Retrieve an attachment by GUID.

        Args:
            guid: GUID returned by add_attachment

        Returns:
            Dict with filename, type, and content keys, or None if not found
        """
        return self._attachments.get(guid)

    def attachments(self) -> dict[str, dict]:
        """
        Return a copy of the full attachments store.

        Returns:
            Dict mapping GUID to attachment data
        """
        return dict(self._attachments)

    def context_start(self) -> str:
        """
        Return the message the AI's context starts at, or "" when it is sent the whole history.

        Everything before that message stays in the history, to be read and shown, but is not
        sent to the AI.
        """
        return self._context_start

    def set_context_start(self, message_id: str) -> None:
        """
        Start the AI's context at a message, or at the beginning again with "".

        Args:
            message_id: The message the AI's context starts at
        """
        self._context_start = message_id

    def request_view(self) -> "AIConversationHistory":
        """
        Return the history as the AI is to be sent it: from the context start on.

        The view shares this history's attachments.  It is this history itself when no context
        start is set, or when the message it names is no longer in the history.
        """
        index = next(
            (i for i, message in enumerate(self._messages) if message.id == self._context_start), None
        ) if self._context_start else None
        if not index:
            return self

        return AIConversationHistory(
            messages=self._messages[index:],
            version=self._version,
            parent=self._parent,
            attachments=self._attachments,
            conversation_uuid=self._conversation_uuid,
            forked_from=self._forked_from,
        )

    def pending_messages(self) -> list[AIMessage]:
        """Return the messages waiting to be read by the AI, oldest first."""
        return list(self._pending_messages)

    def set_pending_messages(self, messages: list[AIMessage]) -> None:
        """
        Record the messages waiting to be read by the AI, so they are kept with the history.

        Args:
            messages: The waiting messages, oldest first
        """
        self._pending_messages = list(messages)

    def set_parent(self, parent: AIConversationParent) -> None:
        """
        Set the parent delegation reference.

        Args:
            parent: Parent delegation reference to set
        """
        self._parent = parent

    def set_on_usage_changed(self, callback: Callable[[], None] | None) -> None:
        """
        Set a callback invoked whenever a message's usage enters the cumulative totals.

        Args:
            callback: Zero-argument callable, or None to clear the callback.
        """
        self._on_usage_changed = callback

    def on_usage_changed(self) -> Callable[[], None] | None:
        """Return the callback invoked when usage enters the cumulative totals, if one is set."""
        return self._on_usage_changed

    def begin_load(self) -> None:
        """Suppress usage-change notifications while replaying historical messages."""
        self._loading = True

    def end_load(self) -> None:
        """Resume usage-change notifications after replaying historical messages."""
        self._loading = False

    def clear(self) -> None:
        """Clear the conversation history."""
        self._messages.clear()
        self._attachments.clear()
        self._context_start = ""
        self._pending_messages = []
        self._last_response_tokens = {"input": 0, "output": 0, "input_total": 0, "output_total": 0}
        self._cache_totals = {"cache_write_total": 0, "cache_read_total": 0}

    def restore_attachments(self, attachments: dict[str, dict]) -> None:
        """
        Replace the attachment store with the given dict.

        Used when rebuilding history after a truncation, where only a subset of
        the original attachments should be retained.

        Args:
            attachments: Dict mapping GUID to attachment data (filename, type, content)
        """
        self._attachments.clear()
        self._attachments.update(attachments)

    def add_message(self, message: AIMessage) -> None:
        """Add a message to the history."""
        self._messages.append(message)

        # Update token counts if usage is provided
        if message.usage:
            self._last_response_tokens["input"] = message.usage.prompt_tokens
            self._last_response_tokens["output"] = message.usage.completion_tokens
            self._last_response_tokens["input_total"] += message.usage.prompt_tokens
            self._last_response_tokens["output_total"] += message.usage.completion_tokens
            self._cache_totals["cache_write_total"] += message.usage.cache_write_tokens
            self._cache_totals["cache_read_total"] += message.usage.cache_read_tokens
            self._notify_usage_changed()

    def _notify_usage_changed(self) -> None:
        """Invoke the usage-changed callback unless history is being replayed."""
        if self._on_usage_changed is not None and not self._loading:
            self._on_usage_changed()

    def update_message(
        self,
        message_id: str,
        content: str,
        usage: AIUsage | None = None,
        completed: bool | None = None,
        signature: str | None = None,
        redacted_reasoning: str | None = None
    ) -> AIMessage | None:
        """Update an existing message and return the updated message."""
        for message in self._messages:
            if message.id == message_id:
                message.content = content
                if usage is not None:
                    old_usage = message.usage
                    message.usage = usage

                    # Only update token counts if we didn't have usage before
                    if old_usage is None:
                        self._last_response_tokens["input"] = usage.prompt_tokens
                        self._last_response_tokens["output"] = usage.completion_tokens
                        self._last_response_tokens["input_total"] += usage.prompt_tokens
                        self._last_response_tokens["output_total"] += usage.completion_tokens
                        self._cache_totals["cache_write_total"] += usage.cache_write_tokens
                        self._cache_totals["cache_read_total"] += usage.cache_read_tokens
                        self._notify_usage_changed()

                if completed is not None:
                    message.completed = completed

                message.signature = signature
                message.redacted_reasoning = redacted_reasoning

                return message

        return None

    def remove_last_message(self) -> AIMessage | None:
        """
        Remove and return the last message from the history.

        Returns:
            The removed message, or None if the history is empty.
        """
        if not self._messages:
            return None

        return self._messages.pop()

    def get_messages(self) -> list[AIMessage]:
        """
        Get a copy of all messages in the conversation history.

        Returns:
            list[AIMessage]: Copy of all messages
        """
        return self._messages.copy()

    def get_token_counts(self) -> dict[str, int]:
        """Get token counts from last response."""
        return self._last_response_tokens

    def get_cache_totals(self) -> dict[str, int]:
        """Get cumulative cache token totals across the conversation."""
        return dict(self._cache_totals)

    def get_attachment_content_for_request(self, guid: str) -> tuple[str, str] | None:
        """
        Resolve an attachment GUID to (filename, content) for API request construction.

        Args:
            guid: GUID of the attachment to resolve

        Returns:
            Tuple of (filename, content) or None if not found
        """
        attachment = self._attachments.get(guid)
        if attachment is None:
            return None

        return attachment["filename"], attachment["content"]
