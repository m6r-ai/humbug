from collections.abc import Callable
from dataclasses import dataclass
import logging
import re
from typing import Any, Protocol

from ai import (
    AIConversation, AIConversationEvent, AIConversationHistory, AIConversationSettings, AIMessage, AIMessageSource
)
from ai_tool import AIToolApprovalKind, AIToolCall
from ai_transcript_conversation import AITranscriptConversation
from context.context_info import ContextInfo


LOG_PREVIEW_CHARS = 120


ConversationInteractionLog = Callable[[AIConversation, str, bool], None]


def summarize_for_log(text: str) -> str:
    """
    Return a single-line excerpt of text, for the interaction log.

    Args:
        text: Text to summarise.

    Returns:
        The text flattened onto one line, with a trailing ellipsis when shortened.
    """
    flat = " ".join(text.split())
    if len(flat) <= LOG_PREVIEW_CHARS:
        return flat

    return f"{flat[:LOG_PREVIEW_CHARS]}..."


def tool_call_label(tool_call: AIToolCall) -> str:
    """Return a human-readable label for a tool call, naming its operation if it has one."""
    operation = tool_call.arguments.get("operation", "")
    return f"{tool_call.name}.{operation}" if operation else tool_call.name


def sanitize_prompt(text: str) -> str:
    """
    Strip control characters from a prompt, preserving newlines and tabs.

    Args:
        text: Text to sanitize

    Returns:
        Sanitized text
    """
    return ''.join(char for char in text if char == '\n' or char == '\t' or (ord(char) >= 32 and ord(char) != 127))


# Sources that only ever exist while a conversation is live.  A connection notice is
# shown while a response is arriving, so it is given a widget when it is streamed, but
# history is full of them and none of those are ever shown.
STREAMING_ONLY_SOURCES = frozenset({AIMessageSource.AI_CONNECTED})


def is_placeholder_ai_content(source: AIMessageSource | None, content: str) -> bool:
    """
    Check whether a message is an AI response with no meaningful content.

    Some AI backends substitute "..." for empty content when sending
    assistant messages back to the API.  Models may echo this placeholder
    in their next response.  Such messages add no value to the user and
    should be hidden from the conversation view.

    Args:
        source: The message source to check.
        content: The message content to check.

    Returns:
        True if the source is AI/REASONING and the content is empty or
        exactly the "..." placeholder.
    """
    if source not in (AIMessageSource.AI, AIMessageSource.REASONING):
        return False

    return not content or content == "..."


def is_displayable(message: AIMessage) -> bool:
    """
    Return whether a message in a conversation's history is shown to the user.

    History carries messages that are never shown: connection notices, the user-role
    wrappers that a model API uses to carry tool results, and empty or placeholder
    responses.  They still occupy a position in the display order, because tools and
    view state address messages by position, but building a view of each of them
    is most of the cost of loading a long conversation.

    A user message is kept when it has text or attachments, since either is shown.

    Args:
        message: The transcript message to test.

    Returns:
        True if the message is shown.
    """
    if message.source in STREAMING_ONLY_SOURCES:
        return False

    if message.source == AIMessageSource.USER:
        return bool(message.content) or bool(message.attachments)

    return not is_placeholder_ai_content(message.source, message.content)


@dataclass(frozen=True)
class PendingToolApproval:
    """A tool call waiting for the user to approve or reject it."""

    message_id: str | None
    tool_call: AIToolCall
    reason: str
    context: str | None
    destructive: bool
    file_change: bool


class ConversationContextView(Protocol):
    """The operations on a conversation that only a frontend showing it can perform."""

    def scroll_to_message(
        self, message_id: str | None = None, message_index: int | None = None
    ) -> dict[str, Any]:
        """Scroll to a message, returning a result dictionary with a success key."""

    def update_conversation_settings(self, new_settings: AIConversationSettings) -> None:
        """Show settings that have just been applied to the conversation."""


class ConversationContext:
    """
    Model-layer context for an AI conversation.

    Owns the data operations the AI tools need: reading, searching, and
    querying conversation history.  Has no Qt dependency.

    The visualisation side-effect (scrolling the viewport to a message) is
    performed by whichever view a frontend has attached, so the context never
    needs to know about widgets.  See ADR-0026.

    It is also what every frontend acts through when the user sends a prompt,
    answers a tool approval or cancels a turn, and it records the conversation's
    activity in the interaction log for as long as the context is open, whether
    or not a view shows it.
    """

    context_type = "conversation"

    def __init__(
        self,
        context_id: str,
        ai_transcript_conversation: AITranscriptConversation,
        log_interaction: ConversationInteractionLog,
    ) -> None:
        """
        Initialise the conversation context.

        Args:
            context_id: Stable identifier issued by the ContextRegistry.
            ai_transcript_conversation: The backing conversation model.
            log_interaction: Records an entry in the interaction log, given the
                conversation it belongs to, its text, and whether it reports an error.
        """
        self._context_id = context_id
        self._transcript = ai_transcript_conversation
        self._log_interaction = log_interaction
        self._view: ConversationContextView | None = None
        self._pending_approval: PendingToolApproval | None = None
        self._wait_duration: float | None = None
        self._busy = False
        self._callbacks: list[tuple[AIConversationEvent, Callable]] = [
            (AIConversationEvent.MESSAGE_COMPLETED, self._on_message_completed),
            (AIConversationEvent.MESSAGE_ADDED_AND_COMPLETED, self._on_message_completed),
            (AIConversationEvent.ERROR, self._on_error),
            (AIConversationEvent.COMPLETED, self._on_completed),
            (AIConversationEvent.AI_CONNECTED, self._on_ai_connected),
            (AIConversationEvent.TOOL_APPROVAL_REQUIRED, self._on_tool_approval_required),
            (AIConversationEvent.TOOL_APPROVAL_AUTO_APPROVED, self._on_tool_approval_auto_approved),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_STARTED, self._on_wait_started),
            (AIConversationEvent.TOOL_INTERRUPTIBLE_WAIT_ENDED, self._on_wait_ended),
        ]
        for event, callback in self._callbacks:
            self._transcript.register_callback(event, callback)

    def close(self) -> None:
        """Stop following the conversation, as its context closes."""
        for event, callback in self._callbacks:
            self._transcript.unregister_callback(event, callback)

    def record_interaction(self, content: str, is_error: bool = False) -> None:
        """
        Record an entry in the interaction log, attributed to this conversation.

        Args:
            content: The entry's text.
            is_error: Whether the entry reports an error.
        """
        self._log_interaction(self._transcript.inner_conversation(), content, is_error)

    def is_busy(self) -> bool:
        """Return True while a turn is in progress, from the prompt that starts it until it ends."""
        return self._busy

    def pending_tool_approval(self) -> PendingToolApproval | None:
        """Return the tool call waiting for the user's approval, or None."""
        return self._pending_approval

    def interruptible_wait(self) -> float | None:
        """Return how long the tool that is waiting expects to wait, or None if none is."""
        return self._wait_duration

    async def submit(
        self,
        content: str,
        requester: str | None = None,
        attachment_guids: list[str] | None = None
    ) -> None:
        """
        Send a prompt to the conversation.

        A tool call waiting for approval is rejected first, since the user has
        chosen to say something else instead.  A prompt sent while the AI is
        responding is queued by the conversation.

        Args:
            content: The prompt's text.
            requester: The AI that sent the prompt, or None for the user.
            attachment_guids: Attachments already stored in the history.
        """
        if self._pending_approval is not None:
            self._pending_approval = None
            await self._transcript.reject_pending_tool_calls("User interrupted with new message")

        await self._transcript.submit_message(requester, sanitize_prompt(content), attachment_guids=attachment_guids)

    async def approve_tool_call(self) -> None:
        """Approve the tool call waiting for approval."""
        pending = self._take_pending_approval()
        if pending is not None:
            self.record_interaction(f"Human approved tool call: {tool_call_label(pending.tool_call)}")

        await self._transcript.approve_pending_tool_calls()

    async def reject_tool_call(self, reason: str) -> None:
        """
        Reject the tool call waiting for approval.

        Args:
            reason: Why the user rejected it, which the AI is told.
        """
        pending = self._take_pending_approval()
        if pending is not None:
            self.record_interaction(f"Human denied tool call: {tool_call_label(pending.tool_call)}\nreason: {reason}")

        await self._transcript.reject_pending_tool_calls(reason)

    async def answer_unsure(self) -> None:
        """Reject the tool call waiting for approval, and tell the AI the user wants to discuss it."""
        pending = self._take_pending_approval()
        if pending is not None:
            self.record_interaction(
                f"Human indicated uncertainty about tool call: {tool_call_label(pending.tool_call)}"
            )

        await self._transcript.reject_pending_tool_calls("User is unsure about this tool request and wants to discuss")
        await self._transcript.submit_message(None, "I'm not sure about this tool request. Let's discuss.")

    def set_auto_approve_file_changes(self, enabled: bool) -> None:
        """
        Grant or withdraw a standing approval of file changes for the rest of the turn.

        Args:
            enabled: True to approve such changes without asking, False to ask again.
        """
        self._transcript.set_auto_approve_file_changes(enabled)
        if enabled:
            self.record_interaction("Human enabled auto-approval of file changes for the rest of this turn")

        else:
            self.record_interaction("Human withdrew auto-approval of file changes")

    async def interrupt_wait(self) -> None:
        """Stop a tool's interruptible wait early."""
        self.record_interaction("Human interrupted tool wait")
        await self._transcript.interrupt_pending_wait()

    def can_retry(self) -> bool:
        """Return True if the turn failed and can be tried again: nothing is in progress and the last message is an error."""
        if self._busy:
            return False

        messages = self._transcript.get_conversation_history().get_messages()
        return bool(messages) and messages[-1].source == AIMessageSource.SYSTEM and bool(messages[-1].error)

    async def retry(self) -> list[str]:
        """
        Try the failed turn again, from the last prompt or tool result.

        The error and anything the failed attempt added are removed from the
        conversation first.

        Returns:
            The IDs of the messages removed, or an empty list if there was nothing to retry.
        """
        if not self.can_retry():
            return []

        self.record_interaction("Human retried the failed request")
        self._busy = True
        return await self._transcript.retry_last_request()

    def cancel(self, notify: bool = True) -> None:
        """
        Stop the turn in progress, rejecting any tool call waiting for approval.

        Args:
            notify: Whether the conversation reports the cancellation as an error.
        """
        self._pending_approval = None
        self._wait_duration = None
        self._busy = False
        self._transcript.cancel_current_tasks(notify)

    def _take_pending_approval(self) -> PendingToolApproval | None:
        """Return the tool call waiting for approval, which is now answered."""
        pending = self._pending_approval
        self._pending_approval = None
        return pending

    async def _on_tool_approval_required(
        self,
        message: AIMessage | None,
        tool_call: AIToolCall,
        reason: str,
        context: str | None,
        destructive: bool,
        kind: AIToolApprovalKind
    ) -> None:
        """Remember the tool call waiting for approval."""
        self._pending_approval = PendingToolApproval(
            message_id=message.id if message is not None else None,
            tool_call=tool_call,
            reason=reason,
            context=context,
            destructive=destructive,
            file_change=kind == AIToolApprovalKind.MINDSPACE_FILE_CHANGE,
        )

    async def _on_tool_approval_auto_approved(self, _message: AIMessage | None, reason: str) -> None:
        """Record a tool call that a standing approval resolved without asking."""
        self.record_interaction(f"Human's standing approval authorised tool call: {reason}")

    async def _on_wait_started(self, _message: AIMessage | None, duration: float) -> None:
        """Remember that a tool is waiting, and for how long."""
        self._wait_duration = duration

    async def _on_wait_ended(self) -> None:
        """Forget a tool's wait once it is over."""
        self._wait_duration = None

    async def _on_completed(self, *_args: Any) -> None:
        """Forget any approval that was waiting once the turn is over."""
        self._pending_approval = None
        self._busy = False

    async def _on_ai_connected(self, *_args: Any) -> None:
        """Note that a turn is in progress, however it was started."""
        self._busy = True

    async def _on_error(self, retries_exhausted: bool, message: AIMessage) -> None:
        """Record a response that failed for good."""
        if retries_exhausted:
            self._pending_approval = None
            self._busy = False
            self.record_interaction(f"AI response failed: {summarize_for_log(message.content)}", True)

    async def _on_message_completed(self, message: AIMessage) -> None:
        """
        Record a completed message in the interaction log.

        A turn is only visible in the audit trail if its prompts, reasoning and
        responses are recorded as they complete, so this is the single place the
        log learns what was said in this conversation.

        Args:
            message: The message that was completed
        """
        content = summarize_for_log(message.content)

        if message.source == AIMessageSource.REASONING:
            if content:
                self.record_interaction(f"AI reasoning: '{content}'")

        elif message.source == AIMessageSource.AI:
            if content:
                self.record_interaction(f"AI response: '{content}'")

            elif message.tool_calls:
                tools = ", ".join(tool_call_label(tc) for tc in message.tool_calls)
                self.record_interaction(f"AI requested tool calls: {tools}")

        elif message.source == AIMessageSource.USER and not message.tool_results:
            self._busy = True
            if message.user_name:
                self.record_interaction(f"AI '{message.user_name}' submitted prompt: '{content}'")

            else:
                attachment_note = f"\nattachments: {len(message.attachments)}" if message.attachments else ""
                self.record_interaction(f"Human submitted prompt: '{content}'{attachment_note}")

        elif message.source == AIMessageSource.USER_QUEUED:
            self.record_interaction(f"Human queued prompt: '{content}'")

    def context_id(self) -> str:
        """Return the stable context identifier."""
        return self._context_id

    def save_content_state(self) -> dict[str, Any]:
        """
        Return this conversation's content state as a JSON-safe dictionary.

        The message history lives in the transcript file at the path, so only
        the path is needed to reload it.  The current settings are also saved
        because a settings change made since the last message is held in memory
        only and would otherwise be lost on restore.

        Returns:
            Dictionary with path and settings keys.
        """
        return {
            "path": self._transcript.path(),
            "settings": self._transcript.conversation_settings().to_dict(),
        }

    def ai_transcript_conversation(self) -> AITranscriptConversation:
        """Return the backing AITranscriptConversation."""
        return self._transcript

    def update_conversation_settings(self, settings: AIConversationSettings) -> None:
        """
        Update conversation settings on the backing transcript.

        Broadcasts the new settings to the backing conversation and, if a view
        is attached, notifies it so it can refresh its display.

        Args:
            settings: New settings to apply.
        """
        self._transcript.update_conversation_settings(settings)
        if self._view is not None:
            self._view.update_conversation_settings(settings)

    def attach_view(self, view: ConversationContextView) -> None:
        """
        Make a frontend's view the one this conversation's view operations act on.

        Args:
            view: The view now showing this conversation.
        """
        self._view = view

    def detach_view(self, view: ConversationContextView) -> None:
        """
        Stop acting on a view that is going away.

        A view that is no longer the attached one is ignored, so a replacement
        attached first is never detached by the view it replaced.

        Args:
            view: The view that is going away.
        """
        if self._view is view:
            self._view = None

    def get_conversation_info(self) -> dict[str, Any]:
        """
        Return high-level metadata about the conversation.

        Returns:
            Dictionary with message_count, timestamps, models_used,
            total_tokens, parent reference, and version.
        """
        history = self._transcript.get_conversation_history()
        messages = history.get_messages()

        if not messages:
            return {
                "message_count": 0,
                "first_message_timestamp": None,
                "last_message_timestamp": None,
                "models_used": [],
                "total_tokens": history.get_token_counts(),
                "parent": self._serialize_parent(history.parent()),
                "version": history.version(),
            }

        models_used = list({msg.model for msg in messages if msg.model})

        return {
            "message_count": len(messages),
            "first_message_timestamp": messages[0].timestamp.isoformat(),
            "last_message_timestamp": messages[-1].timestamp.isoformat(),
            "models_used": models_used,
            "total_tokens": history.get_token_counts(),
            "parent": self._serialize_parent(history.parent()),
            "version": history.version(),
        }

    def read_messages(
        self,
        start_index: int | None = None,
        end_index: int | None = None,
        message_types: list[str] | None = None,
        limit: int | None = None,
    ) -> dict[str, Any]:
        """
        Read messages with optional filtering and pagination.

        Args:
            start_index: First message index to return (0-based, inclusive).
            end_index:   Last message index to return (0-based, inclusive).
            message_types: If given, only messages whose source matches one of
                these type strings are returned.
            limit:       Maximum number of messages to return.

        Returns:
            Dictionary with total_messages, returned_count, start_index,
            end_index, and a messages list.
        """
        if message_types is not None:
            valid_types = AIMessage.get_message_types()
            invalid = set(message_types) - valid_types
            assert not invalid, (
                f"Invalid message types: {', '.join(sorted(invalid))}. "
                f"Valid types: {', '.join(sorted(valid_types))}"
            )

        history = self._transcript.get_conversation_history()
        messages = history.get_messages()

        effective_start = max(0, start_index) if start_index is not None else 0
        effective_end = (
            min(len(messages) - 1, end_index) if end_index is not None
            else len(messages) - 1
        )

        filtered = messages[effective_start:effective_end + 1]

        if message_types:
            filtered = [m for m in filtered if m.source_str() in message_types]

        if limit and limit > 0:
            filtered = filtered[:limit]

        result_messages = []
        for msg in filtered:
            msg_dict = msg.to_transcript_dict()
            msg_dict["index"] = messages.index(msg)
            result_messages.append(msg_dict)

        return {
            "total_messages": len(messages),
            "returned_count": len(result_messages),
            "start_index": effective_start,
            "end_index": effective_end,
            "messages": result_messages,
        }

    def get_message_by_id_or_index(
        self,
        message_id: str | None = None,
        message_index: int | None = None,
    ) -> dict[str, Any] | None:
        """
        Return a single message by UUID or 0-based index.

        Args:
            message_id:    UUID of the message to retrieve.
            message_index: 0-based index of the message to retrieve.

        Returns:
            Message dict (with an added 'index' key) or None if not found.

        Raises:
            ValueError: If neither argument is provided.
        """
        if message_id is None and message_index is None:
            raise ValueError("Must provide either message_id or message_index")

        history = self._transcript.get_conversation_history()
        messages = history.get_messages()

        if message_index is not None:
            if 0 <= message_index < len(messages):
                msg = messages[message_index]
                msg_dict = msg.to_transcript_dict()
                msg_dict["index"] = message_index
                return msg_dict

            return None

        for idx, msg in enumerate(messages):
            if msg.id == message_id:
                msg_dict = msg.to_transcript_dict()
                msg_dict["index"] = idx
                return msg_dict

        return None

    def search_messages(
        self,
        search_text: str,
        case_sensitive: bool = False,
        message_types: list[str] | None = None,
        max_results: int = 50,
        regexp: bool = False,
    ) -> dict[str, Any]:
        """
        Search for text across all messages.

        Args:
            search_text:   Text or regular expression to search for.
            case_sensitive: Whether the search is case-sensitive.
            message_types: If given, only search messages of these types.
            max_results:   Maximum number of matches to return.
            regexp:        If True, treat search_text as a regular expression.

        Returns:
            Dictionary with search_text, case_sensitive, total_matches,
            returned_count, and a matches list.

        Raises:
            ValueError: If regexp is True and search_text is not a valid regex.
        """
        if message_types is not None:
            valid_types = AIMessage.get_message_types()
            invalid = set(message_types) - valid_types
            assert not invalid, (
                f"Invalid message types: {', '.join(sorted(invalid))}. "
                f"Valid types: {', '.join(sorted(valid_types))}"
            )

        if not search_text:
            return {
                "search_text": search_text,
                "case_sensitive": case_sensitive,
                "total_matches": 0,
                "returned_count": 0,
                "matches": [],
            }

        history = self._transcript.get_conversation_history()
        messages = history.get_messages()
        matches: list[dict[str, Any]] = []

        if regexp:
            flags = 0 if case_sensitive else re.IGNORECASE
            try:
                pattern = re.compile(search_text, flags)

            except re.error as e:
                raise ValueError(f"Invalid regular expression: {e}") from e

        else:
            pattern = None

        for idx, msg in enumerate(messages):
            if message_types and msg.source_str() not in message_types:
                continue

            content = msg.content

            if pattern is not None:
                for m in pattern.finditer(content):
                    pos = m.start()
                    context_start = max(0, pos - 50)
                    context_end = min(len(content), m.end() + 50)
                    matches.append({
                        "message_index": idx,
                        "message_id": msg.id,
                        "message_type": msg.source_str(),
                        "timestamp": msg.timestamp.isoformat(),
                        "match_position": pos,
                        "context_before": content[context_start:pos],
                        "match_text": m.group(),
                        "context_after": content[m.end():context_end],
                    })
                    if len(matches) >= max_results:
                        break

            else:
                search_str = search_text if case_sensitive else search_text.lower()
                haystack = content if case_sensitive else content.lower()
                pos = 0
                while True:
                    pos = haystack.find(search_str, pos)
                    if pos == -1:
                        break

                    context_start = max(0, pos - 50)
                    context_end = min(len(content), pos + len(search_text) + 50)
                    matches.append({
                        "message_index": idx,
                        "message_id": msg.id,
                        "message_type": msg.source_str(),
                        "timestamp": msg.timestamp.isoformat(),
                        "match_position": pos,
                        "context_before": content[context_start:pos],
                        "match_text": content[pos:pos + len(search_text)],
                        "context_after": content[pos + len(search_text):context_end],
                    })
                    if len(matches) >= max_results:
                        break

                    pos += 1

            if len(matches) >= max_results:
                break

        return {
            "search_text": search_text,
            "case_sensitive": case_sensitive,
            "total_matches": len(matches),
            "returned_count": len(matches),
            "matches": matches,
        }

    def scroll_to_message(
        self,
        message_id: str | None = None,
        message_index: int | None = None,
    ) -> dict[str, Any]:
        """
        Request that the attached view scroll to a specific message.

        Resolves the target message from history (so the result dict always
        contains the actual index), then asks the attached view to scroll.
        With no view attached the request fails, saying so.

        Args:
            message_id:    UUID of the message to scroll to.
            message_index: 0-based index of the message to scroll to.

        Returns:
            Dictionary with success, target_index, actual_index, message_id,
            and an optional error key.
        """
        if message_id is None and message_index is None:
            return {"success": False, "error": "Must provide either message_id or message_index"}

        history = self._transcript.get_conversation_history()
        messages = history.get_messages()

        # Resolve index from ID if needed
        if message_id is not None and message_index is None:
            for idx, msg in enumerate(messages):
                if msg.id == message_id:
                    message_index = idx
                    break

            if message_index is None:
                return {"success": False, "error": f"Message not found: {message_id}"}

        if message_index is not None and not 0 <= message_index < len(messages):
            return {
                "success": False,
                "error": f"Message index {message_index} out of range (0-{len(messages) - 1})",
            }

        actual_index = message_index
        actual_id = messages[actual_index].id if actual_index is not None else None

        if self._view is None:
            return {"success": False, "error": "No view is showing this conversation"}

        result = self._view.scroll_to_message(message_id=actual_id, message_index=actual_index)
        if isinstance(result, dict):
            return result

        return {
            "success": True,
            "target_index": message_index,
            "actual_index": actual_index,
            "message_id": actual_id,
        }

    @staticmethod
    def _serialize_parent(parent: Any) -> Any:
        """Serialize an AIConversationParent to a JSON-safe dict, or None."""
        if parent is None:
            return None

        return {"message_id": parent.message_id, "tool_call_id": parent.tool_call_id}

    def _get_history(self) -> AIConversationHistory:
        """Return the current conversation history."""
        return self._transcript.get_conversation_history()


def create_conversation_context(
    info: ContextInfo,
    parameters: dict[str, Any],
    default_settings: AIConversationSettings | None,
    log_interaction: ConversationInteractionLog,
) -> ConversationContext:
    """
    Build the model for a conversation context as it opens or is restored.

    A conversation created before it was opened, such as a fork or a delegated
    child, is adopted as it is.  Otherwise the transcript at the context's path
    is read, starting from the default settings.  A restored
    conversation then gets back the settings it had when the session was saved,
    which may have been changed since its last message.

    Args:
        info: The context being opened.
        parameters: The open parameters or restored content state: an optional
            transcript to adopt and, when restoring, the saved settings.
        default_settings: The settings a conversation read from its transcript
            starts from, or None to keep the conversation's own.
        log_interaction: Records an entry in the interaction log for the conversation.

    Returns:
        The conversation context.

    Raises:
        AIConversationTranscriptError: If the transcript cannot be read.
    """
    transcript = parameters.get("transcript")
    if transcript is None:
        transcript = AITranscriptConversation(info.path)
        history = transcript.read()

        # Establish a baseline for conversation settings.
        if default_settings is not None:
            transcript.update_conversation_settings(default_settings)

        transcript.load_message_history(history.get_messages())
        if history.attachments():
            transcript.get_conversation_history().restore_attachments(history.attachments())

        # Restore parent metadata from the transcript onto the ai_conversation history.
        # load_message_history calls clear() which discards it, so we reapply it here.
        transcript_parent = history.parent()
        if transcript_parent is not None:
            transcript.get_conversation_history().set_parent(transcript_parent)

    saved_settings = parameters.get("settings")
    if saved_settings is not None:
        try:
            transcript.update_conversation_settings(AIConversationSettings.from_dict(saved_settings))

        except (KeyError, ValueError):
            logging.getLogger("ConversationContext").warning(
                "Ignoring unreadable saved settings for conversation %s", info.path
            )

    return ConversationContext(info.context_id, transcript, log_interaction)
