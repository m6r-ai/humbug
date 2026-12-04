"""Unified transcript handling for conversations."""

import json
import logging
import os
import time
import uuid
from typing import Any

from ai import AIConversationHistory, AIConversationParent
from ai.ai_message import AIMessage

from ai_transcript_conversation.ai_conversation_transcript_error import (
    AIConversationTranscriptError, AIConversationTranscriptFormatError, AIConversationTranscriptIOError
)


class FloatOneDecimalEncoder(json.JSONEncoder):
    """JSON encoder that formats floats to one decimal place."""
    def default(self, o: Any) -> Any:
        """
        Convert object to JSON serializable form.

        Args:
            o: Object to convert

        Returns:
            JSON serializable representation
        """
        if isinstance(o, float):
            return round(o, 1)

        return super().default(o)


class AIConversationTranscriptHandler:
    """Handles reading and writing conversation transcripts."""

    def __init__(self, filename: str):
        """
        Initialize transcript handler for a conversation.

        Args:
            filename: Full path to transcript file
        """
        self._filename = filename
        self._logger = logging.getLogger("AIConversationTranscriptHandler")

        if not os.path.exists(filename):
            self._initialize_file()

    def get_path(self) -> str:
        """
        Get the transcript file path.

        Returns:
            str: Full path to the transcript file
        """
        return self._filename

    def _atomic_replace(self, temp_file: str, target_file: str) -> None:
        """
        Atomically replace target file with temp file, with retry logic.

        This method implements retry logic to handle transient file locking issues
        that can occur on any platform, but are particularly common on Windows.

        Args:
            temp_file: Path to temporary file
            target_file: Path to target file to replace

        Raises:
            OSError: If replacement fails after all retries
        """
        max_retries = 4
        retry_delay = 0.05  # seconds

        for attempt in range(max_retries):
            try:
                os.replace(temp_file, target_file)
                return

            except PermissionError as e:
                if attempt < max_retries - 1:
                    self._logger.warning(
                        "File replace failed (attempt %d/%d), retrying: %s",
                        attempt + 1,
                        max_retries,
                        str(e)
                    )
                    time.sleep(retry_delay * (attempt + 1))  # Linear backoff
                    continue

                # All retries exhausted
                raise e

    def set_path(self, new_path: str) -> None:
        """
        Set the transcript file path.

        Args:
            new_path: New path for the transcript file
        """
        self._filename = new_path

    def _initialize_file(self) -> None:
        """
        Initialize a new transcript file with metadata.

        Raises:
            AIConversationTranscriptIOError: If file creation fails
        """
        metadata = {
            "metadata": {
                "version": "0.1",
                "id": str(uuid.uuid4()),
                "parent": None
            },
            "conversation": []
        }

        try:
            with open(self._filename, 'w', encoding='utf-8') as f:
                json.dump(metadata, f, indent=2, cls=FloatOneDecimalEncoder)

        except Exception as e:
            raise AIConversationTranscriptIOError(
                f"Failed to create transcript file: {str(e)}"
            ) from e

    def _validate_transcript_data(self, data: dict) -> None:
        """
        Validate transcript file structure.

        Args:
            data: Loaded transcript data

        Raises:
            AIConversationTranscriptFormatError: If transcript format is invalid
        """
        if not isinstance(data, dict):
            raise AIConversationTranscriptFormatError("Root element must be object")

        if "metadata" not in data or "conversation" not in data:
            raise AIConversationTranscriptFormatError("Missing required fields")

        # attachments is optional for backwards compatibility with old transcripts
        if "attachments" in data and not isinstance(data["attachments"], dict):
            raise AIConversationTranscriptFormatError("Attachments must be an object")

        metadata = data["metadata"]
        if not isinstance(metadata, dict):
            raise AIConversationTranscriptFormatError("Metadata must be object")

        if "version" not in metadata:
            raise AIConversationTranscriptFormatError("Missing version in metadata")

        if not isinstance(data["conversation"], list):
            raise AIConversationTranscriptFormatError("Conversation must be array")

    def _parse_parent(self, raw_parent: Any) -> AIConversationParent | None:
        """
        Parse parent metadata from transcript.

        Accepts both the legacy string format and the current dict format.
        The legacy string format is silently discarded since it carried no
        useful relationship information.

        Args:
            raw_parent: Raw parent value from transcript metadata

        Returns:
            AIConversationParent if valid structured parent data present, else None
        """
        if raw_parent is None:
            return None

        if isinstance(raw_parent, dict):
            message_id = raw_parent.get("message_id")
            tool_call_id = raw_parent.get("tool_call_id")
            if isinstance(message_id, str) and isinstance(tool_call_id, str):
                return AIConversationParent(
                    message_id=message_id,
                    tool_call_id=tool_call_id
                )

        return None

    def read(self) -> AIConversationHistory:
        """
        Read and validate transcript file.

        Returns:
            AIConversationHistory containing messages and metadata

        Raises:
            AIConversationTranscriptFormatError: If transcript format is invalid
            AIConversationTranscriptIOError: If file operations fail
        """
        try:
            with open(self._filename, 'r', encoding='utf-8') as f:
                data = json.load(f)

        except json.JSONDecodeError as e:
            raise AIConversationTranscriptFormatError(f"Invalid JSON: {str(e)}") from e

        except Exception as e:
            raise AIConversationTranscriptIOError(f"Failed to read transcript: {str(e)}") from e

        self._validate_transcript_data(data)

        # Convert transcript messages to AIMessage objects
        messages = []
        for msg in data["conversation"]:
            try:
                message = AIMessage.from_transcript_dict(msg)
                messages.append(message)

            except ValueError as e:
                raise AIConversationTranscriptFormatError(f"Invalid message format: {str(e)}") from e

        parent = self._parse_parent(data["metadata"].get("parent"))
        conversation_uuid, assigned = self._resolve_conversation_uuid(data["metadata"])
        forked_from = self._parse_forked_from(data["metadata"].get("forked_from"))

        # Load attachments — absent in old transcripts, treat as empty
        attachments = {}
        raw_attachments = data.get("attachments", {})
        for guid, attachment_data in raw_attachments.items():
            if not isinstance(attachment_data, dict):
                raise AIConversationTranscriptFormatError(
                    f"Attachment '{guid}' must be an object"
                )

            for field in ("filename", "type", "content"):
                if field not in attachment_data:
                    raise AIConversationTranscriptFormatError(
                        f"Attachment '{guid}' missing required field '{field}'"
                    )

            attachments[guid] = {
                "filename": attachment_data["filename"],
                "type": attachment_data["type"],
                "content": attachment_data["content"],
            }

        context_start = data["metadata"].get("context_start")
        pending = []
        raw_pending = data.get("pending", [])
        if not isinstance(raw_pending, list):
            raise AIConversationTranscriptFormatError("Pending messages must be an array")

        for msg in raw_pending:
            try:
                pending.append(AIMessage.from_transcript_dict(msg))

            except ValueError as e:
                raise AIConversationTranscriptFormatError(f"Invalid pending message format: {str(e)}") from e

        history = AIConversationHistory(
            messages=messages,
            version=data["metadata"]["version"],
            parent=parent,
            attachments=attachments,
            conversation_uuid=conversation_uuid,
            forked_from=forked_from,
            context_start=context_start if isinstance(context_start, str) else "",
            pending_messages=pending,
        )

        if assigned:
            self._persist_assigned_identifier(history)

        return history

    def _resolve_conversation_uuid(self, metadata: dict) -> tuple[str, bool]:
        """
        Return the transcript's identifier, assigning one when it has none.

        A transcript written before identifiers existed is given one the first
        time it is opened.  The caller persists that assignment before returning,
        so the value activity is attributed to is the value the file carries; an
        identifier assigned in memory only would be replaced by a different one
        on the next read.

        Args:
            metadata: The transcript's metadata, updated in place.

        Returns:
            The conversation's identifier, and whether it was just assigned.
        """
        conversation_uuid = metadata.get("id")
        if isinstance(conversation_uuid, str) and conversation_uuid:
            return conversation_uuid, False

        conversation_uuid = str(uuid.uuid4())
        metadata["id"] = conversation_uuid
        self._logger.info("Assigned identifier %s to transcript '%s'", conversation_uuid, self._filename)
        return conversation_uuid, True

    def _persist_assigned_identifier(self, history: AIConversationHistory) -> None:
        """
        Write a newly assigned identifier back to the transcript.

        Failing to persist is not fatal: the conversation is still usable and is
        attributed for this session, and the next read attempts the assignment
        again.  It is logged, because until it succeeds every entry that names
        the conversation refers to an identifier no file carries.

        Args:
            history: The history whose identifier was just assigned.
        """
        try:
            self.write(history)

        except AIConversationTranscriptError as e:
            self._logger.error(
                "Failed to persist the identifier assigned to transcript '%s': %s",
                self._filename, e,
            )

    @staticmethod
    def _parse_forked_from(raw_forked_from: Any) -> dict | None:
        """
        Parse the provenance recorded when a transcript was forked.

        Args:
            raw_forked_from: Raw provenance value from transcript metadata.

        Returns:
            Provenance describing the conversation the transcript came from, or
            None when it was not forked or the record is unreadable.
        """
        if not isinstance(raw_forked_from, dict):
            return None

        source_id = raw_forked_from.get("id")
        if not isinstance(source_id, str) or not source_id:
            return None

        message_id = raw_forked_from.get("message_id")
        return {
            "id": source_id,
            "message_id": message_id if isinstance(message_id, str) else "",
        }

    def duplicate(self, destination_path: str) -> None:
        """
        Copy this transcript to a new one with a new identity and recorded provenance.

        A duplicate is a new line of work, so it must not inherit the source's
        identifier: two transcripts claiming one identity would make every later
        attribution ambiguous.  The source becomes the fork's recorded origin.

        Args:
            destination_path: Path the duplicate is written to.

        Raises:
            AIConversationTranscriptError: The source could not be read or the
                duplicate could not be written.
        """
        history = self.read()
        messages = history.get_messages()
        forked_from = {
            "id": history.conversation_uuid(),
            "message_id": messages[-1].id if messages else "",
        }

        duplicate = AIConversationHistory(
            messages=messages,
            version=history.version(),
            parent=None,
            attachments=history.attachments(),
            conversation_uuid=str(uuid.uuid4()),
            forked_from=forked_from,
        )
        AIConversationTranscriptHandler(destination_path).write(duplicate)

    def write(self, history: AIConversationHistory) -> None:
        """
        Write a conversation history to the transcript file.

        Args:
            history: AIConversationHistory object containing messages and metadata

        Raises:
            AIConversationTranscriptFormatError: If transcript format is invalid
            AIConversationTranscriptIOError: If file operations fail
        """
        try:
            # Convert messages to transcript format
            transcript_messages = [msg.to_transcript_dict() for msg in history.get_messages()]

            # Serialize parent reference
            parent = history.parent()
            parent_data = None
            if parent is not None:
                parent_data = {
                    "message_id": parent.message_id,
                    "tool_call_id": parent.tool_call_id
                }

            # Create the full transcript structure
            metadata: dict[str, Any] = {
                "version": history.version(),
                "id": history.conversation_uuid(),
                "parent": parent_data,
                "forked_from": history.forked_from()
            }
            data: dict[str, Any] = {
                "metadata": metadata,
                "attachments": history.attachments(),
                "conversation": transcript_messages
            }
            # Both are written only when set, so a transcript that never used them reads as it did.
            if history.context_start():
                metadata["context_start"] = history.context_start()

            pending = history.pending_messages()
            if pending:
                data["pending"] = [msg.to_transcript_dict() for msg in pending]

            # Write to temp file then rename for atomic operation
            temp_file = f"{self._filename}.tmp"
            with open(temp_file, 'w', encoding='utf-8') as f:
                json.dump(data, f, indent=2, cls=FloatOneDecimalEncoder)

            # Atomic replace
            self._atomic_replace(temp_file, self._filename)

        except Exception as e:
            # Clean up temp file if it exists
            try:
                temp_file = f"{self._filename}.tmp"
                if os.path.exists(temp_file):
                    os.remove(temp_file)

            except Exception as backup_error:
                self._logger.error("Failed to clean up temp file: %s", str(backup_error))

            raise AIConversationTranscriptIOError(
                f"Failed to replace messages in transcript: {str(e)}"
            ) from e
