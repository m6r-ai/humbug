"""Tests that a transcript keeps where the AI's context starts and the messages waiting to be read."""

import asyncio
import json

from ai import AIMessage, AIMessageSource
from ai.ai_conversation_history import AIConversationHistory
from ai_transcript_conversation import AITranscriptConversation
from ai_transcript_conversation.ai_conversation_transcript_handler import AIConversationTranscriptHandler


def test_context_start_and_waiting_messages_survive_a_round_trip(tmp_path) -> None:
    """Both are written to the transcript and read back as they were."""
    path = str(tmp_path / "chat.conv")
    handler = AIConversationTranscriptHandler(path)
    brief = AIMessage.create(AIMessageSource.USER, "brief")
    waiting = AIMessage.create(AIMessageSource.USER_QUEUED, "report", user_name="Helper")
    handler.write(AIConversationHistory(
        messages=[AIMessage.create(AIMessageSource.USER, "old"), brief], context_start=brief.id,
        pending_messages=[waiting],
    ))

    history = handler.read()
    assert history.context_start() == brief.id
    assert [(m.content, m.user_name) for m in history.pending_messages()] == [("report", "Helper")]


def test_transcript_without_them_reads_as_before(tmp_path) -> None:
    """A transcript that never used either is written without them and read with none."""
    path = str(tmp_path / "chat.conv")
    handler = AIConversationTranscriptHandler(path)
    handler.write(AIConversationHistory(messages=[AIMessage.create(AIMessageSource.USER, "hello")]))

    with open(path, encoding="utf-8") as handle:
        data = json.load(handle)

    assert "context_start" not in data["metadata"] and "pending" not in data
    history = handler.read()
    assert history.context_start() == "" and history.pending_messages() == []


def test_queued_message_is_written_at_once(tmp_path) -> None:
    """A message that has to wait to be read is in the transcript file before anything else happens."""
    path = str(tmp_path / "lead.conv")
    transcript = AITranscriptConversation(path)
    inner = transcript.inner_conversation()

    async def start_ai() -> None:
        """Stand in for the AI request, leaving the turn under way."""

    setattr(inner, "_start_ai", start_ai)

    async def run() -> None:
        await transcript.submit_message(None, "start")
        await inner.submit_message("Helper", "report", interrupts=False)

    asyncio.run(run())
    assert [m.content for m in AIConversationTranscriptHandler(path).read().pending_messages()] == ["report"]
    transcript.close()
