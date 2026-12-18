"""Tests for the conversation context model and its factory."""

import os
from typing import Any

from ai import (
    AIConversation, AIConversationHistory, AIConversationParent, AIConversationSettings, AIMessage, AIMessageSource
)
from ai_transcript_conversation import AITranscriptConversation
from context.context_info import ContextInfo
from conversation_context.conversation_context import ConversationContext, create_conversation_context


def _info(path: str) -> ContextInfo:
    """Return the ContextInfo of a conversation context."""
    return ContextInfo(
        context_id="ctx-1", context_type="conversation", path=path, title="conv", is_modified=False,
    )


def _write_transcript(path: str, parent: AIConversationParent | None = None) -> None:
    """Write a two-message transcript to path."""
    history = AIConversationHistory(
        messages=[
            AIMessage.create(AIMessageSource.USER, "a question"),
            AIMessage.create(AIMessageSource.AI, "an answer"),
        ],
        parent=parent,
    )
    AITranscriptConversation(path).set_conversation_history(history)


def _no_log(_conversation: AIConversation, _content: str, _is_error: bool) -> None:
    """Record nothing, for tests that are not about the interaction log."""


def _settings(model: str) -> AIConversationSettings:
    """Return conversation settings naming a model."""
    return AIConversationSettings(model=model, provider="provider-a", temperature=0.5)


class _RecordingView:
    """A conversation view that records what it is asked to do."""

    def __init__(self) -> None:
        self.scrolls: list[tuple[str | None, int | None]] = []
        self.settings: list[AIConversationSettings] = []

    def scroll_to_message(self, message_id: str | None = None, message_index: int | None = None) -> dict[str, Any]:
        self.scrolls.append((message_id, message_index))
        return {"success": True, "actual_index": message_index}

    def update_conversation_settings(self, new_settings: AIConversationSettings) -> None:
        self.settings.append(new_settings)


class TestCreateConversationContext:
    """The factory builds a working conversation without any frontend."""

    def test_a_transcript_is_read_into_the_conversation(self, tmp_path) -> None:
        """Opening by path loads the transcript's messages."""
        path = str(tmp_path / "c.conv")
        _write_transcript(path)

        context = create_conversation_context(_info(path), {}, None, _no_log)

        assert context.get_conversation_info()["message_count"] == 2

    def test_a_transcript_starts_from_the_default_settings(self, tmp_path) -> None:
        """A conversation read from its transcript gets the default settings."""
        path = str(tmp_path / "c.conv")
        _write_transcript(path)

        context = create_conversation_context(_info(path), {}, _settings("default-model"), _no_log)

        assert context.ai_transcript_conversation().conversation_settings().model == "default-model"

    def test_the_parent_link_is_kept(self, tmp_path) -> None:
        """A delegated child read from its transcript still names its parent."""
        path = str(tmp_path / "c.conv")
        _write_transcript(path, parent=AIConversationParent(message_id="m-1", tool_call_id="t-1"))

        context = create_conversation_context(_info(path), {}, None, _no_log)

        assert context.get_conversation_info()["parent"] == {"message_id": "m-1", "tool_call_id": "t-1"}

    def test_a_supplied_transcript_is_adopted_as_it_is(self, tmp_path) -> None:
        """A conversation created before opening keeps its own settings and history."""
        transcript = AITranscriptConversation(str(tmp_path / "fork.conv"))
        transcript.update_conversation_settings(_settings("chosen-model"))

        context = create_conversation_context(
            _info(transcript.path()), {"transcript": transcript}, _settings("default-model"), _no_log
        )

        assert context.ai_transcript_conversation() is transcript
        assert transcript.conversation_settings().model == "chosen-model"

    def test_a_restored_conversation_gets_back_its_saved_settings(self, tmp_path) -> None:
        """Settings changed since the last message survive a save and restore."""
        path = str(tmp_path / "c.conv")
        _write_transcript(path)
        original = create_conversation_context(_info(path), {}, _settings("default-model"), _no_log)
        original.update_conversation_settings(_settings("changed-model"))

        restored = create_conversation_context(_info(path), original.save_content_state(), _settings("default-model"), _no_log)

        assert restored.ai_transcript_conversation().conversation_settings().model == "changed-model"

    def test_unreadable_saved_settings_leave_the_defaults(self, tmp_path) -> None:
        """Saved settings that cannot be read are ignored rather than failing the restore."""
        path = str(tmp_path / "c.conv")
        _write_transcript(path)

        context = create_conversation_context(
            _info(path), {"path": path, "settings": {"model": "x"}}, _settings("default-model"), _no_log
        )

        assert context.ai_transcript_conversation().conversation_settings().model == "default-model"


class TestView:
    """The context acts on the view a frontend has attached."""

    def _context(self, tmp_path) -> ConversationContext:
        path = str(tmp_path / "c.conv")
        _write_transcript(path)
        return create_conversation_context(_info(path), {}, None, _no_log)

    def test_scrolling_without_a_view_fails_and_says_why(self, tmp_path) -> None:
        """With no view attached, a scroll request reports that nothing is showing the conversation."""
        result = self._context(tmp_path).scroll_to_message(message_index=1)

        assert result["success"] is False
        assert "No view" in result["error"]

    def test_scrolling_acts_on_the_attached_view(self, tmp_path) -> None:
        """A scroll to a message that exists is passed to the view with its id."""
        context = self._context(tmp_path)
        view = _RecordingView()
        context.attach_view(view)

        result = context.scroll_to_message(message_index=1)

        assert result["success"] is True
        assert view.scrolls[0][1] == 1
        assert view.scrolls[0][0] is not None

    def test_applied_settings_are_shown_by_the_view(self, tmp_path) -> None:
        """Settings applied to the conversation are passed to the attached view."""
        context = self._context(tmp_path)
        view = _RecordingView()
        context.attach_view(view)

        context.update_conversation_settings(_settings("new-model"))

        assert [s.model for s in view.settings] == ["new-model"]
        assert context.ai_transcript_conversation().conversation_settings().model == "new-model"

    def test_settings_apply_without_a_view(self, tmp_path) -> None:
        """With no view attached, settings still reach the conversation."""
        context = self._context(tmp_path)

        context.update_conversation_settings(_settings("new-model"))

        assert context.ai_transcript_conversation().conversation_settings().model == "new-model"

    def test_a_replaced_view_cannot_detach_its_replacement(self, tmp_path) -> None:
        """A view going away after another has been attached leaves the new one attached."""
        context = self._context(tmp_path)
        old_view = _RecordingView()
        new_view = _RecordingView()
        context.attach_view(old_view)
        context.attach_view(new_view)
        context.detach_view(old_view)

        context.scroll_to_message(message_index=0)

        assert len(new_view.scrolls) == 1
        assert not old_view.scrolls


def test_the_transcript_path_is_what_is_persisted(tmp_path) -> None:
    """The content state names the transcript, so a restore reads the same file."""
    path = str(tmp_path / "c.conv")
    _write_transcript(path)

    state = create_conversation_context(_info(path), {}, None, _no_log).save_content_state()

    assert os.path.samefile(state["path"], path)
