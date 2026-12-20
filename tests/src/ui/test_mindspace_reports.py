"""Tests for the mindspace's interaction log and token usage as the window shows them, and for recording usage."""

import os

import pytest

from context.context_registry import ContextEvent
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel
from ui.mindspace_reports import UsageRecorder, log_page, usage_report


@pytest.fixture
def mindspace(tmp_path):
    """A real mindspace, open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def test_the_newest_log_entries_come_first_with_their_conversation(mindspace):
    """A log page lists the newest entries first, each with its level, text and conversation."""
    mindspace.add_interaction(MindspaceLogLevel.INFO, "first")
    mindspace.add_interaction(MindspaceLogLevel.ERROR, "second", context={"conversation": "a.conv"})
    page = log_page(mindspace, None)
    entries = [entry for entry in page["entries"] if entry["content"] in ("first", "second")]

    assert [(entry["content"], entry["level"], entry["conversation"]) for entry in entries] == [
        ("second", MindspaceLogLevel.ERROR.value, "a.conv"),
        ("first", MindspaceLogLevel.INFO.value, ""),
    ]
    assert entries[0]["sequence"] > entries[1]["sequence"]


def test_older_log_entries_are_read_a_page_at_a_time(mindspace):
    """Asking for the entries before one gives the page before it, and says whether there are older ones still."""
    for index in range(5):
        mindspace.add_interaction(MindspaceLogLevel.INFO, f"entry {index}")

    newest = log_page(mindspace, None, limit=2)
    assert newest["has_older"]
    before = newest["entries"][-1]["sequence"]
    older = log_page(mindspace, before, limit=2)

    assert [entry["sequence"] for entry in older["entries"]] == [before - 1, before - 2]
    assert log_page(mindspace, 1)["entries"] == []
    assert not log_page(mindspace, 1)["has_older"]


def test_usage_is_listed_by_model_most_used_first(mindspace):
    """Each model's tokens are listed with the name Humbug shows for it, the most used first."""
    mindspace.update_usage("openai", "small", 10, 5)
    mindspace.update_usage("anthropic", "large", 100, 50, cache_write_tokens=7, cache_read_tokens=3)
    models = usage_report(mindspace)["models"]

    assert [(model["provider"], model["model"]) for model in models] == [("anthropic", "large"), ("openai", "small")]
    assert (models[0]["input_tokens"], models[0]["output_tokens"], models[0]["cache_write_tokens"], models[0]["cache_read_tokens"]) == (100, 50, 7, 3)
    assert isinstance(models[0]["name"], str)


class _History:
    """A conversation's history whose totals the test sets."""

    def __init__(self) -> None:
        self.totals = [0, 0, 0, 0]
        self.on_usage_changed = None

    def set_on_usage_changed(self, callback) -> None:
        """Keep the callback, or None."""
        self.on_usage_changed = callback

    def get_token_counts(self) -> dict[str, int]:
        """Return the input and output totals."""
        return {"input_total": self.totals[0], "output_total": self.totals[1]}

    def get_cache_totals(self) -> dict[str, int]:
        """Return the cache totals."""
        return {"cache_write_total": self.totals[2], "cache_read_total": self.totals[3]}

    def changed(self, *totals: int) -> None:
        """Set the totals, as a completed message does, and say so."""
        self.totals = list(totals)
        assert self.on_usage_changed is not None
        self.on_usage_changed()


class _Settings:
    provider = "openai"
    model = "small"


class _Transcript:
    def __init__(self, history: _History) -> None:
        self._history = history

    def get_conversation_history(self) -> _History:
        """Return the history."""
        return self._history

    def conversation_settings(self) -> _Settings:
        """Return the model in use."""
        return _Settings()


class _Conversation:
    def __init__(self, history: _History) -> None:
        self._transcript = _Transcript(history)

    def ai_transcript_conversation(self) -> _Transcript:
        """Return the transcript."""
        return self._transcript


class _Info:
    def __init__(self, context_id: str) -> None:
        self.context_id = context_id


class _Registry:
    """A registry with conversations open in it, which can open more."""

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

    def open(self, context_id: str, history: _History) -> None:
        """Open a conversation."""
        self.models[context_id] = _Conversation(history)
        for callback in self.callbacks.get(ContextEvent.OPENED, []):
            callback(_Info(context_id), False, "")


class _Mindspace:
    """A mindspace that keeps what is recorded."""

    def __init__(self) -> None:
        self.registry = _Registry()
        self.recorded: list[tuple] = []

    def contexts(self) -> _Registry:
        """Return the registry."""
        return self.registry

    def update_usage(self, **usage) -> None:
        """Keep the usage."""
        self.recorded.append(tuple(usage.values()))


def test_usage_is_recorded_as_each_message_completes_from_when_the_conversation_opened():
    """Only what is used after a conversation opens is recorded, each message's change in the totals in turn."""
    mindspace = _Mindspace()
    history = _History()
    history.totals = [500, 200, 0, 0]
    mindspace.registry.open("already", history)
    recorder = UsageRecorder(mindspace)  # type: ignore[arg-type]
    recorder.start()
    history.changed(510, 204, 1, 2)
    history.changed(530, 210, 1, 2)

    assert mindspace.recorded == [("openai", "small", 10, 4, 1, 2), ("openai", "small", 20, 6, 0, 0)]


def test_a_conversation_opened_later_is_recorded_and_no_change_records_nothing():
    """A conversation opened after recording starts is recorded too; a message that used nothing adds nothing."""
    mindspace = _Mindspace()
    recorder = UsageRecorder(mindspace)  # type: ignore[arg-type]
    recorder.start()
    history = _History()
    mindspace.registry.open("later", history)
    history.changed(0, 0, 0, 0)
    history.changed(3, 1, 0, 0)

    assert mindspace.recorded == [("openai", "small", 3, 1, 0, 0)]


def test_stopping_leaves_conversations_unrecorded():
    """Once recording stops, no conversation's usage is recorded and new conversations are not watched."""
    mindspace = _Mindspace()
    history = _History()
    mindspace.registry.open("a", history)
    recorder = UsageRecorder(mindspace)  # type: ignore[arg-type]
    recorder.start()
    recorder.stop()

    assert history.on_usage_changed is None
    assert mindspace.registry.callbacks[ContextEvent.OPENED] == []
