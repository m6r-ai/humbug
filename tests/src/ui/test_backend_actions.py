"""Tests for what the settings dialog's AI Backends page does beyond saving settings."""

import asyncio
import json

import pytest

from ai import AIManager
from ai.ai_backend_settings import AIBackendSettings
from ai.ai_conversation_settings import AIConversationSettings
from http_client import ClientConnectorError, ClientResponseError, ServerTimeoutError
from ui.backend_actions import BackendActions, fetch_error_message, pull_error_message
from user.user_settings import UserSettings


class _Backend:
    """A backend that lists the models it is given, or raises what it is given, and records how it was reached."""

    reached: list[tuple[str, str]] = []
    models: list[str] = []
    failure: Exception | None = None

    def __init__(self, api_key: str, api_url: str) -> None:
        _Backend.reached.append((api_key, api_url))

    async def fetch_models(self) -> list[str]:
        """Return the models, or fail."""
        if _Backend.failure is not None:
            raise _Backend.failure

        return list(_Backend.models)

    async def test_connection(self) -> None:
        """Succeed, or fail as fetching would."""
        await self.fetch_models()


@pytest.fixture
def actions(tmp_path, monkeypatch):
    """Backend actions whose "openai" backend is the stand-in, with a saved key and URL, keeping fetched models in a file of the test's own."""
    monkeypatch.setattr(AIManager, "get_backend_class", lambda _self, provider: _Backend if provider == "openai" else None)
    _Backend.reached = []
    _Backend.models = ["model-one", "model-two"]
    _Backend.failure = None
    settings = UserSettings()
    settings.ai_backends["openai"] = AIBackendSettings(enabled=True, api_key="saved-key", url="https://saved.example")
    cache = tmp_path / "fetched-models.json"
    yield BackendActions(lambda: settings, str(cache)), cache

    for model in ("model-one", "model-two"):
        AIConversationSettings.remove_fetched_model(model, "openai")


def test_a_connection_is_tested_with_the_saved_key_and_url_when_none_is_typed(actions):
    """With no key or URL typed, a backend is reached with those saved, and success is reported as the Qt desktop reports it."""
    backend_actions, _cache = actions

    assert asyncio.run(backend_actions.test_connection("openai", "", "")) == "Connection successful."
    assert _Backend.reached == [("saved-key", "https://saved.example")]


def test_a_typed_key_and_url_are_used_in_place_of_those_saved(actions):
    """A key or URL typed into the dialog is the one tried."""
    backend_actions, _cache = actions
    asyncio.run(backend_actions.test_connection("openai", "typed-key", "https://typed.example"))

    assert _Backend.reached == [("typed-key", "https://typed.example")]


def test_a_failed_connection_says_why(actions):
    """A backend that refuses the key is reported with the reason the Qt desktop gives."""
    backend_actions, _cache = actions
    _Backend.failure = ClientResponseError(401, "unauthorised")

    with pytest.raises(ValueError, match="Invalid API key"):
        asyncio.run(backend_actions.test_connection("openai", "", ""))


def test_an_unknown_backend_is_refused(actions):
    """A backend Humbug does not have cannot be tried."""
    backend_actions, _cache = actions

    with pytest.raises(ValueError, match="Unknown provider"):
        asyncio.run(backend_actions.test_connection("nobody", "", ""))


def test_updating_models_adds_those_the_backend_lists_and_keeps_them(actions):
    """The models a backend lists are offered, kept in the fetched-models cache, and counted once."""
    backend_actions, cache = actions

    assert asyncio.run(backend_actions.update_models("openai", "", "")) == "Added 2 new model(s)."
    assert backend_actions.fetched_models("openai") == ["model-one", "model-two"]
    assert sorted(json.loads(cache.read_text())["openai"]) == ["model-one", "model-two"]
    assert asyncio.run(backend_actions.update_models("openai", "", "")) == "List already up to date."


def test_a_fetched_model_can_be_removed(actions):
    """A model added from a backend's list stops being offered, and the cache forgets it."""
    backend_actions, cache = actions
    asyncio.run(backend_actions.update_models("openai", "", ""))
    backend_actions.remove_model("openai", "model-one")

    assert backend_actions.fetched_models("openai") == ["model-two"]
    assert json.loads(cache.read_text())["openai"] == ["model-two"]


def test_a_model_that_was_not_fetched_cannot_be_removed(actions):
    """Only a model added from a backend's list can be removed this way."""
    backend_actions, _cache = actions

    with pytest.raises(ValueError):
        backend_actions.remove_model("openai", "never-fetched")


@pytest.mark.parametrize("error, backend, expected", [
    (ClientConnectorError("refused"), "openai", "Could not connect — check the URL"),
    (ClientConnectorError("refused"), "ollama", "is it running?"),
    (ClientResponseError(403, "no"), "openai", "Access denied (403)"),
    (ClientResponseError(404, "no"), "openai", "Models endpoint not found (404)"),
    (ClientResponseError(429, "no"), "openai", "Rate limited (429)"),
    (ClientResponseError(503, "no"), "openai", "Provider server error (503)"),
    (ServerTimeoutError("slow"), "openai", "Request timed out"),
])
def test_a_failure_is_explained_as_the_qt_desktop_explains_it(error, backend, expected):
    """Each kind of failure to reach a backend has the Qt desktop's explanation."""
    assert expected in fetch_error_message(error, backend)


@pytest.mark.parametrize("error, expected", [
    (ValueError("pull model manifest: file does not exist"), "Model not found"),
    (ClientConnectorError("refused"), "is it running?"),
    (ClientResponseError(500, "no"), "Pull failed: HTTP 500"),
])
def test_a_failed_pull_is_explained_as_the_qt_desktop_explains_it(error, expected):
    """Each kind of failure to pull a model has the Qt desktop's explanation."""
    assert expected in pull_error_message(error)
