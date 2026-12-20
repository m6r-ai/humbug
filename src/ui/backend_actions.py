import logging
import os
from collections.abc import Callable

from ai import AIManager
from ai.ai_conversation_settings import AIConversationSettings
from ai.ollama.ollama_backend import OllamaBackend
from http_client import ClientConnectorError, ClientResponseError, ServerTimeoutError
from user.user_settings import UserSettings


_OLLAMA_NOT_FOUND_HINTS = ("file does not exist", "not found", "no such")
_OLLAMA_NOT_RUNNING = "Could not connect to Ollama — is it running?"


def fetch_error_message(exc: Exception, backend_id: str) -> str:
    """
    Return the one-line message the Qt desktop shows when a backend cannot be reached or its models listed.

    Args:
        exc: What the backend raised.
        backend_id: The backend, since a local Ollama that cannot be reached is most likely not running.
    """
    if isinstance(exc, ClientConnectorError):
        if backend_id == "ollama":
            return f"{_OLLAMA_NOT_RUNNING} ({str(exc)[:80]})"

        return f"Could not connect — check the URL and your network. ({str(exc)[:80]})"

    if isinstance(exc, ClientResponseError):
        status = exc.status()
        messages = {
            401: f"Invalid API key — please check your key and try again. ({status})",
            403: f"Access denied ({status}) — your key may not have model-list permission.",
            404: f"Models endpoint not found ({status}) — check the API URL.",
            429: f"Rate limited ({status}) — wait a moment then try again.",
        }
        if status in messages:
            return messages[status]

        if status >= 500:
            return f"Provider server error ({status}) — try again later."

        return f"Failed: HTTP {status}: {exc.message()}"

    if isinstance(exc, ServerTimeoutError):
        return "Request timed out — the provider took too long to respond."

    return f"Failed: {str(exc)[:80]}"


def pull_error_message(exc: Exception) -> str:
    """Return the one-line message the Qt desktop shows when Ollama cannot pull a model."""
    if isinstance(exc, ValueError):
        if any(hint in str(exc).lower() for hint in _OLLAMA_NOT_FOUND_HINTS):
            return "Model not found — check the name at ollama.com/library."

        return f"Pull failed: {str(exc)[:80]}"

    if isinstance(exc, ClientConnectorError):
        return f"{_OLLAMA_NOT_RUNNING} ({str(exc)[:80]})"

    if isinstance(exc, ClientResponseError):
        if exc.status() == 404:
            return f"Model not found — check the name at ollama.com/library. ({exc.status()})"

        return f"Pull failed: HTTP {exc.status()}"

    if isinstance(exc, ServerTimeoutError):
        return "Pull failed: timeout"

    return f"Pull failed: {str(exc)[:80]}"


class BackendActions:
    """
    What the settings dialog's AI Backends page does beyond saving settings, as the Qt desktop's does.

    It tests a connection, adds the models a backend lists to those offered,
    removes models added that way, and has a local Ollama pull a model.  The
    models added are kept in the cache the Qt desktop keeps them in, so every
    window offers the same ones.  A backend is reached with the key and URL
    typed into the dialog, or, where none is typed, those already saved.
    """

    def __init__(self, user_settings: Callable[[], UserSettings], cache_path: str | None = None) -> None:
        """
        Args:
            user_settings: Returns the user's settings, for a backend's saved key and URL.
            cache_path: Where the models fetched from backends are kept: by
                default where the Qt desktop and the settings store keep them.
        """
        self._user_settings = user_settings
        self._cache_path = cache_path or os.path.join(os.path.expanduser("~"), ".humbug", "fetched-models.json")
        self._logger = logging.getLogger("BackendActions")

    def _backend(self, backend_id: str, api_key: str, url: str) -> object:
        """
        Return a backend to try, with the key and URL typed, or else those saved.

        Raises:
            ValueError: If there is no such backend.
        """
        manager = AIManager()
        backend_class = manager.get_backend_class(backend_id)
        if backend_class is None:
            raise ValueError("Unknown provider.")

        saved = self._user_settings().ai_backends.get(backend_id)
        key = api_key or (saved.api_key if saved is not None else "")
        address = url or (saved.url if saved is not None else "") or manager.get_default_url(backend_id)
        return backend_class(api_key=key, api_url=address)

    async def test_connection(self, backend_id: str, api_key: str, url: str) -> str:
        """
        Return the message saying a backend could be reached.

        Raises:
            ValueError: With the message to show, if it could not be.
        """
        backend = self._backend(backend_id, api_key, url)
        try:
            await backend.test_connection()  # type: ignore[attr-defined]

        except Exception as e:  # pylint: disable=broad-except
            self._logger.warning("test_connection failed for %s: %s", backend_id, e)
            raise ValueError(fetch_error_message(e, backend_id)) from e

        return "Connection successful."

    async def update_models(self, backend_id: str, api_key: str, url: str) -> str:
        """
        Add the models a backend lists to those offered, and return what was added.

        Raises:
            ValueError: With the message to show, if the backend could not list them.
        """
        backend = self._backend(backend_id, api_key, url)
        try:
            model_ids = await backend.fetch_models()  # type: ignore[attr-defined]

        except Exception as e:  # pylint: disable=broad-except
            self._logger.warning("fetch_models failed for %s: %s", backend_id, e)
            raise ValueError(fetch_error_message(e, backend_id)) from e

        if backend_id == "ollama" and not model_ids:
            return "No installed models found."

        newly_added, _ = AIConversationSettings.register_fetched_models(model_ids, backend_id)
        AIConversationSettings.save_fetched_models_cache(self._cache_path)
        if backend_id == "ollama":
            return f"Added {len(newly_added)} model(s)." if newly_added else "Local model list already up to date."

        return f"Added {len(newly_added)} new model(s)." if newly_added else "List already up to date."

    def fetched_models(self, backend_id: str) -> list[str]:
        """Return the models added from a backend's list, which can be removed."""
        return sorted(model for model, _provider in AIConversationSettings.get_fetched_models_by_provider(backend_id))

    def remove_model(self, backend_id: str, model: str) -> None:
        """
        Stop offering a model added from a backend's list.

        Raises:
            ValueError: If the model was not added that way.
        """
        if not AIConversationSettings.remove_fetched_model(model, backend_id):
            raise ValueError(f"{model} is not a fetched model")

        AIConversationSettings.save_fetched_models_cache(self._cache_path)

    async def pull_model(self, url: str, model: str, on_progress: Callable[[str], None]) -> str:
        """
        Have a local Ollama pull a model, reporting its progress, and offer it.

        Raises:
            ValueError: With the message to show, if it could not be pulled.
        """
        backend = self._backend("ollama", "", url)
        assert isinstance(backend, OllamaBackend)
        try:
            await backend.pull_model(model, on_progress)

        except Exception as e:  # pylint: disable=broad-except
            self._logger.warning("pull_model failed for %s: %s", model, e)
            raise ValueError(pull_error_message(e)) from e

        AIConversationSettings.register_fetched_models([model], "ollama")
        AIConversationSettings.save_fetched_models_cache(self._cache_path)
        return f"'{model}' installed successfully."
