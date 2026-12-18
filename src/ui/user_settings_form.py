from dataclasses import replace
from typing import Any, TypeGuard

from ai import AIBackendSettings, AIManager
from user.color_theme import ColorTheme
from user.user_file_sort_order import UserFileSortOrder
from user.user_settings import UserSettings


SWITCHES = ("allow_external_file_access", "allow_external_http_access")
LISTS = ("external_file_allowlist", "external_file_denylist", "external_http_allowlist", "external_http_denylist")
MAX_LIST_ENTRIES = 1000
MAX_TEXT = 4096


def settings_for_window(settings: UserSettings) -> dict[str, Any]:
    """
    Return the user settings the window offers, as it shows them.

    An API key is never sent: the window is told only whether one is set, and
    can replace or clear it.

    Args:
        settings: The user's settings.

    Returns:
        The theme and the themes to choose from, the file order, file and web
        access with their lists, and each AI backend's state.
    """
    manager = AIManager()
    return {
        "theme": settings.theme.name,
        "themes": [theme.name for theme in ColorTheme],
        "file_sort_order": settings.file_sort_order.value,
        **{name: getattr(settings, name) for name in SWITCHES},
        **{name: list(getattr(settings, name)) for name in LISTS},
        "backends": [
            {
                "id": backend_id,
                "enabled": backend.enabled,
                "has_key": backend.api_key != "",
                "url": backend.url,
                "default_url": manager.get_default_url(backend_id),
            }
            for backend_id, backend in sorted(settings.ai_backends.items())
        ],
    }


def _is_text(value: Any) -> TypeGuard[str]:
    """Return True if a value is text no longer than the window can send."""
    return isinstance(value, str) and len(value) <= MAX_TEXT


def _is_list(value: Any) -> TypeGuard[list[str]]:
    """Return True if a value is a list of patterns."""
    return isinstance(value, list) and len(value) <= MAX_LIST_ENTRIES and all(_is_text(entry) for entry in value)


def changes_from_window(settings: UserSettings, value: Any) -> dict[str, Any]:
    """
    Check the settings the window sends back, and return them as fields to change.

    Only the settings the window offers can be changed, and only to values
    that could have been chosen there.  A backend the user did not give a new
    key keeps the one it has; an empty key clears it.

    Args:
        settings: The user's settings now.
        value: What the window sent.

    Returns:
        The fields to change, by name.

    Raises:
        ValueError: If anything sent is not a value the window could offer.
    """
    if not isinstance(value, dict):
        raise ValueError("Settings must be sent as an object")

    changes: dict[str, Any] = {}
    theme = value.get("theme")
    if not isinstance(theme, str) or theme not in ColorTheme.__members__:
        raise ValueError(f"Unknown theme: {theme!r}")

    changes["theme"] = ColorTheme[theme]
    try:
        changes["file_sort_order"] = UserFileSortOrder(value.get("file_sort_order"))

    except ValueError as e:
        raise ValueError(f"Unknown file order: {value.get('file_sort_order')!r}") from e

    for name in SWITCHES:
        if not isinstance(value.get(name), bool):
            raise ValueError(f"{name} must be true or false")

        changes[name] = value[name]

    for name in LISTS:
        entries = value.get(name)
        if not _is_list(entries):
            raise ValueError(f"{name} must be a list of patterns")

        changes[name] = [entry.strip() for entry in entries if entry.strip()]

    backends = value.get("backends")
    if not isinstance(backends, list):
        raise ValueError("backends must be a list")

    updated = dict(settings.ai_backends)
    for backend in backends:
        if not isinstance(backend, dict) or backend.get("id") not in settings.ai_backends:
            raise ValueError(f"Unknown AI backend: {backend.get('id') if isinstance(backend, dict) else backend!r}")

        enabled, url, key = backend.get("enabled"), backend.get("url"), backend.get("api_key")
        if not isinstance(enabled, bool) or not _is_text(url):
            raise ValueError(f"The settings for {backend['id']} are not ones the window offers")

        current: AIBackendSettings = updated[backend["id"]]
        if key is None:
            api_key = current.api_key

        elif _is_text(key):
            api_key = key.strip()

        else:
            raise ValueError(f"The key for {backend['id']} is not one the window could send")

        updated[backend["id"]] = replace(current, enabled=enabled, url=url.strip(), api_key=api_key)

    changes["ai_backends"] = updated
    return changes
