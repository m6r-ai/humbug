import re
from dataclasses import replace
from typing import Any, TypeGuard

from ai import AIBackendSettings, AIManager
from user.color_theme import ColorTheme
from user.language_code import LanguageCode
from user.user_file_sort_order import UserFileSortOrder
from user.user_settings import UserSettings


SWITCHES = ("allow_external_file_access", "allow_external_http_access", "font_ligatures", "check_for_updates")
LISTS = ("external_file_allowlist", "external_file_denylist", "external_http_allowlist", "external_http_denylist")
MAX_LIST_ENTRIES = 1000
MAX_TEXT = 4096
FONT_SIZES = (8.0, 24.0)
MAX_ROLES = 500
MAX_SAVED_THEMES = 100
MAX_THEME_NAME = 100
_ROLE = re.compile(r"[A-Z][A-Z0-9_]{0,63}")
_COLOUR = re.compile(r"#[0-9a-fA-F]{6}")


def settings_for_window(settings: UserSettings) -> dict[str, Any]:
    """
    Return the user settings the window offers, as it shows them.

    An API key is never sent: the window is told only whether one is set, and
    can replace or clear it.

    Args:
        settings: The user's settings.

    Returns:
        The theme and the themes to choose from, with the custom theme's
        colours and the colour themes saved, the language and the languages,
        the font size (None for the system's) and its limits, ligatures,
        whether to check for updates, the file order, file and web access with
        their lists, and each AI backend's state.
    """
    manager = AIManager()
    return {
        "theme": settings.theme.name,
        "themes": [theme.name for theme in ColorTheme],
        "custom_colors": settings.custom_colors,
        "saved_color_themes": settings.saved_color_themes,
        "active_custom_theme_name": settings.active_custom_theme_name,
        "language": settings.language.name,
        "languages": [language.name for language in LanguageCode],
        "font_size": settings.font_size,
        "font_sizes": list(FONT_SIZES),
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


def _colours(value: Any) -> dict[str, dict[str, str]]:
    """
    Check colours chosen for the custom theme: by colour role, then by mode, a `#rrggbb` colour.

    Raises:
        ValueError: If they are not colours the colour picker could choose.
    """
    if not isinstance(value, dict) or len(value) > MAX_ROLES:
        raise ValueError("Colours must be sent as an object of roles")

    colours: dict[str, dict[str, str]] = {}
    for role, by_mode in value.items():
        if not isinstance(role, str) or not _ROLE.fullmatch(role) or not isinstance(by_mode, dict):
            raise ValueError(f"Not a colour role: {role!r}")

        valid = (
            mode in ("LIGHT", "DARK") and isinstance(colour, str) and _COLOUR.fullmatch(colour)
            for mode, colour in by_mode.items()
        )
        if not all(valid):
            raise ValueError(f"The colours for {role} are not #rrggbb colours for LIGHT or DARK")

        if by_mode:
            colours[role] = dict(by_mode)

    return colours


def colours_from_window(value: Any) -> dict[str, Any]:
    """
    Check what the colour picker sends, and return it as fields to change.

    Args:
        value: The theme, the custom theme's colours, the saved colour themes,
            and which saved theme is in use, or None for none.

    Returns:
        The fields to change, by name.

    Raises:
        ValueError: If anything sent is not something the colour picker could choose.
    """
    if not isinstance(value, dict):
        raise ValueError("Colours must be sent as an object")

    theme = value.get("theme")
    if not isinstance(theme, str) or theme not in ColorTheme.__members__:
        raise ValueError(f"Unknown theme: {theme!r}")

    saved = value.get("saved_color_themes")
    if not isinstance(saved, dict) or len(saved) > MAX_SAVED_THEMES:
        raise ValueError("Saved colour themes must be sent as an object")

    saved_themes: dict[str, dict[str, dict[str, str]]] = {}
    for name, colours in saved.items():
        if not isinstance(name, str) or not name.strip() or len(name) > MAX_THEME_NAME:
            raise ValueError(f"Not a colour theme's name: {name!r}")

        saved_themes[name] = _colours(colours)

    active = value.get("active_custom_theme_name")
    if active is not None and active not in saved_themes:
        raise ValueError(f"No colour theme is saved as {active!r}")

    return {
        "theme": ColorTheme[theme],
        "custom_colors": _colours(value.get("custom_colors")),
        "saved_color_themes": saved_themes,
        "active_custom_theme_name": active,
    }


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
    language = value.get("language")
    if not isinstance(language, str) or language not in LanguageCode.__members__:
        raise ValueError(f"Unknown language: {language!r}")

    changes["language"] = LanguageCode[language]
    font_size = value.get("font_size")
    if font_size is not None and (
        isinstance(font_size, bool)
        or not isinstance(font_size, (int, float))
        or not FONT_SIZES[0] <= font_size <= FONT_SIZES[1]
    ):
        raise ValueError(f"The font size must be between {FONT_SIZES[0]:g} and {FONT_SIZES[1]:g}, or none")

    changes["font_size"] = None if font_size is None else float(font_size)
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
