"""Tests for the user settings the window offers and changes."""

import pytest

from ai import AIBackendSettings
from ui.user_settings_form import changes_from_window, settings_for_window
from user.color_theme import ColorTheme
from user.user_file_sort_order import UserFileSortOrder
from user.user_settings import UserSettings


def _settings() -> UserSettings:
    return UserSettings(
        ai_backends={
            "anthropic": AIBackendSettings(enabled=True, api_key="secret"),
            "ollama": AIBackendSettings(),
        },
        external_file_denylist=["~/.ssh/**"],
    )


def _sent(**overrides) -> dict:
    """What the window sends back for the settings, unchanged except as given."""
    value = settings_for_window(_settings())
    value["backends"] = [
        {"id": backend["id"], "enabled": backend["enabled"], "url": backend["url"], "api_key": None}
        for backend in value["backends"]
    ]
    value.update(overrides)
    return value


def test_keys_are_never_sent_only_whether_one_is_set():
    """The window learns whether a backend has a key, never the key."""
    offered = settings_for_window(_settings())

    assert "secret" not in str(offered)
    assert [(backend["id"], backend["has_key"]) for backend in offered["backends"]] == [
        ("anthropic", True), ("ollama", False),
    ]
    assert offered["theme"] == "SYSTEM"
    assert "OCEAN_LIGHT" in offered["themes"]


def test_unchanged_settings_keep_the_key():
    """Sending the settings back without a new key keeps the key that was set."""
    changes = changes_from_window(_settings(), _sent())

    assert changes["ai_backends"]["anthropic"].api_key == "secret"
    assert changes["external_file_denylist"] == ["~/.ssh/**"]


def test_changes_are_applied_and_blank_list_entries_dropped():
    """A new theme, order, key, address and list are taken, and blank entries in a list are left out."""
    sent = _sent(theme="DARK", file_sort_order="alphabetical", external_http_allowlist=["https://x.org/**", "  "])
    sent["backends"][1] = {"id": "ollama", "enabled": True, "url": " http://box:11434 ", "api_key": "k"}
    changes = changes_from_window(_settings(), sent)

    assert (changes["theme"], changes["file_sort_order"]) == (ColorTheme.DARK, UserFileSortOrder.ALPHABETICAL)
    assert changes["external_http_allowlist"] == ["https://x.org/**"]
    assert changes["ai_backends"]["ollama"] == AIBackendSettings(enabled=True, api_key="k", url="http://box:11434")


def test_an_empty_key_clears_it():
    """A key sent as empty removes the key."""
    sent = _sent()
    sent["backends"][0]["api_key"] = ""

    assert changes_from_window(_settings(), sent)["ai_backends"]["anthropic"].api_key == ""


@pytest.mark.parametrize("overrides", [
    {"theme": "NEON"},
    {"file_sort_order": "random"},
    {"allow_external_file_access": "yes"},
    {"external_file_allowlist": "~/**"},
    {"backends": [{"id": "skynet", "enabled": True, "url": "", "api_key": None}]},
    {"backends": [{"id": "ollama", "enabled": 1, "url": "", "api_key": None}]},
])
def test_values_the_window_could_not_offer_are_refused(overrides):
    """An unknown theme, order, backend, or a value of the wrong kind is refused."""
    with pytest.raises(ValueError):
        changes_from_window(_settings(), _sent(**overrides))
