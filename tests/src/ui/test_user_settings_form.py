"""Tests for the user settings the window offers and changes."""

import pytest

from ai import AIBackendSettings
from ui.user_settings_form import changes_from_window, colours_from_window, settings_for_window
from user.color_theme import ColorTheme
from user.language_code import LanguageCode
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


def test_the_display_settings_are_offered_and_taken():
    """The language, the font size and its limits, ligatures and checking for updates are offered, and changes taken."""
    offered = settings_for_window(_settings())

    assert (offered["language"], offered["font_size"], offered["font_sizes"]) == ("EN", None, [8.0, 24.0])
    assert "AR" in offered["languages"]
    assert (offered["font_ligatures"], offered["check_for_updates"]) == (True, True)
    changes = changes_from_window(_settings(), _sent(language="FR", font_size=14.5, font_ligatures=False, check_for_updates=False))
    assert (changes["language"], changes["font_size"]) == (LanguageCode.FR, 14.5)
    assert (changes["font_ligatures"], changes["check_for_updates"]) == (False, False)


def test_no_font_size_means_the_system_s():
    """A font size of none leaves the size to the system."""
    assert changes_from_window(_settings(), _sent(font_size=None))["font_size"] is None


@pytest.mark.parametrize("overrides", [
    {"language": "KLINGON"},
    {"font_size": 7.5},
    {"font_size": 30},
    {"font_size": True},
    {"font_ligatures": "on"},
])
def test_display_settings_the_window_could_not_offer_are_refused(overrides):
    """A language Humbug lacks, a font size outside its limits, or a switch that is not on or off is refused."""
    with pytest.raises(ValueError):
        changes_from_window(_settings(), _sent(**overrides))


def test_the_settings_dialog_leaves_the_colours_to_the_colour_picker():
    """Saving the settings changes neither the custom colours nor the saved colour themes."""
    changes = changes_from_window(_settings(), _sent(custom_colors={"TEXT_PRIMARY": {"DARK": "#ffffff"}}))

    assert "custom_colors" not in changes
    assert "saved_color_themes" not in changes


def _colours(**overrides) -> dict:
    """What the colour picker sends, as given."""
    value = {
        "theme": "CUSTOM",
        "custom_colors": {"TEXT_PRIMARY": {"DARK": "#ffffff", "LIGHT": "#000000"}},
        "saved_color_themes": {"Mine": {"BRAND_PRIMARY": {"DARK": "#123abc"}}},
        "active_custom_theme_name": "Mine",
    }
    value.update(overrides)
    return value


def test_the_colour_picker_s_choice_is_taken():
    """The theme, the custom colours, the saved colour themes and the one in use are taken as sent."""
    changes = colours_from_window(_colours())

    assert changes == {
        "theme": ColorTheme.CUSTOM,
        "custom_colors": {"TEXT_PRIMARY": {"DARK": "#ffffff", "LIGHT": "#000000"}},
        "saved_color_themes": {"Mine": {"BRAND_PRIMARY": {"DARK": "#123abc"}}},
        "active_custom_theme_name": "Mine",
    }


def test_no_saved_colour_theme_need_be_in_use():
    """With no saved colour theme in use, the custom colours are the user's own."""
    assert colours_from_window(_colours(active_custom_theme_name=None))["active_custom_theme_name"] is None


def test_a_role_with_no_colours_is_dropped():
    """A role sent with no colours is not kept."""
    assert colours_from_window(_colours(custom_colors={"TEXT_PRIMARY": {}}))["custom_colors"] == {}


@pytest.mark.parametrize("overrides", [
    {"theme": "NEON"},
    {"custom_colors": {"TEXT_PRIMARY": {"DARK": "red"}}},
    {"custom_colors": {"TEXT_PRIMARY": {"DIM": "#ffffff"}}},
    {"custom_colors": {"text primary": {"DARK": "#ffffff"}}},
    {"custom_colors": []},
    {"saved_color_themes": {"": {}}},
    {"saved_color_themes": {"Mine": {"BRAND_PRIMARY": {"DARK": "#12"}}}},
    {"active_custom_theme_name": "Theirs"},
])
def test_colours_the_picker_could_not_choose_are_refused(overrides):
    """An unknown theme, a colour that is not #rrggbb, an unknown mode or role, or a saved theme in use that is not saved, is refused."""
    with pytest.raises(ValueError):
        colours_from_window(_colours(**overrides))
