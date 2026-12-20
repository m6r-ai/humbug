"""Tests for the colours the window draws in."""

import pytest

from ui.window_theme import window_theme
from user.color_theme import ColorTheme


@pytest.mark.parametrize("theme, expected", [
    (ColorTheme.LIGHT, "light"),
    (ColorTheme.OCEAN_LIGHT, "light"),
    (ColorTheme.DARK, "dark"),
    (ColorTheme.COLOR_BLIND, "dark"),
    (ColorTheme.SYSTEM, "system"),
])
def test_each_theme_is_drawn_light_dark_or_as_the_system_is(theme, expected):
    """Each fixed theme is drawn over the window's palette of its lightness, and the system's theme follows the system."""
    assert window_theme(theme, {}) == expected


@pytest.mark.parametrize("custom, expected", [
    ({"TEXT_PRIMARY": {"LIGHT": "#000000"}}, "light"),
    ({"TEXT_PRIMARY": {"DARK": "#ffffff"}}, "dark"),
    ({"TEXT_PRIMARY": {"LIGHT": "#000000"}, "BRAND_PRIMARY": {"DARK": "#ffffff"}}, "system"),
    ({}, "system"),
])
def test_the_custom_theme_is_drawn_in_the_mode_its_colours_are_for(custom, expected):
    """Custom colours for one mode only are drawn in that mode; colours for both, or none, follow the system."""
    assert window_theme(ColorTheme.CUSTOM, custom) == expected
