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
    (ColorTheme.CUSTOM, "system"),
])
def test_each_theme_is_drawn_light_dark_or_as_the_system_is(theme, expected):
    """Each theme is drawn in the default palette of its lightness, and the others follow the system."""
    assert window_theme(theme) == expected
