from user.color_theme import ColorTheme


def window_theme(theme: ColorTheme, custom_colors: dict[str, dict[str, str]]) -> str:
    """
    Return whether the window draws light, dark, or as the system does, for the user's theme.

    The fixed palettes are drawn over the window's own of their lightness.  The
    custom theme is drawn as the Qt desktop draws it: light or dark when its
    colours are for that mode only, and as the system does when they are for
    both, or there are none.

    Args:
        theme: The user's theme.
        custom_colors: The custom theme's colours, by role and then by mode.
    """
    if theme in (ColorTheme.LIGHT, ColorTheme.OCEAN_LIGHT):
        return "light"

    if theme in (ColorTheme.DARK, ColorTheme.COLOR_BLIND):
        return "dark"

    if theme == ColorTheme.CUSTOM:
        modes = {mode for by_mode in custom_colors.values() for mode in by_mode}
        if modes == {"LIGHT"}:
            return "light"

        if modes == {"DARK"}:
            return "dark"

    return "system"
