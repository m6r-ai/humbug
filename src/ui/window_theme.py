from user.color_theme import ColorTheme


def window_theme(theme: ColorTheme) -> str:
    """
    Return the colours the window draws in for the user's theme: "light", "dark" or "system".

    The window has the default light and dark palettes only, so a fixed palette
    is drawn in the default palette of its own lightness, and a custom one
    follows the system.
    """
    if theme in (ColorTheme.LIGHT, ColorTheme.OCEAN_LIGHT):
        return "light"

    if theme in (ColorTheme.DARK, ColorTheme.COLOR_BLIND):
        return "dark"

    return "system"
