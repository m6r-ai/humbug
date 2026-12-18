_FUNCTION_KEYS = {
    "F1": ("\x1bOP", "\x1b[1;{}P"),
    "F2": ("\x1bOQ", "\x1b[1;{}Q"),
    "F3": ("\x1bOR", "\x1b[1;{}R"),
    "F4": ("\x1bOS", "\x1b[1;{}S"),
    "F5": ("\x1b[15~", "\x1b[15;{}~"),
    "F6": ("\x1b[17~", "\x1b[17;{}~"),
    "F7": ("\x1b[18~", "\x1b[18;{}~"),
    "F8": ("\x1b[19~", "\x1b[19;{}~"),
    "F9": ("\x1b[20~", "\x1b[20;{}~"),
    "F10": ("\x1b[21~", "\x1b[21;{}~"),
    "F11": ("\x1b[23~", "\x1b[23;{}~"),
    "F12": ("\x1b[24~", "\x1b[24;{}~"),
}

_CURSOR_KEYS = {"ArrowUp": "A", "ArrowDown": "B", "ArrowRight": "C", "ArrowLeft": "D", "Home": "H", "End": "F"}

_CONTROL_SYMBOLS = {
    "@": "\x00", "2": "\x00", " ": "\x00",
    "[": "\x1b", "3": "\x1b",
    "\\": "\x1c", "4": "\x1c",
    "]": "\x1d", "5": "\x1d",
    "^": "\x1e", "6": "\x1e",
    "_": "\x1f", "7": "\x1f",
    "8": "\x7f",
}

_SPECIAL_KEYS = {
    "Enter": "\r",
    "Delete": "\x1b[3~",
    "Insert": "\x1b[2~",
    "PageUp": "\x1b[5~",
    "PageDown": "\x1b[6~",
    "Escape": "\x1b",
}


def key_input(key: str, ctrl: bool, alt: bool, shift: bool, application_cursor: bool) -> bytes | None:
    """
    Return what a key the user pressed sends to a terminal's process, or None if it sends nothing.

    The keys are named as a browser names them.  The sequences are the ones the
    Qt desktop's terminal sends, so a program sees the same input from either.

    Args:
        key: The key's name, or the character it types.
        ctrl: Whether Control was held.
        alt: Whether Alt (Option) was held.
        shift: Whether Shift was held.
        application_cursor: Whether the program has asked for application cursor keys.

    Returns:
        The bytes the key sends, or None.
    """
    if key in _FUNCTION_KEYS:
        plain, modified = _FUNCTION_KEYS[key]
        if ctrl:
            return modified.format(5).encode()

        if shift:
            return modified.format(2).encode()

        return plain.encode()

    if key in _CURSOR_KEYS:
        final = _CURSOR_KEYS[key]
        if ctrl:
            return f"\x1b[1;5{final}".encode()

        if shift:
            return f"\x1b[1;2{final}".encode()

        return f"\x1bO{final}".encode() if application_cursor else f"\x1b[{final}".encode()

    if key == "Backspace":
        return b"\b" if ctrl else b"\x7f"

    if key == "Tab":
        return b"\x1b[Z" if shift else b"\t"

    if key in _SPECIAL_KEYS:
        return _SPECIAL_KEYS[key].encode()

    if len(key) != 1:
        return None

    if ctrl:
        if key.isascii() and key.isalpha():
            return bytes([ord(key.lower()) - ord("a") + 1])

        symbol = _CONTROL_SYMBOLS.get(key)
        return symbol.encode() if symbol is not None else None

    if alt and key.isascii() and key.isalnum():
        return b"\x1b" + key.encode()

    return key.encode()
