"""Tests for the bytes the keys a user presses send to a terminal."""

import pytest

from ui.terminal_keys import key_input


def _key(key: str, ctrl: bool = False, alt: bool = False, shift: bool = False, application: bool = False):
    return key_input(key, ctrl, alt, shift, application)


@pytest.mark.parametrize("key, expected", [
    ("a", b"a"), ("A", b"A"), ("é", "é".encode()), ("😀", "😀".encode()),
    ("Enter", b"\r"), ("Backspace", b"\x7f"), ("Tab", b"\t"), ("Escape", b"\x1b"),
    ("Delete", b"\x1b[3~"), ("PageUp", b"\x1b[5~"), ("F1", b"\x1bOP"), ("F12", b"\x1b[24~"),
])
def test_keys_send_their_characters_and_sequences(key, expected):
    """Typed characters are sent as UTF-8, and named keys as their terminal sequences."""
    assert _key(key) == expected


def test_cursor_keys_follow_the_programs_mode():
    """Cursor keys send normal or application sequences, as the program asked."""
    assert _key("ArrowUp") == b"\x1b[A"
    assert _key("ArrowUp", application=True) == b"\x1bOA"
    assert _key("End", application=True) == b"\x1bOF"


def test_modified_cursor_and_function_keys_carry_the_modifier():
    """Control and Shift are encoded into cursor and function key sequences."""
    assert _key("ArrowLeft", ctrl=True) == b"\x1b[1;5D"
    assert _key("ArrowRight", shift=True, application=True) == b"\x1b[1;2C"
    assert _key("F5", shift=True) == b"\x1b[15;2~"
    assert _key("F1", ctrl=True) == b"\x1b[1;5P"


@pytest.mark.parametrize("key, expected", [
    ("c", b"\x03"), ("C", b"\x03"), ("z", b"\x1a"), ("[", b"\x1b"), ("\\", b"\x1c"), (" ", b"\x00"), ("8", b"\x7f"),
])
def test_control_keys_send_control_characters(key, expected):
    """Control with a letter or symbol sends its control character."""
    assert _key(key, ctrl=True) == expected


def test_alt_with_a_letter_or_digit_sends_escape_first():
    """Alt with a letter or digit is sent as Escape and the key; a character Alt composed is sent as itself."""
    assert _key("x", alt=True) == b"\x1bx"
    assert _key("#", alt=True) == b"#"


def test_shift_tab_and_control_backspace():
    """Shift+Tab goes backwards, and Control+Backspace sends a backspace character."""
    assert _key("Tab", shift=True) == b"\x1b[Z"
    assert _key("Backspace", ctrl=True) == b"\b"


@pytest.mark.parametrize("key, ctrl", [("Shift", False), ("Meta", False), ("CapsLock", False), ("é", True)])
def test_keys_that_type_nothing_send_nothing(key, ctrl):
    """Modifier keys alone, and control combinations with no meaning, send nothing."""
    assert _key(key, ctrl=ctrl) is None
