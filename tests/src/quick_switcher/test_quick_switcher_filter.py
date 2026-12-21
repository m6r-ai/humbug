"""Tests for ranking the Quick Switcher's entries against what the user has typed."""

from quick_switcher.quick_switcher_entry import QuickSwitcherEntry
from quick_switcher.quick_switcher_filter import filter_quick_switcher_entries


def _entry(entry_id: str, kind: str, title: str, subtitle: str = ".", file_path: str = "") -> QuickSwitcherEntry:
    return QuickSwitcherEntry(
        entry_id=entry_id, kind=kind, title=title, subtitle=subtitle,
        icon_name="conversation" if kind == "conversation" else "files", file_path=file_path,
    )


ENTRIES = [
    _entry("file:/m/src/main.py", "file", "main.py", "src", "/m/src/main.py"),
    _entry("file:/m/notes.md", "file", "notes.md", ".", "/m/notes.md"),
    _entry("conversation:/m/plan.conv", "conversation", "plan"),
]
COMMANDS = [_entry("command:save", "command", "Save", "⌘S")]


def _ids(query: str, template: str | None = "Go to line {0}") -> list[str]:
    return [entry.entry_id for entry in filter_quick_switcher_entries(ENTRIES, COMMANDS, query, template)]


def test_an_empty_query_lists_every_entry_in_order():
    """With nothing typed, every entry is listed as given."""
    assert _ids("") == [entry.entry_id for entry in ENTRIES]


def test_a_title_match_ranks_above_a_directory_match():
    """A query matching a name ranks above one matching only the folder it is in."""
    assert _ids("s")[0] == "file:/m/notes.md"
    assert _ids("src") == ["file:/m/src/main.py"]


def test_prefixes_choose_commands_conversations_or_a_line():
    """'>' matches commands, '@' conversations, and ':<line>' goes to a line where it can."""
    assert _ids(">sa") == ["command:save"]
    assert _ids("@") == ["conversation:/m/plan.conv"]
    assert [entry.title for entry in filter_quick_switcher_entries(ENTRIES, COMMANDS, ":12", "Line {0}")] == ["Line 12"]
    assert _ids(":12", None) == []


def test_a_file_and_line_offers_only_files():
    """'<file>:<line>' offers files at that line, never a conversation."""
    assert _ids("main:7") == ["file-line:7:/m/src/main.py"]
    assert _ids("plan:7") == []
