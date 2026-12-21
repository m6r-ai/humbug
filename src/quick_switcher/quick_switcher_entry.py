"""One candidate the Quick Switcher offers."""

from dataclasses import dataclass


@dataclass(slots=True)
class QuickSwitcherEntry:
    """One candidate the Quick Switcher can filter to and activate."""

    entry_id: str
    # Used only to group entries for the @ filter; entry_id is what activation
    # dispatches on.  One of "file", "conversation", "tab", "command", "goto", "file-line".
    kind: str
    title: str
    # The mindspace-relative directory the entry lives in, or "." at the root; shown muted beside the title.
    subtitle: str
    icon_name: str
    file_path: str = ""
