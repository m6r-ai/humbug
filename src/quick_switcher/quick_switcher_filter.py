"""Ranking of the Quick Switcher's entries against what the user has typed."""

from quick_switcher.quick_switcher_entry import QuickSwitcherEntry
from quick_switcher.quick_switcher_match import fuzzy_match_score

_TITLE_MATCH_BONUS = 1000


def filter_quick_switcher_entries(
    entries: list[QuickSwitcherEntry],
    command_entries: list[QuickSwitcherEntry],
    query: str,
    goto_line_template: str | None,
) -> list[QuickSwitcherEntry]:
    """
    Rank the Quick Switcher's entries against what the user has typed, best first.

    A query starting with ``>`` matches the commands, ``@`` the conversations,
    ``:<line>`` offers to go to a line in the current tab, and ``<file>:<line>``
    offers to open a file at a line.  Anything else matches every entry.

    Args:
        entries: The open tabs, conversations and files.
        command_entries: The commands that can be run now.
        query: What the user has typed.
        goto_line_template: Label for the ``:<line>`` result, with a ``{0}`` placeholder
            for the line, or None when the current tab cannot go to a line, in which
            case no result is offered, rather than one that does nothing.

    Returns:
        The matching entries, best first.
    """
    if query.startswith(">"):
        return _rank(command_entries, query[1:].lstrip())

    if query.startswith("@"):
        # A conversation that is already open is listed as its tab, so matching
        # on kind alone would hide the conversation the user is working in.
        conversations = [
            entry for entry in entries
            if entry.kind == "conversation"
            or (entry.kind == "tab" and entry.icon_name == "conversation")
        ]
        return _rank(conversations, query[1:].lstrip())

    if query.startswith(":") and query[1:].isdigit():
        if goto_line_template is None:
            return []

        line = int(query[1:])
        return [QuickSwitcherEntry(
            entry_id=f"goto:{line}", kind="goto",
            title=goto_line_template.format(line),
            subtitle="", icon_name="editor",
        )]

    path_query, separator, line_text = query.rpartition(":")
    if separator and path_query and line_text.isdigit():
        # Only entries backed by a file can take a line number.  A conversation,
        # terminal or log tab has no path, and offering to jump to a line in one
        # would produce a result that does nothing.
        matches = [entry for entry in entries if entry.file_path]
        scored: list[tuple[QuickSwitcherEntry, int]] = []
        for entry in matches:
            score = fuzzy_match_score(path_query, f"{entry.subtitle}/{entry.title}")
            if score is not None:
                scored.append((QuickSwitcherEntry(
                    entry_id=f"file-line:{line_text}:{entry.file_path}", kind="file-line",
                    title=entry.title, subtitle=f"{entry.subtitle}:{line_text}", icon_name=entry.icon_name,
                    file_path=entry.file_path,
                ), score))

        scored.sort(key=lambda pair: pair[1], reverse=True)
        return [entry for entry, _score in scored]

    return _rank(entries, query)


def _rank(entries: list[QuickSwitcherEntry], query: str) -> list[QuickSwitcherEntry]:
    """Rank a supplied entry collection by a plain fuzzy query."""
    if not query:
        return list(entries)

    scored: list[tuple[QuickSwitcherEntry, int]] = []
    for entry in entries:
        title_score = fuzzy_match_score(query, entry.title)
        if title_score is not None:
            scored.append((entry, title_score + _TITLE_MATCH_BONUS))
            continue

        subtitle_score = fuzzy_match_score(query, entry.subtitle)
        if subtitle_score is not None:
            scored.append((entry, subtitle_score))

    scored.sort(key=lambda pair: pair[1], reverse=True)
    return [entry for entry, _score in scored]
