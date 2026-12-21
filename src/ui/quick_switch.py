"""The window's Quick Switcher: what it offers for what the user types, and opening what they pick."""

import os
from collections.abc import Callable
from typing import Any

from editor_context.editor_context import EditorContext
from mindspace.mindspace import Mindspace
from quick_switcher.quick_switcher_entries import build_quick_switcher_entries
from quick_switcher.quick_switcher_entry import QuickSwitcherEntry
from quick_switcher.quick_switcher_filter import filter_quick_switcher_entries

from ui.ui_tabs import UITabs


MAX_FILES = 2000
MAX_RESULTS = 50
PREFIX_HINT = "> commands   @ conversations   :line   file:line"
GOTO_LINE = "Go to line {0}"


class QuickSwitch:
    """
    Offers the Qt desktop's Quick Switcher entries for a query, and opens the one picked.

    The open tabs, conversations and files are gathered when the switcher
    opens (a query sent with `fresh`), and each query after it is ranked
    against them, with the same rule the Qt desktop uses.  The window sends the
    commands it can run now, since only it knows which those are; picking a
    command or a line in the current tab is done by the window.  Anything else
    picked must be among the entries last offered, so the window can open only
    what the switcher offered it.
    """

    def __init__(
        self,
        mindspace: Mindspace,
        tabs: UITabs,
        when_shown: Callable[[str, Callable[[], object]], None],
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        self._mindspace = mindspace
        self._tabs = tabs
        self._when_shown = when_shown
        self._send = send
        self._entries: list[QuickSwitcherEntry] = []
        self._truncated = False
        self._offered: set[str] = set()

    def query(self, query: str, commands: list[dict[str, str]], goto_line: bool, fresh: bool, files_only: bool) -> None:
        """
        Send the entries matching a query, best first.

        Args:
            query: What the user has typed.
            commands: The commands the window can run now, each with an id, a title and its shortcut.
            goto_line: Whether the current tab can go to a line.
            fresh: Whether to gather the tabs, conversations and files again, as when the switcher opens.
            files_only: Whether to offer only files and the tabs showing them, as when choosing a file to open.
        """
        if fresh or not self._entries:
            self._entries, self._truncated = build_quick_switcher_entries(
                self._mindspace.contexts().list_all(),
                self._mindspace.mindspace_path(),
                self._mindspace.conversations_dir(),
                MAX_FILES,
            )

        command_entries = [
            QuickSwitcherEntry(
                entry_id=f"command:{command['id']}", kind="command", title=command["title"],
                subtitle=command["shortcut"], icon_name="command",
            )
            for command in commands
        ]
        if files_only:
            entries = [entry for entry in self._entries if entry.file_path]
            results = filter_quick_switcher_entries(entries, [], query, None)[:MAX_RESULTS]

        else:
            results = filter_quick_switcher_entries(
                self._entries, command_entries, query, GOTO_LINE if goto_line else None
            )[:MAX_RESULTS]

        self._offered = {entry.entry_id for entry in results}
        notice = PREFIX_HINT
        if self._truncated:
            notice = f"Limited to the first {MAX_FILES} files   {notice}"

        self._send({
            "type": "quick_switcher_results",
            "query": query,
            "notice": notice,
            "entries": [
                {"id": entry.entry_id, "kind": entry.kind, "title": entry.title, "subtitle": entry.subtitle}
                for entry in results
            ],
        })

    def pick(self, entry_id: str, as_diff: bool) -> None:
        """
        Open, or bring forward, what an entry the switcher offered refers to.

        As a diff, a file, or the file a tab shows, is opened in a diff of its
        uncommitted changes instead.

        Raises:
            ValueError: If the entry was not offered, or cannot be opened.
            MindspaceError: If its path is outside the mindspace or inside .humbug.
        """
        if entry_id not in self._offered:
            raise ValueError("That is no longer offered")

        kind, _, value = entry_id.partition(":")
        if as_diff:
            path = value if kind == "file" else None
            if kind == "tab":
                info = self._mindspace.contexts().get(value)
                path = info.path if info is not None and info.path else None

            if path is None:
                raise ValueError("Only a file can be opened in a diff")

            self._tabs.open_diff(path, False)
            return

        if kind == "tab":
            self._tabs.focus(value)
            return

        if kind == "conversation":
            relative = os.path.relpath(value, self._mindspace.conversations_dir())
            self._tabs.open_conversation(relative.replace(os.sep, "/"), False)
            return

        if kind == "file":
            self._tabs.open_path(value, None, False)
            return

        if kind == "file-line":
            line_text, _, path = value.partition(":")
            context_id = self._tabs.open_path(path, None, False)
            editor = self._mindspace.contexts().get_model(context_id, EditorContext)
            if editor is not None:
                line = int(line_text)
                self._when_shown(context_id, lambda: self._goto_line(editor, line))

            return

        raise ValueError("The window opens that itself")

    def _goto_line(self, editor: EditorContext, line: int) -> None:
        """Move an editor to a line, or to its last line if it has fewer, as the Qt desktop does."""
        try:
            editor.goto_line(max(1, min(line, editor.document().block_count())))

        except ValueError:
            # The file is empty, so there is no line to go to.
            pass
