import asyncio
import logging
import os
from typing import Any

from context.context_info import ContextInfo
from context.context_registry import ContextEvent, ContextRegistry
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel
from preview_context.preview_content import IMAGE_EXTENSIONS


class UITabs:
    """
    Opens, places, focuses, moves and closes the window's tabs, by the rules the Qt desktop's tab manager follows.

    A tab the user opens goes in the column they are working in, the column of
    the focused tab, and is focused.  A tab another context opens, such as one
    an AI opens from a conversation, goes in the column beside that context's
    and leaves focus where it is.  Opening a tab in a column closes the
    ephemeral tab already there, and an ephemeral tab whose content is changed
    becomes permanent.  A column left empty is removed, and the columns after
    it move up, so there are never gaps between columns.

    The rules are kept by reacting to the registry's events, so they apply to
    a tab however it was opened or moved.
    """

    def __init__(self, mindspace: Mindspace) -> None:
        """
        Prepare the tab rules for a mindspace's contexts.

        Args:
            mindspace: The open mindspace.
        """
        self._mindspace = mindspace
        self._registry = mindspace.contexts()
        self._compact_handle: asyncio.Handle | None = None
        self._logger = logging.getLogger("UITabs")

    def start(self) -> None:
        """Start keeping the rules for tabs as they open, change, move and close."""
        self._registry.register_callback(ContextEvent.OPENED, self._on_opened)
        self._registry.register_callback(ContextEvent.UPDATED, self._on_updated)
        for event in (ContextEvent.CLOSED, ContextEvent.MOVED, ContextEvent.UPDATED):
            self._registry.register_callback(event, self._schedule_compact)

    def stop(self) -> None:
        """Stop keeping the rules."""
        self._registry.unregister_callback(ContextEvent.OPENED, self._on_opened)
        self._registry.unregister_callback(ContextEvent.UPDATED, self._on_updated)
        for event in (ContextEvent.CLOSED, ContextEvent.MOVED, ContextEvent.UPDATED):
            self._registry.unregister_callback(event, self._schedule_compact)

        if self._compact_handle is not None:
            self._compact_handle.cancel()
            self._compact_handle = None

    def open_path(self, path: str, context_type: str | None, ephemeral: bool) -> str:
        """
        Open a file or folder of the mindspace, or bring forward the tab that already shows it.

        Args:
            path: The path, relative to the mindspace or absolute.
            context_type: "editor" or "preview", or None for the tab the Qt
                desktop opens from its Files panel: a preview for a folder or an
                image, otherwise an editor.
            ephemeral: Whether the tab closes when another opens in its column.

        Returns:
            The context showing the path.

        Raises:
            MindspaceError: If the path is outside the mindspace or inside .humbug.
            ValueError: If the path cannot be shown in that kind of tab.
        """
        absolute, _relative = self._mindspace.resolve_tool_path(os.path.join(self._mindspace.mindspace_path(), path))
        if not os.path.exists(absolute):
            raise ValueError(f"{path} does not exist")

        is_folder = os.path.isdir(absolute)
        if context_type is None:
            is_image = os.path.splitext(absolute)[1].lower() in IMAGE_EXTENSIONS
            context_type = "preview" if is_folder or is_image else "editor"

        if context_type not in ("editor", "preview") or (is_folder and context_type == "editor"):
            raise ValueError(f"{path} cannot be opened in an {context_type}")

        existing = self._registry.get_by_path_and_type(absolute, context_type)
        if existing is not None:
            if not ephemeral:
                self._registry.make_permanent(existing.context_id)

            self._registry.focus(existing.context_id)
            return existing.context_id

        context_id = self._open(
            context_type, path=absolute, title=os.path.basename(os.path.normpath(absolute)), is_ephemeral=ephemeral
        )
        if context_type == "preview":
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO, f"User opened preview: '{absolute}'\ntab ID: {context_id}"
            )

        return context_id

    def new_conversation(self) -> str:
        """
        Start a conversation with the mindspace's default settings, in a new tab.

        Returns:
            The new conversation's context.

        Raises:
            MindspaceError: If the conversations folder cannot be created.
        """
        self._mindspace.ensure_mindspace_dir(self._mindspace.conversations_rel_path())
        title, path = self._mindspace.new_conversation_path()
        context_id = self._open("conversation", path=path, title=title)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User created new conversation\ntab ID: {context_id}")
        return context_id

    def new_terminal(self) -> str:
        """
        Start a terminal in a new tab.

        Returns:
            The new terminal's context.
        """
        return self._open("terminal", title="Terminal")

    def focus(self, context_id: str) -> None:
        """Make a tab the one the user is working in."""
        self._registry.focus(context_id)

    def keep(self, context_id: str) -> None:
        """Make an ephemeral tab stay open when another opens in its column."""
        self._registry.make_permanent(context_id)

    def move(self, context_id: str, column: int) -> None:
        """
        Move a tab to another column, or to a new column after the last.

        Moving a tab is a deliberate choice, so it is no longer ephemeral.

        Raises:
            ValueError: If there is no such tab, or no such column can be made.
        """
        if not 0 <= column <= self._registry.num_columns():
            raise ValueError(f"There is no column {column + 1}")

        self._registry.move(context_id, column)
        self._registry.make_permanent(context_id)
        self._registry.focus(context_id)

    def _open(self, context_type: str, **kwargs: Any) -> str:
        """Open a tab the user asked for, in the column of the focused tab, and focus it."""
        focused = self._registry.current_context_id()
        info = self._registry.get(focused) if focused is not None else None
        context_id = self._registry.open(context_type, column=info.column if info is not None else 0, **kwargs)
        self._registry.focus(context_id)
        return context_id

    def _on_opened(self, info: ContextInfo, _is_ephemeral: bool, requester_id: str) -> None:
        """Place a tab another context opened beside it, and close the ephemeral tab it replaces."""
        column = info.column
        requester = self._registry.get(requester_id) if requester_id else None
        if requester is not None:
            column = self._column_beside(requester.column)
            if column != info.column:
                self._registry.move(info.context_id, column)

        for other in self._registry.column_members(column):
            if other.context_id != info.context_id and other.is_ephemeral:
                self._registry.close(other.context_id)
                break

    def _column_beside(self, column: int) -> int:
        """Return the column a tab opened from a column goes in: the next, a new one, or the one before."""
        count = self._registry.num_columns()
        if column < count - 1:
            return column + 1

        if count < ContextRegistry.MAX_COLUMNS:
            return count

        return column - 1

    def _on_updated(self, info: ContextInfo) -> None:
        """Keep an ephemeral tab whose content has changed, so the change is not closed away."""
        if info.is_modified and info.is_ephemeral:
            self._registry.make_permanent(info.context_id)

    def _schedule_compact(self, *_args: Any) -> None:
        """Remove empty columns once the current burst of changes is over."""
        if self._compact_handle is None:
            self._compact_handle = asyncio.get_running_loop().call_soon(self._compact)

    def _compact(self) -> None:
        """Move columns up over any column that has no tabs left."""
        self._compact_handle = None
        used = sorted({info.column for info in self._registry.list_all()})
        for index, column in enumerate(used):
            if index == column:
                continue

            for info in self._registry.column_members(column):
                self._registry.update(info.context_id, column=index)
