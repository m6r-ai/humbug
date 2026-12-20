import asyncio
import logging
import os
from typing import Any

from context.context_info import ContextInfo
from context.context_registry import ContextEvent, ContextRegistry
from conversation_context.conversation_context import ConversationContext
from editor_context.editor_context import EditorContext
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel
from preview_context.preview_content import IMAGE_EXTENSIONS
from preview_context.preview_context import PreviewContext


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
        context_id = self._open_or_focus(context_type, absolute, os.path.basename(os.path.normpath(absolute)), ephemeral)
        if context_type == "preview" and existing is None:
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO, f"User opened preview: '{absolute}'\ntab ID: {context_id}"
            )

        return context_id

    def open_conversation(self, path: str, ephemeral: bool) -> str:
        """
        Open a conversation from the Conversations panel, or bring forward the tab that already shows it.

        Args:
            path: The conversation file, relative to the conversations folder, with "/" between names.
            ephemeral: Whether the tab closes when another opens in its column.

        Returns:
            The context showing the conversation.

        Raises:
            ValueError: If the path is not a conversation in the conversations folder.
        """
        root = os.path.realpath(self._mindspace.conversations_dir())
        absolute = os.path.realpath(os.path.join(root, *path.split("/")))
        if (
            os.path.commonpath([absolute, root]) != root
            or not absolute.endswith(".conv")
            or not os.path.isfile(absolute)
        ):
            raise ValueError(f"There is no conversation at {path}")

        return self._open_or_focus("conversation", absolute, os.path.basename(absolute), ephemeral)

    def open_trashed_conversation(self, path: str, title: str, ephemeral: bool) -> str:
        """
        Open a conversation from the Trash panel, or bring forward the tab that already shows it.

        Args:
            path: The conversation's absolute path in the trash.
            title: The conversation's name, without the trash's prefix.
            ephemeral: Whether the tab closes when another opens in its column.

        Returns:
            The context showing the conversation.
        """
        return self._open_or_focus("conversation", path, title, ephemeral)

    def open_diff(self, path: str, ephemeral: bool, journal_sequence: int | None = None) -> str:
        """
        Open a diff of a file, or bring forward the tab that already shows it.

        Without a journal sequence the diff is of the file's uncommitted changes,
        and the file need not exist, since a deleted file has a diff too.  With
        one, it is of the file now against what that journal entry recorded.

        Args:
            path: The file, relative to the mindspace or absolute.
            ephemeral: Whether the tab closes when another opens in its column.
            journal_sequence: The journal entry to compare against, or None.

        Returns:
            The context showing the diff.

        Raises:
            MindspaceError: If the path is outside the mindspace or inside .humbug.
        """
        absolute, _relative = self._mindspace.resolve_tool_path(os.path.join(self._mindspace.mindspace_path(), path))
        title = os.path.basename(absolute)
        if journal_sequence is not None:
            context_id = self._open(
                "diff", path=absolute, title=title, is_ephemeral=ephemeral,
                parameters={"journal_sequence": journal_sequence},
            )

        else:
            context_id = self._open_or_focus("diff", absolute, title, ephemeral)

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User opened diff: '{absolute}'\ntab ID: {context_id}")
        return context_id

    def open_text_version(self, path: str, text: str, ephemeral: bool) -> str:
        """
        Open text a file once held, such as a version the change journal recorded, in a read-only editor.

        A read-only editor already showing the same text of the same file is brought forward instead.

        Args:
            path: The file, relative to the mindspace.
            text: The text to show.
            ephemeral: Whether the tab closes when another opens in its column.

        Returns:
            The context showing the text.

        Raises:
            MindspaceError: If the path is outside the mindspace or inside .humbug.
        """
        absolute, _relative = self._mindspace.resolve_tool_path(os.path.join(self._mindspace.mindspace_path(), path))
        for info in self._registry.list_all():
            editor = self._registry.get_model(info.context_id, EditorContext)
            if (
                info.read_only and info.path == absolute and editor is not None
                and editor.document().to_plain_text() == text
            ):
                self._registry.focus(info.context_id)
                return info.context_id

        return self._open(
            "editor", path=absolute, title=os.path.basename(absolute), is_ephemeral=ephemeral,
            read_only=True, parameters={"content": text},
        )

    def new_conversation(self, folder: str | None = None) -> str:
        """
        Start a conversation with the mindspace's default settings, in a new tab.

        Args:
            folder: The absolute folder, within the conversations folder, to start it
                in, or None for the conversations folder itself.

        Returns:
            The new conversation's context.

        Raises:
            MindspaceError: If the conversations folder cannot be created.
        """
        self._mindspace.ensure_mindspace_dir(self._mindspace.conversations_rel_path())
        relative_folder = None if folder is None else os.path.relpath(folder, self._mindspace.mindspace_path())
        title, path = self._mindspace.new_conversation_path(relative_folder)
        context_id = self._open("conversation", path=path, title=title)
        where = "" if folder is None else f" in folder '{folder}'"
        self._mindspace.add_interaction(
            MindspaceLogLevel.INFO, f"User created new conversation{where}\ntab ID: {context_id}"
        )
        return context_id

    def new_editor(self) -> str:
        """
        Open an empty editor with no file yet, named as the Qt desktop names one.

        Returns:
            The new editor's context.
        """
        taken = {
            info.title for info in self._registry.list_all() if info.context_type == "editor" and not info.path
        }
        number = 1
        while f"Untitled-{number}" in taken:
            number += 1

        return self._open("editor", path="", title=f"Untitled-{number}")

    def new_terminal(self) -> str:
        """
        Start a terminal in a new tab.

        Returns:
            The new terminal's context.
        """
        return self._open("terminal", title="Terminal")

    def blocking_titles(self) -> list[str]:
        """
        Return the titles of the tabs that closing every tab would lose work in.

        These are editors with unsaved changes and conversations that are responding.
        """
        titles = []
        for info in self._registry.list_all():
            editor = self._registry.get_model(info.context_id, EditorContext)
            conversation = self._registry.get_model(info.context_id, ConversationContext)
            if (editor is not None and info.is_modified) or (conversation is not None and conversation.is_busy()):
                titles.append(info.title)

        return titles

    def follow_rename(self, old_path: str, new_path: str) -> None:
        """
        Give the tabs showing a renamed file, or anything in a renamed folder, its new path and title.

        Each tab's model is given the new path too, so an editor saves, and a
        conversation writes its transcript, where the file is now.
        """
        prefix = old_path + os.sep
        for info in self._registry.list_all():
            if info.path == old_path:
                moved = new_path
                self._registry.update(info.context_id, path=moved, title=os.path.basename(moved))

            elif info.path.startswith(prefix):
                moved = os.path.join(new_path, info.path[len(prefix):])
                self._registry.update(info.context_id, path=moved)

            else:
                continue

            editor = self._registry.get_model(info.context_id, EditorContext)
            conversation = self._registry.get_model(info.context_id, ConversationContext)
            preview = self._registry.get_model(info.context_id, PreviewContext)
            if editor is not None:
                editor.document().set_path(moved)

            elif conversation is not None:
                conversation.ai_transcript_conversation().set_path(moved)

            elif preview is not None:
                preview.set_path(moved)

    def close_for_path(self, path: str) -> None:
        """Close the tabs showing a file that is being deleted, stopping a conversation that is responding."""
        for info in self._registry.list_all():
            if info.path != path:
                continue

            conversation = self._registry.get_model(info.context_id, ConversationContext)
            if conversation is not None and conversation.is_busy():
                conversation.cancel()

            self._registry.close(info.context_id)
            self._mindspace.add_interaction(
                MindspaceLogLevel.INFO, f"Deleted '{path}' - closed {info.context_type} tab\ntab ID: {info.context_id}"
            )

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

    def _open_or_focus(self, context_type: str, path: str, title: str, ephemeral: bool) -> str:
        """Bring forward the tab of a type showing a path, kept if asked to be, or open one."""
        existing = self._registry.get_by_path_and_type(path, context_type)
        if existing is None:
            return self._open(context_type, path=path, title=title, is_ephemeral=ephemeral)

        if not ephemeral:
            self._registry.make_permanent(existing.context_id)

        self._registry.focus(existing.context_id)
        return existing.context_id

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
