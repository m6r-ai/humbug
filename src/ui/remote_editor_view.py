from collections.abc import Callable
import os
from typing import Any

from context.context_registry import ContextRegistry
from editor_context.editor_context import EditorContext, apply_diff_to_document
from mindspace.journal_entry import JournalActor
from syntax.programming_language_utils import ProgrammingLanguageUtils

from ui.code_highlighter import CodeHighlighter
from ui.ui_file_watcher import UIFileWatcher


class RemoteEditorView:
    """
    Show an editor in the window, and keep the window and the model's document in step.

    The model's document holds the text.  The window sends each edit the user
    makes, and the view applies it to the document.  A change that starts on
    the server, such as an AI's diff or the file changing on disk, is sent to
    the window as the whole text with a new version number.  An edit the window
    made before it received that text names the older version, and is dropped:
    the window's text has been replaced, so the edit no longer applies to it.

    The window also reports where its cursor and selection are, so the AI can
    ask the view what the user is looking at.

    The text is coloured here, with Humbug's own parsers, and after every change
    the window is sent the colours of the lines that changed (`editor_highlight`),
    as a run of lines to replace in the colours it holds.
    """

    def __init__(
        self,
        context_id: str,
        model: EditorContext,
        registry: ContextRegistry,
        file_watcher: UIFileWatcher,
        indent: str,
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        """
        Initialise the view.

        Args:
            context_id: The context the view shows.
            model: The editor's model.
            registry: The registry the context is in, told whether the editor has unsaved changes.
            file_watcher: Watches the file for changes made outside the editor.
            indent: What the Tab key inserts.
            send: Sends a message to the window.
        """
        self._context_id = context_id
        self._model = model
        self._document = model.document()
        self._registry = registry
        self._file_watcher = file_watcher
        self._indent = indent
        self._send = send
        self._version = 0
        self._watched = ""
        self._cursor: dict[str, Any] = {"line": 1, "column": 1, "has_selection": False}
        self._highlighter = CodeHighlighter(ProgrammingLanguageUtils.from_file_extension(self._document.path()))

    def show(self) -> None:
        """Attach to the model and send the window the editor's text."""
        self._model.attach_view(self)
        self._watch()
        position = self._model.initial_position()
        info = self.get_editor_info()
        self._send({
            "type": "editor",
            "context_id": self._context_id,
            "text": self._document.to_plain_text(),
            "version": self._version,
            "read_only": self._document.read_only(),
            # Plain text, whose display name is "None", is shown with no language named.
            "language": "" if info["language_id"] == "TEXT" else info["language"],
            "indent": self._indent,
            "line": position[0] if position is not None else None,
            "column": position[1] if position is not None else None,
        })
        self._send_highlight(reset=True)

    def hide(self) -> None:
        """Detach from the model and stop watching the file."""
        self._unwatch()
        self._model.detach_view(self)

    def edit(self, version: int, start: int, end: int, text: str) -> None:
        """
        Apply an edit the user made in the window.

        Args:
            version: The version of the text the edit was made to.
            start: Where the replaced text starts, counted in characters.
            end: Where the replaced text ends, counted in characters.
            text: The text that replaces it.
        """
        if version != self._version or self._document.read_only():
            return

        current = self._document.to_plain_text()
        if not 0 <= start <= end <= len(current):
            # The window's text and the document disagree, so the window is sent the document's.
            self._send_text()
            return

        self._document.set_text(current[:start] + text + current[end:])
        self._update_modified()
        self._send_highlight()

    def report_cursor(self, cursor: dict[str, Any]) -> None:
        """
        Remember where the window's cursor and selection are.

        Args:
            cursor: The cursor information, as get_cursor_info returns it.
        """
        self._cursor = cursor

    def save(self) -> str | None:
        """
        Save the editor as the user.

        Returns:
            Why the editor could not be saved, or None if it was.
        """
        if self._document.read_only():
            return "This is a read-only view and cannot be saved"

        if not self._document.path():
            return "This window cannot save a file that has no name yet"

        if not self.save_for_actor(JournalActor.HUMAN, ""):
            return f"Could not save {self._document.path()}"

        return None

    def get_cursor_info(self) -> dict[str, Any]:
        """Return where the window last reported its cursor and selection."""
        return dict(self._cursor)

    def get_selected_text(self) -> str:
        """Return the text the window last reported as selected."""
        return str(self._cursor.get("selected_text", ""))

    def get_editor_info(self) -> dict[str, Any]:
        """Return what the editor holds and how it is shown."""
        language = ProgrammingLanguageUtils.from_file_extension(self._document.path())
        return {
            "line_count": self._document.block_count(),
            "language": ProgrammingLanguageUtils.get_display_name(language),
            "language_id": language.name,
            "encoding": "UTF-8",
            "is_modified": self._document.is_modified(),
            "file_path": self._document.path(),
            "untitled_number": None,
            "read_only": self._document.read_only(),
        }

    def goto_line(self, line: int, column: int = 1) -> None:
        """Ask the window to move its cursor to a position and bring it into view."""
        self._send({"type": "editor_goto", "context_id": self._context_id, "line": line, "column": column})

    def apply_unified_diff(self, diff_text: str) -> dict[str, Any]:
        """Apply a diff to the document, and send the window the changed text."""
        result = apply_diff_to_document(self._document, diff_text)
        if result["success"]:
            self._send_text()
            self._update_modified()

        return result

    def save_for_actor(self, actor: JournalActor, conversation: str) -> bool:
        """
        Write the document to its file on behalf of an actor, recorded in the change journal.

        The file is not watched while it is written, so the editor's own write is
        not taken for a change made outside it.
        """
        self._unwatch()
        try:
            self._model.write_to_file(actor, conversation)
            saved = True

        except (OSError, ValueError):
            saved = False

        finally:
            self._watch()

        self._update_modified()
        return saved

    def _send_text(self) -> None:
        """Send the window the document's text, as a new version."""
        self._version += 1
        self._send({
            "type": "editor_text",
            "context_id": self._context_id,
            "text": self._document.to_plain_text(),
            "version": self._version,
        })
        self._send_highlight()

    def _send_highlight(self, reset: bool = False) -> None:
        """
        Colour the text again where it has changed, and send the window the lines whose colours changed.

        Args:
            reset: Whether the window holds no colours yet, so every line is sent.
        """
        if reset:
            self._highlighter = CodeHighlighter(ProgrammingLanguageUtils.from_file_extension(self._document.path()))

        change = self._highlighter.update(self._document.to_plain_text())
        if change is None:
            return

        start, removed, lines = change
        self._send({
            "type": "editor_highlight",
            "context_id": self._context_id,
            "reset": reset,
            "start": start,
            "removed": removed,
            "lines": lines,
        })

    def _update_modified(self) -> None:
        """Tell the registry whether the editor has unsaved changes, if that has changed."""
        info = self._registry.get(self._context_id)
        modified = self._document.is_modified()
        if info is not None and info.is_modified != modified:
            self._registry.update(self._context_id, is_modified=modified)

    def _watch(self) -> None:
        """Watch the file, if there is one and it can change."""
        path = self._document.path()
        if path and not self._document.read_only():
            self._file_watcher.watch_file(path, self._on_file_changed)
            self._watched = path

    def _unwatch(self) -> None:
        """Stop watching the file."""
        if self._watched:
            self._file_watcher.unwatch_file(self._watched, self._on_file_changed)
            self._watched = ""

    def _on_file_changed(self, _path: str) -> None:
        """
        Load the file again after it changes outside the editor, unless the user has unsaved changes.

        Unsaved changes are never overwritten: the user decides by saving them or
        closing the editor.
        """
        path = self._document.path()
        if path != self._watched:
            # The file was renamed: it is watched where it is now, and its text is unchanged.
            self._unwatch()
            self._watch()
            return

        if self._document.is_modified():
            return

        try:
            if os.path.exists(path):
                self._document.load_from_disk()

            else:
                self._document.set_text("")
                self._document.mark_saved()

        except OSError:
            self._document.set_text("")
            self._document.mark_saved()

        self._send_text()
        self._update_modified()
