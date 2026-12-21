"""Editor context model."""

import logging
import os
from typing import Any, Protocol

from context.context_info import ContextInfo
from diff import DiffParseError, DiffMatchError, DiffValidationError, DiffApplicationError
from editor_context.editor_context_document import EditorContextDocument

from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace


class EditorContextView(Protocol):
    """The operations on an editor that only a frontend showing it can perform."""

    def get_cursor_info(self) -> dict[str, Any]:
        """Return the cursor position and selection."""

    def get_selected_text(self) -> str:
        """Return the selected text."""

    def get_editor_info(self) -> dict[str, Any]:
        """Return editor metadata, including what only the view knows (language, untitled number)."""

    def goto_line(self, line: int, column: int = 1) -> None:
        """Move the cursor to a position and bring it into view."""

    def apply_unified_diff(self, diff_text: str) -> dict[str, Any]:
        """Apply a diff through the editing surface, so it joins the view's undo history."""

    def save_for_actor(self, actor: JournalActor, conversation: str) -> bool:
        """Save the buffer on behalf of an actor, returning True on success."""


def apply_diff_to_document(document: EditorContextDocument, diff_text: str) -> dict[str, Any]:
    """
    Apply a unified diff to a document, all of it or none of it.

    Args:
        document: The document to change.
        diff_text: Unified diff format text.

    Returns:
        Dictionary with success, message, hunks_applied, and error_details keys.
    """
    try:
        result = document.apply_diff(diff_text)

    except (DiffParseError, DiffMatchError, DiffValidationError, DiffApplicationError) as e:
        error_details = getattr(e, 'error_details', None) or {
            'phase': 'diff_application',
            'reason': str(e),
        }
        return {
            'success': False,
            'message': str(e),
            'error_details': error_details,
        }

    return {
        'success': result.success,
        'message': result.message,
        'hunks_applied': result.hunks_applied,
        'error_details': result.error_details,
    }


class EditorContext:
    """
    Model-layer context for an open editor tab.

    Owns an ``EditorContextDocument`` (a plain-Python line-based model) and
    implements the data operations the AI tool layer needs: reading,
    searching, diffing, and applying diffs.

    Operations that depend on a frontend widget's cursor or viewport
    (get_cursor_info, get_selected_text, goto_line) are performed by
    whichever view a frontend has attached, as are edits and saves, so they
    join the view's undo history and its file-watching.  With no view
    attached, the methods return sensible defaults or operate on the document
    directly.  See ADR-0026.
    """

    def __init__(
        self,
        context_id: str,
        document: EditorContextDocument,
        mindspace: Mindspace,
        initial_position: tuple[int, int] | None = None,
    ) -> None:
        """
        Initialise the editor context.

        Args:
            context_id: Stable identifier issued by the ContextRegistry.
            document: The ``EditorContextDocument`` model that owns the text content
                and file state.
            mindspace: The mindspace model, whose change journal records every write.
            initial_position: (line, column) a view should show first, or None.
        """
        self._context_id = context_id
        self._document = document
        self._mindspace = mindspace
        self._initial_position = initial_position
        self._view: EditorContextView | None = None
        self._logger = logging.getLogger("EditorContext")

    def context_id(self) -> str:
        """Return the stable context identifier."""
        return self._context_id

    def document(self) -> EditorContextDocument:
        """Return the document a view edits."""
        return self._document

    def initial_position(self) -> tuple[int, int] | None:
        """Return the (line, column) a view should show first, or None."""
        return self._initial_position

    def attach_view(self, view: EditorContextView) -> None:
        """
        Make a frontend's view the one this editor's view operations act on.

        Args:
            view: The view now showing this editor.
        """
        self._view = view

    def detach_view(self, view: EditorContextView) -> None:
        """
        Stop acting on a view that is going away.

        A view that is no longer the attached one is ignored, so a replacement
        attached first is never detached by the view it replaced.

        Args:
            view: The view that is going away.
        """
        if self._view is view:
            self._view = None

    def save_content_state(self) -> dict[str, Any]:
        """
        Return this editor's content state as a JSON-safe dictionary.

        The document text is loaded from the file at the path when the context
        is restored, so only the path is persisted.  View state (cursor
        position, scroll offsets, syntax override) belongs to the frontend.

        Returns:
            Dictionary with a path key.
        """
        return {"path": self._document.path()}

    def get_text_range(
        self,
        start_line: int | None = None,
        end_line: int | None = None,
    ) -> str:
        """
        Get text from the document, optionally limited to a line range.

        Args:
            start_line: Starting line number (1-indexed, inclusive), or None
                for the start of the document.
            end_line: Ending line number (1-indexed, inclusive), or None for
                the end of the document.

        Returns:
            Text content for the specified range.

        Raises:
            ValueError: If the line numbers are invalid.
        """
        return self._document.get_text_range(start_line, end_line)

    def get_cursor_info(self) -> dict[str, Any]:
        """
        Return current cursor position and selection information.

        Asks the attached view.  With no view, returns a default cursor state
        (line 1, column 1, no selection).

        Returns:
            Dictionary with line, column, has_selection, and optional
            selection_start/end and selected_text keys.
        """
        if self._view is not None:
            return self._view.get_cursor_info()

        return {
            'line': 1,
            'column': 1,
            'has_selection': False,
        }

    def get_editor_info(self) -> dict[str, Any]:
        """
        Return editor metadata and document information.

        Asks the attached view.  With no view, builds a minimal dict from the
        ``EditorContextDocument``.

        Returns:
            Dictionary with line_count, language, language_id, encoding,
            is_modified, file_path, and untitled_number.
        """
        if self._view is not None:
            return self._view.get_editor_info()

        return {
            'line_count': self._document.block_count(),
            'language': '',
            'language_id': '',
            'encoding': 'UTF-8',
            'is_modified': self._document.is_modified(),
            'file_path': self._document.path(),
            'untitled_number': None,
            'read_only': self._document.read_only(),
        }

    def find_all_occurrences(
        self,
        search_text: str,
        case_sensitive: bool = False,
        regexp: bool = False,
    ) -> list[dict[str, Any]]:
        """
        Find all occurrences of text in the document.

        Args:
            search_text:   Text or regular expression to search for.
            case_sensitive: Whether the search is case-sensitive.
            regexp:        If True, treat search_text as a regular expression.

        Returns:
            List of dicts with line (1-indexed), column (1-indexed),
            match_text, and context keys.

        Raises:
            ValueError: If regexp is True and search_text is not a valid regex.
        """
        return self._document.find_all_occurrences(search_text, case_sensitive, regexp)

    def get_selected_text(self) -> str:
        """
        Return the currently selected text.

        Asks the attached view.  With no view, returns an empty string.

        Returns:
            Selected text, or empty string if no selection.
        """
        if self._view is not None:
            return self._view.get_selected_text()

        return ''

    def get_diff(self, context_lines: int = 3) -> str:
        """
        Generate a unified diff between the saved file and the current buffer.

        Reads ``is_modified`` and ``file_path`` from the ``EditorContextDocument``
        so this works without a frontend callback.

        Args:
            context_lines: Number of context lines to include (default 3).

        Returns:
            Unified diff string, or empty string if there are no changes or
            the file has never been saved.
        """
        if not self._document.is_modified():
            return ''

        return self._document.get_diff(context_lines)

    def apply_diff(self, diff_text: str) -> dict[str, Any]:
        """
        Apply a unified diff to the editor content.

        This operation is atomic — either all hunks apply successfully or
        none do.

        If a view is attached, it applies the diff through its editing
        surface (which also handles cursor and scroll) and returns a result
        dict.  Otherwise the diff is applied directly to the
        ``EditorContextDocument``.

        Args:
            diff_text: Unified diff format text.

        Returns:
            Dictionary with success, message, hunks_applied, and
            error_details keys.
        """
        if self._view is not None:
            return self._view.apply_unified_diff(diff_text)

        return apply_diff_to_document(self._document, diff_text)

    def save(self, actor: JournalActor = JournalActor.HUMAN, conversation: str = "") -> bool:
        """
        Save the current editor content to file.

        Asks the attached view, so the save goes through the same path as one
        the user makes.  With no view, writes the document with
        ``write_to_file``.

        Args:
            actor: Who is performing the save, recorded in the change journal so
                the change can be attributed.
            conversation: Identifier of the conversation the save belongs to, or
                an empty string when it was not made on a conversation's behalf.

        Returns:
            True if the save was successful.
        """
        if self._view is not None:
            return self._view.save_for_actor(actor, conversation)

        try:
            self.write_to_file(actor, conversation)
            return True

        except (OSError, ValueError):
            return False

    def write_to_file(self, actor: JournalActor, conversation: str) -> None:
        """
        Write the document to its path, recording the change in the change journal.

        This is the one place an editor's content reaches its file.  The journal
        entry is written first and voided if the write fails, so the journal never
        claims a change that did not happen.

        Args:
            actor: Who is performing the save, recorded in the change journal.
            conversation: Identifier of the conversation the save belongs to, or
                an empty string when it was not made on a conversation's behalf.

        Raises:
            ValueError: If the document has no path or is a read-only view.
            OSError: If the file cannot be written.
        """
        path = self._document.path()
        if not path:
            raise ValueError("the document has no file path")

        if self._document.read_only():
            raise ValueError("the document is a read-only view and cannot be written back")

        content = self._document.to_plain_text()

        journal = self._mindspace.journal_target(path)
        journal_entry = None
        if journal is not None:
            file_journal, relative_path = journal
            journal_entry = file_journal.record_write(
                path,
                relative_path,
                content.encode('utf-8'),
                actor,
                conversation,
            )

        try:
            with open(path, 'w', encoding='utf-8') as f:
                f.write(content)

        except OSError:
            if journal_entry is not None:
                self._mindspace.file_journal().void_entries([journal_entry])

            raise

        self._document.mark_saved()

    def goto_line(self, line: int, column: int = 1) -> None:
        """
        Request that the attached view move the cursor to a specific line and column.

        Validates the position against the document, then asks the attached
        view to move.  With no view attached this method validates only.

        Args:
            line:   Target line number (1-indexed).
            column: Target column number (1-indexed, default 1).

        Raises:
            ValueError: If the line or column is out of range.
        """
        total_lines = self._document.block_count()

        if line < 1:
            raise ValueError(f"line must be >= 1, got {line}")

        if line > total_lines:
            raise ValueError(f"line ({line}) exceeds document length ({total_lines} lines)")

        if column < 1:
            raise ValueError(f"column must be >= 1, got {column}")

        line_text = self._document.get_line(line)
        line_length = len(line_text)

        if column > line_length + 1:
            raise ValueError(f"column ({column}) exceeds line length ({line_length})")

        if self._view is not None:
            self._view.goto_line(line, column)


def create_editor_context(info: ContextInfo, parameters: dict[str, Any], mindspace: Mindspace) -> EditorContext:
    """
    Build the model for an editor context as it opens or is restored.

    The document holds the open parameters' content when there is some, which is
    how text that is not on disk, such as an earlier version of a file, arrives.
    Otherwise it is read from the file at the path, when there is one.

    Args:
        info: The context being opened.
        parameters: The open parameters or restored content state: optional
            content, and when opening, an optional line and column to show first.
        mindspace: The mindspace model, whose change journal records every write.

    Returns:
        The editor context.
    """
    content = parameters.get("content")
    document = EditorContextDocument(path=info.path, content=content or "", read_only=info.read_only)
    if content is None and info.path and os.path.exists(info.path):
        try:
            document.load_from_disk()

        except OSError as e:
            logging.getLogger("EditorContext").error("Failed to load file '%s': %s", info.path, str(e))

    line = parameters.get("line")
    initial_position = (line, parameters.get("column", 1)) if line is not None else None
    return EditorContext(info.context_id, document, mindspace, initial_position)
