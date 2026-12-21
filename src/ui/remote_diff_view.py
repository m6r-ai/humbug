from collections.abc import Callable
from typing import Any

from diff_context.diff_context import DiffContext
from diff_context.diff_loader import load_diff
from diff_context.diff_row import DiffRow, DiffViewMode
from mindspace.mindspace import Mindspace
from syntax.programming_language_utils import ProgrammingLanguageUtils

from ui.code_highlighter import CodeHighlighter, Span
from ui.ui_file_watcher import UIFileWatcher


def diff_sides(rows: list[DiffRow]) -> tuple[str, str]:
    """
    Return the two versions a diff compares, from its rows.

    The rows carry every line of both versions, each side numbered where it has
    a line, so each version is its side's lines in order.

    Args:
        rows: The diff's side-by-side rows.

    Returns:
        The old version's text and the new version's text.
    """
    old = [row.left_text for row in rows if row.left_line_no is not None]
    new = [row.right_text for row in rows if row.right_line_no is not None]
    return "\n".join(old), "\n".join(new)


def colour(path: str, text: str) -> list[list[Span]]:
    """
    Return a text's colours as an editor of the file would show them.

    Args:
        path: The file the text is a version of, which says its language.
        text: The text.

    Returns:
        Each line's runs of [length, style].
    """
    coloured = CodeHighlighter(ProgrammingLanguageUtils.from_file_extension(path)).update(text)
    return [] if coloured is None else coloured[2]


class RemoteDiffView:
    """
    A diff shown in the window, attached to its model as the model's view.

    It sends the window the two versions the diff compares, each coloured as an
    editor would colour it, when it is shown and again whenever the file changes,
    and passes the model's requests to scroll on to the window.  The window works
    out the differences between them itself, as it draws them.
    """

    def __init__(
        self,
        context_id: str,
        path: str,
        model: DiffContext,
        mindspace: Mindspace,
        file_watcher: UIFileWatcher,
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        """
        Prepare a view of a diff; nothing is sent until it is shown.

        Args:
            context_id: The diff's context.
            path: The file being diffed.
            model: The diff's model.
            mindspace: The open mindspace.
            file_watcher: Watches the file so the diff can be refreshed.
            send: Queues a message for the window.
        """
        self._context_id = context_id
        self._path = path
        self._model = model
        self._mindspace = mindspace
        self._file_watcher = file_watcher
        self._send = send
        self._has_rows = False

    def show(self) -> None:
        """Attach to the model, send the diff, and start watching the file."""
        self._model.attach_view(self)
        self._send_diff(self._model.initial_line())
        self._file_watcher.watch_file(self._path, self._on_file_changed)

    def hide(self) -> None:
        """Stop watching the file and detach from the model."""
        self._file_watcher.unwatch_file(self._path, self._on_file_changed)
        self._model.detach_view(self)

    def scroll_to_line(self, line: int) -> bool:
        """
        Ask the window to scroll a line of the new version into view.

        Args:
            line: 1-based working-tree line.

        Returns:
            True if the diff has versions to scroll, False if it shows a message instead.
        """
        if not self._has_rows:
            return False

        self._send({"type": "diff_scroll", "context_id": self._context_id, "line": line})
        return True

    def _on_file_changed(self, _path: str) -> None:
        """Send the diff again, as it now stands."""
        self._send_diff(None)

    def _send_diff(self, initial_line: int | None) -> None:
        """
        Load the diff and send it to the window.

        Args:
            initial_line: The working-tree line the window should show first, or
                None to keep its place (or start at the first change, the first time).
        """
        load = load_diff(self._path, self._model.journal_sequence(), self._mindspace, DiffViewMode.SIDE_BY_SIDE)
        self._has_rows = bool(load.rows)
        old_text, new_text = diff_sides(load.rows)
        language = ProgrammingLanguageUtils.from_file_extension(self._path)
        settings = self._mindspace.settings()
        self._send({
            "type": "diff",
            "context_id": self._context_id,
            "language": ProgrammingLanguageUtils.get_display_name(language),
            "old_text": old_text,
            "new_text": new_text,
            "old_colours": colour(self._path, old_text) if self._has_rows else [],
            "new_colours": colour(self._path, new_text) if self._has_rows else [],
            "message": load.message,
            "initial_line": initial_line,
            "side_by_side": settings.diff_side_by_side if settings is not None else False,
        })
