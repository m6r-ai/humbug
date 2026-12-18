from collections.abc import Callable
from typing import Any

from diff_context.diff_context import DiffContext
from diff_context.diff_loader import load_diff
from diff_context.diff_row import DiffRow, DiffRowType, DiffViewMode
from mindspace.mindspace import Mindspace

from ui.ui_file_watcher import UIFileWatcher


ROW_TYPE_NAMES = {
    DiffRowType.CONTEXT: "context",
    DiffRowType.REMOVED: "removed",
    DiffRowType.ADDED: "added",
    DiffRowType.CHANGED: "changed",
}


def encode_row(row: DiffRow) -> list[Any]:
    """
    Encode a row as the client receives it.

    Diffs can run to thousands of rows, so each is a list rather than an object:
    its type, then the left and right text, then the left and right line numbers.

    Args:
        row: The row to encode.

    Returns:
        The encoded row.
    """
    return [ROW_TYPE_NAMES[row.row_type], row.left_text, row.right_text, row.left_line_no, row.right_line_no]


class RemoteDiffView:
    """
    A diff shown in the window, attached to its model as the model's view.

    It sends the window the diff's rows when it is shown, and again whenever the
    file changes, and passes the model's requests to scroll on to the window.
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
        Ask the window to scroll a working-tree line into view.

        Args:
            line: 1-based working-tree line.

        Returns:
            True if the diff has rows to scroll to, False if it shows a message instead.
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
        self._send({
            "type": "diff",
            "context_id": self._context_id,
            "rows": [encode_row(row) for row in load.rows],
            "message": load.message,
            "initial_line": initial_line,
        })
