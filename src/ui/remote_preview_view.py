from collections.abc import Callable
import os
from typing import Any

from preview_context.preview_content import PreviewContentType
from preview_context.preview_context import PreviewContext
from preview_context.preview_error import PreviewIOError

from ui.markdown_tree import markdown_tree
from ui.ui_file_watcher import UIFileWatcher


def encode_block(content_type: PreviewContentType, text: str, path: str, is_source: bool) -> dict[str, Any]:
    """
    Encode one block of a preview as the window receives it.

    Markdown is sent parsed, so the window only draws it; any other file is sent
    as its text.

    Args:
        content_type: What the block holds.
        text: The block's text.
        path: The previewed path, which relative image paths are resolved against.
        is_source: True if the block is the previewed file itself, so its lines
            are the file's lines.

    Returns:
        The encoded block.
    """
    if content_type == PreviewContentType.FILE:
        return {"kind": "file", "text": text, "source": is_source}

    return {"kind": "markdown", "tree": markdown_tree(text, path), "source": is_source}


class RemotePreviewView:
    """
    A preview shown in the window, attached to its model as the model's view.

    It sends the window the preview's content when it is shown, and again
    whenever any file the content was built from changes, and passes the
    model's requests to scroll on to the window.
    """

    def __init__(
        self,
        context_id: str,
        model: PreviewContext,
        file_watcher: UIFileWatcher,
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        """
        Prepare a view of a preview; nothing is sent until it is shown.

        Args:
            context_id: The preview's context.
            model: The preview's model.
            file_watcher: Watches the files the content is built from.
            send: Queues a message for the window.
        """
        self._context_id = context_id
        self._model = model
        self._file_watcher = file_watcher
        self._send = send
        self._watched: set[str] = set()
        self._block_count = 0
        self._has_source = False

    def show(self) -> None:
        """Attach to the model and send the content."""
        self._model.attach_view(self)
        self._send_preview(self._model.initial_line())

    def hide(self) -> None:
        """Stop watching the content's files and detach from the model."""
        self._watch(set())
        self._model.detach_view(self)

    def scroll_to_content_position(self, block_index: int, section_index: int, position: int, viewport_position: str) -> bool:
        """
        Ask the window to bring a block of the content into view.

        The window places the block, not the position within it: the position is
        an offset into the block's source text, which the window does not have.

        Args:
            block_index: 0-based index of the content block.
            section_index: Section within the block; not used.
            position: Offset within the section; not used.
            viewport_position: Where to place the block: 'top', 'center' or 'bottom'.

        Returns:
            True if the content has that block, False otherwise.
        """
        del section_index, position
        if not 0 <= block_index < self._block_count:
            return False

        self._send({
            "type": "preview_scroll_block",
            "context_id": self._context_id,
            "block": block_index,
            "viewport": viewport_position,
        })
        return True

    def scroll_to_line(self, line: int) -> bool:
        """
        Ask the window to bring a line of the previewed file into view.

        Args:
            line: 1-based line of the previewed file.

        Returns:
            True if the content shows the file's own lines, False for a folder or
            content that could not be read.
        """
        if not self._has_source:
            return False

        self._send({"type": "preview_scroll_line", "context_id": self._context_id, "line": line})
        return True

    def _on_file_changed(self, _path: str) -> None:
        """Send the content again, as it now stands."""
        self._send_preview(None)

    def _watch(self, paths: set[str]) -> None:
        """Watch exactly the given paths."""
        for path in self._watched - paths:
            self._file_watcher.unwatch_file(path, self._on_file_changed)

        for path in paths - self._watched:
            self._file_watcher.watch_file(path, self._on_file_changed)

        self._watched = paths

    def _send_preview(self, initial_line: int | None) -> None:
        """
        Read the content and send it to the window.

        Args:
            initial_line: The line of the file the window should show first, or
                None to keep its place (or start at the top, the first time).
        """
        path = self._model.path()
        message: str | None = None
        try:
            blocks, dependencies = self._model.load()

        except PreviewIOError as e:
            blocks = []
            dependencies = {os.path.abspath(path)}
            message = str(e)

        # A file's own content is the last block; anything before it is its notes.
        source_index = len(blocks) - 1 if blocks and os.path.isfile(path) else None
        self._block_count = len(blocks)
        self._has_source = source_index is not None
        self._watch(dependencies)
        self._send({
            "type": "preview",
            "context_id": self._context_id,
            "blocks": [
                encode_block(content_type, text, path, index == source_index)
                for index, (content_type, text) in enumerate(blocks)
            ],
            "message": message,
            "initial_line": initial_line,
        })
