"""Diff context model."""

import os
from typing import Any, Protocol

from context.context_info import ContextInfo


class DiffContextView(Protocol):
    """The operations on a diff that only a frontend showing it can perform."""

    def scroll_to_line(self, line: int) -> bool:
        """Scroll the given working-tree line into view, returning True if it was found."""


class DiffContext:
    """
    Model-layer context for a diff tab.

    Owns the path of the file being diffed and, when the comparison is against a
    version the change journal recorded, the journal entry that names it.  The
    diff content itself is derived when the tab is built, so neither version is
    persisted.

    The visualisation side-effect (scrolling the viewport to a working-tree line)
    is performed by whichever view a frontend has attached, so the context never
    needs to know about widgets.  See ADR-0026.
    """

    context_type = "diff"

    def __init__(
        self,
        context_id: str,
        path: str,
        journal_sequence: int | None = None,
        initial_line: int | None = None,
    ) -> None:
        """
        Initialise the diff context.

        Args:
            context_id: Stable identifier issued by the ContextRegistry.
            path: Absolute path to the file being diffed.
            journal_sequence: When set, the old side of the diff is the version
                the change journal recorded for that entry.
            initial_line: Working-tree line a view should show first (e.g. when
                opened from the editor), or None.
        """
        self._context_id = context_id
        self._path = path
        self._journal_sequence = journal_sequence
        self._initial_line = initial_line
        self._view: DiffContextView | None = None

    def context_id(self) -> str:
        """Return the stable context identifier."""
        return self._context_id

    def save_content_state(self) -> dict[str, Any]:
        """
        Return this diff's content state as a JSON-safe dictionary.

        The diff is regenerated from the working tree and HEAD when the context
        is restored, so only the path is persisted.

        Returns:
            Dictionary with a path key, plus the journal entry the diff compares
            against when it compares against one.
        """
        state: dict[str, Any] = {"path": self._path}
        if self._journal_sequence is not None:
            state["journal_sequence"] = self._journal_sequence

        return state

    def get_info(self) -> dict[str, Any]:
        """
        Return high-level metadata about the diff.

        Returns:
            Dictionary with path and filename.
        """
        return {
            "path": self._path,
            "filename": os.path.basename(self._path),
        }

    def journal_sequence(self) -> int | None:
        """Return the journal entry whose recorded version is the old side, or None for HEAD."""
        return self._journal_sequence

    def initial_line(self) -> int | None:
        """Return the working-tree line a view should show first, or None."""
        return self._initial_line

    def attach_view(self, view: DiffContextView) -> None:
        """
        Make a frontend's view the one this diff's view operations act on.

        Args:
            view: The view now showing this diff.
        """
        self._view = view

    def detach_view(self, view: DiffContextView) -> None:
        """
        Stop acting on a view that is going away.

        A view that is no longer the attached one is ignored, so a replacement
        attached first is never detached by the view it replaced.

        Args:
            view: The view that is going away.
        """
        if self._view is view:
            self._view = None

    def scroll_to_line(self, line: int) -> bool:
        """
        Request that the attached view scroll the given working-tree line into view.

        Args:
            line: 1-based working-tree line to bring into view.

        Returns:
            True if the line was scrolled into view, False if it was not found
            or no view is attached.
        """
        if self._view is None:
            return False

        return self._view.scroll_to_line(line)


def create_diff_context(info: ContextInfo, parameters: dict[str, Any]) -> DiffContext:
    """
    Build the model for a diff context as it opens or is restored.

    Args:
        info: The context being opened.
        parameters: The open parameters or restored content state: an optional
            journal_sequence and, when opening, an optional line to show first.

    Returns:
        The diff context.
    """
    return DiffContext(
        context_id=info.context_id,
        path=info.path,
        journal_sequence=parameters.get("journal_sequence"),
        initial_line=parameters.get("line"),
    )
