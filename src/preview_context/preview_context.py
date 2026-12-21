import os
import re
from typing import Any, Protocol

from context.context_info import ContextInfo
from context.context_registry import ContextRegistry
from mindspace.mindspace import Mindspace

from preview_context.preview_content import PreviewContent, PreviewContentType
from preview_context.preview_error import PreviewIOError


class PreviewContextView(Protocol):
    """The operations on a preview that only a frontend showing it can perform."""

    def scroll_to_content_position(
        self, block_index: int, section_index: int, position: int, viewport_position: str
    ) -> bool:
        """Scroll to a position in the content, returning True if it was reached."""

    def scroll_to_line(self, line: int) -> bool:
        """Scroll the given source line into view, returning True if it was found."""


class PreviewContext:
    """
    Model-layer context for a preview tab.

    Owns the raw content strings from PreviewContent and implements search
    against them directly.  The content is read from the path when it is first
    needed and again whenever a view reloads it, so what is searched is what
    was last read.

    The visualisation side-effect (scrolling the viewport to a position) is
    performed by whichever view a frontend has attached, so the context never
    needs to know about widgets.  See ADR-0026.
    """

    context_type = "preview"

    def __init__(
        self,
        context_id: str,
        path: str,
        loader: PreviewContent,
        initial_line: int | None = None,
    ) -> None:
        """
        Initialise the preview context.

        Args:
            context_id: Stable identifier issued by the ContextRegistry.
            path: Absolute path to the file or directory being previewed.
            loader: Reads the preview content for a path.
            initial_line: Source line a view should show first (e.g. when
                opened from the editor), or None.
        """
        self._context_id = context_id
        self._path = path
        self._loader = loader
        self._initial_line = initial_line
        self._content_blocks: list[tuple[PreviewContentType, str]] | None = None
        self._view: PreviewContextView | None = None

    def context_id(self) -> str:
        """Return the stable context identifier."""
        return self._context_id

    def save_content_state(self) -> dict[str, Any]:
        """
        Return this preview's content state as a JSON-safe dictionary.

        The content blocks are derived from the file at the path and are read
        again when the context is restored, so only the path is persisted.

        Returns:
            Dictionary with a path key.
        """
        return {"path": self._path}

    def path(self) -> str:
        """Return the path being previewed."""
        return self._path

    def set_path(self, path: str) -> None:
        """
        Preview a different path, as when the file is renamed.

        The content is read from the new path when it is next needed.

        Args:
            path: The new absolute path.
        """
        self._path = path
        self._content_blocks = None

    def initial_line(self) -> int | None:
        """Return the source line a view should show first, or None."""
        return self._initial_line

    def resolve_link(self, target: str) -> str | None:
        """
        Resolve a link in this preview's content to the path it names.

        Args:
            target: The link's target, relative to the previewed path or absolute.

        Returns:
            The absolute path, with any anchor kept, or None for an external link
            or an anchor within this preview.

        Raises:
            PreviewIOError: If the link names a path that does not exist.
        """
        return self._loader.resolve_link(self._path, target)

    def load(self) -> tuple[list[tuple[PreviewContentType, str]], set[str]]:
        """
        Read the preview content from the path and keep it as this preview's content.

        Returns:
            The content blocks, and the paths the content was built from.

        Raises:
            PreviewIOError: If the path cannot be read.  The content last read
                is kept.
        """
        content_blocks, dependencies = self._loader.get_preview_content(self._path)
        self._content_blocks = content_blocks
        return list(content_blocks), dependencies

    def _get_content_blocks(self) -> list[tuple[PreviewContentType, str]]:
        """
        Return the content last read, reading it first if it never has been.

        A path that cannot be read has no content.
        """
        if self._content_blocks is None:
            try:
                self.load()

            except PreviewIOError:
                return []

        return self._content_blocks or []

    def get_info(self) -> dict[str, Any]:
        """
        Return high-level metadata about the preview content.

        Returns:
            Dictionary with path, content_type, block_count, and has_content.
        """
        if os.path.isdir(self._path):
            content_type = "directory"

        else:
            file_type = self._loader.get_file_type(self._path)
            content_type = "file" if file_type == "other" else file_type

        content_blocks = self._get_content_blocks()
        return {
            "path": self._path,
            "content_type": content_type,
            "content_blocks": len(content_blocks),
            "has_content": bool(content_blocks),
        }

    def search(
        self,
        search_text: str,
        case_sensitive: bool = False,
        max_results: int = 50,
        regexp: bool = False,
    ) -> dict[str, Any]:
        """
        Search for text across all raw content strings.

        Args:
            search_text:   Text or regular expression to search for.
            case_sensitive: Whether the search is case-sensitive.
            max_results:   Maximum number of matches to return.
            regexp:        If True, treat search_text as a regular expression.

        Returns:
            Dictionary with search_text, case_sensitive, total_matches,
            returned_matches, and a matches list.

        Raises:
            ValueError: If regexp is True and search_text is not a valid regex.
        """
        if not search_text:
            return {
                "search_text": search_text,
                "case_sensitive": case_sensitive,
                "total_matches": 0,
                "returned_matches": 0,
                "matches": [],
            }

        flags = 0 if case_sensitive else re.IGNORECASE

        if regexp:
            try:
                pattern = re.compile(search_text, flags)

            except re.error as e:
                raise ValueError(f"Invalid regular expression: {e}") from e

        else:
            pattern = None

        matches: list[dict[str, Any]] = []

        for block_idx, (_content_type, raw_text) in enumerate(self._get_content_blocks()):
            if pattern is not None:
                for m in pattern.finditer(raw_text):
                    pos = m.start()
                    context_start = max(0, pos - 50)
                    context_end = min(len(raw_text), m.end() + 50)
                    matches.append({
                        "block_index": block_idx,
                        "section_index": 0,
                        "start_position": pos,
                        "end_position": m.end(),
                        "context_before": raw_text[context_start:pos],
                        "match_text": m.group(),
                        "context_after": raw_text[m.end():context_end],
                    })
                    if len(matches) >= max_results:
                        break

            else:
                search_str = search_text if case_sensitive else search_text.lower()
                haystack = raw_text if case_sensitive else raw_text.lower()
                pos = 0
                while True:
                    pos = haystack.find(search_str, pos)
                    if pos == -1:
                        break

                    context_start = max(0, pos - 50)
                    context_end = min(len(raw_text), pos + len(search_text) + 50)
                    matches.append({
                        "block_index": block_idx,
                        "section_index": 0,
                        "start_position": pos,
                        "end_position": pos + len(search_text),
                        "context_before": raw_text[context_start:pos],
                        "match_text": raw_text[pos:pos + len(search_text)],
                        "context_after": raw_text[pos + len(search_text):context_end],
                    })
                    if len(matches) >= max_results:
                        break

                    pos += 1

            if len(matches) >= max_results:
                break

        return {
            "search_text": search_text,
            "case_sensitive": case_sensitive,
            "total_matches": len(matches),
            "returned_matches": len(matches),
            "matches": matches,
        }

    def attach_view(self, view: PreviewContextView) -> None:
        """
        Make a frontend's view the one this preview's view operations act on.

        Args:
            view: The view now showing this preview.
        """
        self._view = view

    def detach_view(self, view: PreviewContextView) -> None:
        """
        Stop acting on a view that is going away.

        A view that is no longer the attached one is ignored, so a replacement
        attached first is never detached by the view it replaced.

        Args:
            view: The view that is going away.
        """
        if self._view is view:
            self._view = None

    def scroll_to(
        self,
        block_index: int,
        section_index: int = 0,
        text_position: int = 0,
        viewport_position: str = "center",
    ) -> bool:
        """
        Request that the attached view scroll to a specific content position.

        Validates the block_index against the known content before asking the
        view.

        Args:
            block_index:       0-based index of the content block.
            section_index:     0-based section within the block.
            text_position:     Text position within the section.
            viewport_position: Where in the viewport to place the target
                               ('top', 'center', or 'bottom').

        Returns:
            True if the view scrolled to the position, False if the
            block_index is out of range, the view could not reach the
            position, or no view is attached.
        """
        if block_index < 0 or block_index >= len(self._get_content_blocks()):
            return False

        if self._view is None:
            return False

        return self._view.scroll_to_content_position(
            block_index, section_index, text_position, viewport_position
        )

    def scroll_to_line(self, line: int) -> bool:
        """
        Request that the attached view scroll the given source line into view.

        Args:
            line: 1-based source line to bring into view.

        Returns:
            True if the line was scrolled into view, False if it was not found
            or no view is attached.
        """
        if self._view is None:
            return False

        return self._view.scroll_to_line(line)


def follow_preview_link(preview: PreviewContext, target: str, contexts: ContextRegistry, requester_id: str) -> bool:
    """
    Show the path a preview's link names in a preview of its own.

    A preview of that path already open is focused; otherwise one is opened, as
    an ephemeral preview, so following links does not leave a trail of tabs.

    Args:
        preview: The preview the link is in.
        target: The link's target.
        contexts: The registry to open or focus the preview in.
        requester_id: The context following the link.

    Returns:
        True if the link named a path and it is now shown, False if it is an
        external link, which the frontend opens itself.

    Raises:
        PreviewIOError: If the link names a path that does not exist.
    """
    resolved_path = preview.resolve_link(target)
    if resolved_path is None:
        return False

    existing = contexts.get_by_path_and_type(resolved_path, "preview")
    if existing:
        contexts.focus(existing.context_id)
        return True

    contexts.open(
        context_type="preview",
        path=resolved_path,
        title=os.path.basename(os.path.normpath(resolved_path)),
        is_ephemeral=True,
        requester_id=requester_id,
    )
    return True


def create_preview_context(info: ContextInfo, parameters: dict[str, Any], mindspace: Mindspace) -> PreviewContext:
    """
    Build the model for a preview context as it opens or is restored.

    Args:
        info: The context being opened.
        parameters: The open parameters or restored content state: when
            opening, an optional line to show first.
        mindspace: The mindspace model, used for paths in directory listings.

    Returns:
        The preview context.
    """
    return PreviewContext(
        context_id=info.context_id,
        path=info.path,
        loader=PreviewContent(mindspace),
        initial_line=parameters.get("line"),
    )
