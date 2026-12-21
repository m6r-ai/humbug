"""Tests for the preview context model."""

import os

import pytest

from context.context_info import ContextInfo
from mindspace.mindspace import Mindspace
from preview_context import PreviewContext
from preview_context.preview_content import PreviewContent
from preview_context.preview_context import create_preview_context, follow_preview_link
from preview_context.preview_error import PreviewIOError


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace model with a real mindspace open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _write(mindspace: Mindspace, name: str, text: str) -> str:
    """Write a file into the mindspace and return its absolute path."""
    path = os.path.join(mindspace.mindspace_path(), name)
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)

    return path


def _context(mindspace: Mindspace, path: str) -> PreviewContext:
    """Return a preview context for a path."""
    return PreviewContext("ctx-1", path, PreviewContent(mindspace))


class _RecordingView:
    """A preview view that records what it is asked to show."""

    def __init__(self, found: bool = True) -> None:
        self._found = found
        self.lines: list[int] = []
        self.positions: list[tuple[int, int, int, str]] = []

    def scroll_to_content_position(
        self, block_index: int, section_index: int, position: int, viewport_position: str
    ) -> bool:
        self.positions.append((block_index, section_index, position, viewport_position))
        return self._found

    def scroll_to_line(self, line: int) -> bool:
        self.lines.append(line)
        return self._found


class TestContent:
    """The context reads and owns the preview content."""

    def test_content_is_read_when_first_searched(self, mindspace) -> None:
        """A context nothing has loaded reads its file when searched."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha beta\n"))

        assert context.search("beta")["total_matches"] == 1

    def test_info_reports_the_content_without_a_view(self, mindspace) -> None:
        """Metadata is available with no frontend involved."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))

        info = context.get_info()

        assert info["content_type"] == "markdown"
        assert info["has_content"] is True

    def test_load_returns_the_content_and_its_dependencies(self, mindspace) -> None:
        """Loading returns the blocks a view renders and the paths to watch."""
        path = _write(mindspace, "notes.md", "alpha\n")
        context = _context(mindspace, path)

        blocks, dependencies = context.load()

        assert blocks
        assert os.path.abspath(path) in dependencies

    def test_search_sees_content_reloaded_after_the_file_changed(self, mindspace) -> None:
        """After a reload, search finds what the file now holds, not what it held before."""
        path = _write(mindspace, "notes.md", "old words\n")
        context = _context(mindspace, path)
        context.load()

        _write(mindspace, "notes.md", "new words\n")
        context.load()

        assert context.search("new")["total_matches"] == 1
        assert context.search("old")["total_matches"] == 0

    def test_a_failed_reload_keeps_the_content_last_read(self, mindspace) -> None:
        """A reload of a path that has gone leaves the earlier content in place."""
        path = _write(mindspace, "notes.md", "kept words\n")
        context = _context(mindspace, path)
        context.load()
        os.remove(path)

        with pytest.raises(PreviewIOError):
            context.load()

        assert context.search("kept")["total_matches"] == 1

    def test_an_unreadable_path_has_no_content(self, mindspace) -> None:
        """A path that does not exist is searched as empty rather than raising."""
        context = _context(mindspace, os.path.join(mindspace.mindspace_path(), "missing.md"))

        assert context.search("anything")["total_matches"] == 0
        assert context.get_info()["has_content"] is False

    def test_a_new_path_is_read_afresh(self, mindspace) -> None:
        """After the path changes, the content comes from the new path."""
        context = _context(mindspace, _write(mindspace, "a.md", "from a\n"))
        context.load()

        context.set_path(_write(mindspace, "b.md", "from b\n"))

        assert context.path().endswith("b.md")
        assert context.search("from b")["total_matches"] == 1

    def test_only_the_path_is_persisted(self, mindspace) -> None:
        """The content is read again on restore, so only the path is saved."""
        path = _write(mindspace, "notes.md", "alpha\n")

        assert _context(mindspace, path).save_content_state() == {"path": path}


class TestView:
    """The context acts on the view a frontend has attached."""

    def test_scroll_to_line_acts_on_the_attached_view(self, mindspace) -> None:
        """Requesting a line asks the attached view and reports its answer."""
        view = _RecordingView()
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))
        context.attach_view(view)

        assert context.scroll_to_line(12) is True
        assert view.lines == [12]

    def test_scroll_to_line_without_a_view_reports_failure(self, mindspace) -> None:
        """With no view attached, a scroll request reports that nothing was scrolled."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))

        assert context.scroll_to_line(12) is False

    def test_scroll_to_acts_on_the_attached_view(self, mindspace) -> None:
        """A scroll to a block that exists is passed to the view."""
        view = _RecordingView()
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))
        context.attach_view(view)

        assert context.scroll_to(0, 0, 3, "top") is True
        assert view.positions == [(0, 0, 3, "top")]

    def test_scroll_to_a_missing_block_is_refused(self, mindspace) -> None:
        """A block index past the content is refused without asking the view."""
        view = _RecordingView()
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))
        context.attach_view(view)

        assert context.scroll_to(99) is False
        assert not view.positions

    def test_scroll_to_without_a_view_reports_failure(self, mindspace) -> None:
        """With no view attached, a scroll to a real block reports that nothing was scrolled."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))

        assert context.scroll_to(0) is False

    def test_a_replaced_view_cannot_detach_its_replacement(self, mindspace) -> None:
        """A view going away after another has been attached leaves the new one attached."""
        old_view = _RecordingView()
        new_view = _RecordingView()
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))
        context.attach_view(old_view)
        context.attach_view(new_view)
        context.detach_view(old_view)

        assert context.scroll_to_line(3) is True
        assert new_view.lines == [3]


class TestCreatePreviewContext:
    """Tests for the preview model factory."""

    def test_the_model_takes_the_context_path_and_first_line(self, mindspace) -> None:
        """The built model previews the context's path and keeps the line to show first."""
        path = _write(mindspace, "notes.md", "alpha\n")
        info = ContextInfo(
            context_id="ctx-1", context_type="preview", path=path, title="notes.md", is_modified=False,
        )

        context = create_preview_context(info, {"line": 4}, mindspace)

        assert context.context_id() == "ctx-1"
        assert context.path() == path
        assert context.initial_line() == 4


class TestFollowPreviewLink:
    """Following a link in a preview's content."""

    def test_a_relative_link_is_resolved_against_the_previewed_file(self, mindspace) -> None:
        """A relative link names the path beside the previewed file."""
        target = _write(mindspace, "other.md", "beta\n")
        context = _context(mindspace, _write(mindspace, "notes.md", "[x](other.md)\n"))

        assert context.resolve_link("other.md") == target

    def test_a_local_link_opens_an_ephemeral_preview(self, mindspace) -> None:
        """Following a link to a path opens a temporary preview of it, requested by the preview."""
        target = _write(mindspace, "other.md", "beta\n")
        context = _context(mindspace, _write(mindspace, "notes.md", "[x](other.md)\n"))
        contexts = mindspace.contexts()

        assert follow_preview_link(context, "other.md", contexts, "ctx-1") is True

        opened = contexts.get_by_path_and_type(target, "preview")
        assert opened is not None
        assert opened.is_ephemeral
        assert opened.title == "other.md"

    def test_a_link_to_an_open_preview_focuses_it(self, mindspace) -> None:
        """Following a link to a path already previewed focuses that preview rather than opening another."""
        target = _write(mindspace, "other.md", "beta\n")
        context = _context(mindspace, _write(mindspace, "notes.md", "[x](other.md)\n"))
        contexts = mindspace.contexts()
        existing = contexts.open("preview", path=target, title="other.md")
        contexts.open("preview", path=_write(mindspace, "third.md", ""), title="third.md")

        follow_preview_link(context, "other.md", contexts, "ctx-1")

        assert contexts.current_context_id() == existing
        assert len(contexts) == 2

    def test_an_external_link_is_left_to_the_frontend(self, mindspace) -> None:
        """A web link opens nothing, and says so."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))
        contexts = mindspace.contexts()

        assert follow_preview_link(context, "https://example.com", contexts, "ctx-1") is False
        assert len(contexts) == 0

    def test_a_link_to_a_missing_path_is_an_error(self, mindspace) -> None:
        """A link naming a path that does not exist is reported, and opens nothing."""
        context = _context(mindspace, _write(mindspace, "notes.md", "alpha\n"))

        with pytest.raises(PreviewIOError):
            follow_preview_link(context, "missing.md", mindspace.contexts(), "ctx-1")
