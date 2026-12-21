"""Tests for the diff context model."""

from context.context_info import ContextInfo
from diff_context import DiffContext
from diff_context.diff_context import create_diff_context


class TestDiffContext:
    """Tests for DiffContext."""

    def test_context_id_is_returned(self) -> None:
        """The context id supplied at construction is returned."""
        context = DiffContext("ctx-1", "/tmp/example.py")

        assert context.context_id() == "ctx-1"

    def test_save_content_state_persists_path(self) -> None:
        """Only the path is persisted, since the diff is regenerated on restore."""
        context = DiffContext("ctx-1", "/tmp/example.py")

        assert context.save_content_state() == {"path": "/tmp/example.py"}

    def test_get_info_reports_path_and_filename(self) -> None:
        """The info dictionary reports the path and its basename."""
        context = DiffContext("ctx-1", "/tmp/example.py")

        assert context.get_info() == {
            "path": "/tmp/example.py",
            "filename": "example.py",
        }

    def test_save_content_state_persists_journal_sequence(self) -> None:
        """A diff against a recorded version persists the journal entry it compares against."""
        context = DiffContext("ctx-1", "/tmp/example.py", journal_sequence=7)

        assert context.save_content_state() == {"path": "/tmp/example.py", "journal_sequence": 7}

    def test_scroll_to_line_acts_on_the_attached_view(self) -> None:
        """Requesting a scroll asks the attached view and reports its answer."""
        view = _RecordingView(found=True)
        context = DiffContext("ctx-1", "/tmp/example.py")
        context.attach_view(view)

        assert context.scroll_to_line(42) is True
        assert view.lines == [42]

    def test_scroll_to_line_reports_a_line_the_view_did_not_find(self) -> None:
        """A line the view cannot find is reported as not scrolled to."""
        context = DiffContext("ctx-1", "/tmp/example.py")
        context.attach_view(_RecordingView(found=False))

        assert context.scroll_to_line(42) is False

    def test_scroll_to_line_without_a_view_reports_failure(self) -> None:
        """With no view attached, a scroll request reports that nothing was scrolled."""
        context = DiffContext("ctx-1", "/tmp/example.py")

        assert context.scroll_to_line(42) is False

    def test_a_detached_view_is_no_longer_asked(self) -> None:
        """Once its view detaches, the context has no view to act on."""
        view = _RecordingView(found=True)
        context = DiffContext("ctx-1", "/tmp/example.py")
        context.attach_view(view)
        context.detach_view(view)

        assert context.scroll_to_line(42) is False
        assert not view.lines

    def test_a_replaced_view_cannot_detach_its_replacement(self) -> None:
        """A view going away after another has been attached leaves the new one attached."""
        old_view = _RecordingView(found=True)
        new_view = _RecordingView(found=True)
        context = DiffContext("ctx-1", "/tmp/example.py")
        context.attach_view(old_view)
        context.attach_view(new_view)
        context.detach_view(old_view)

        assert context.scroll_to_line(42) is True
        assert new_view.lines == [42]


class TestCreateDiffContext:
    """Tests for the diff model factory."""

    def test_the_model_takes_the_context_identity_and_path(self) -> None:
        """The built model belongs to the context it was built for."""
        context = create_diff_context(_info(), {})

        assert context.context_id() == "ctx-1"
        assert context.get_info()["path"] == "/tmp/example.py"
        assert context.journal_sequence() is None
        assert context.initial_line() is None

    def test_open_parameters_set_the_journal_entry_and_first_line(self) -> None:
        """A journal entry and a line to show first are taken from the open parameters."""
        context = create_diff_context(_info(), {"journal_sequence": 7, "line": 12})

        assert context.journal_sequence() == 7
        assert context.initial_line() == 12

    def test_saved_content_state_rebuilds_the_same_comparison(self) -> None:
        """A model built from another's saved content state compares against the same version."""
        original = DiffContext("ctx-1", "/tmp/example.py", journal_sequence=7)

        rebuilt = create_diff_context(_info(), original.save_content_state())

        assert rebuilt.journal_sequence() == 7


class _RecordingView:
    """A diff view that records the lines it is asked to show."""

    def __init__(self, found: bool) -> None:
        self._found = found
        self.lines: list[int] = []

    def scroll_to_line(self, line: int) -> bool:
        self.lines.append(line)
        return self._found


def _info() -> ContextInfo:
    """Return the ContextInfo of a diff context."""
    return ContextInfo(
        context_id="ctx-1",
        context_type="diff",
        path="/tmp/example.py",
        title="example.py",
        is_modified=False,
        is_ephemeral=False,
    )
