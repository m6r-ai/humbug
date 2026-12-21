from dataclasses import dataclass
import logging
import os

from diff import DiffParseError, DiffParser
from mindspace.mindspace import Mindspace

from diff_context.diff_row import DiffRow, DiffViewMode
from diff_context.diff_source import DiffSourceError, GitWorkingTreeDiffSource, JournalDiffSource
from diff_context.diff_view_builder import DiffViewBuilder


_logger = logging.getLogger("DiffLoader")


@dataclass
class DiffLoad:
    """
    What a diff view shows: its rows, or a message saying why there are none.

    Exactly one of the two is meaningful: rows is empty whenever message is set.
    """

    rows: list[DiffRow]
    message: str | None


def load_diff(path: str, journal_sequence: int | None, mindspace: Mindspace, mode: DiffViewMode) -> DiffLoad:
    """
    Build the rows a view shows for a diff, from the versions it compares.

    Every frontend loads a diff through here, so they show the same rows and the
    same messages.

    Args:
        path: Absolute path to the file being diffed.
        journal_sequence: The journal entry whose recorded version is the old
            side, or None to compare the working tree against HEAD.
        mindspace: The open mindspace.
        mode: The layout the rows are built for.

    Returns:
        The rows, or a message when the versions cannot be read or compared, or
        do not differ.
    """
    source: GitWorkingTreeDiffSource | JournalDiffSource
    if journal_sequence is None:
        source = GitWorkingTreeDiffSource(path, mindspace.mindspace_path())

    else:
        source = JournalDiffSource(path, journal_sequence, mindspace)

    try:
        old_lines, new_lines, diff_text = source.fetch()

    except DiffSourceError as e:
        _logger.error("Could not build a diff for '%s': %s", path, e)
        return DiffLoad(rows=[], message=str(e))

    if not diff_text.strip():
        return DiffLoad(rows=[], message=f"No differences — '{os.path.basename(path)}' is identical to HEAD.")

    try:
        hunks = DiffParser().parse(diff_text)

    except DiffParseError as e:
        _logger.error("Failed to parse diff for '%s': %s", path, e)
        return DiffLoad(rows=[], message="Could not parse the diff output.")

    return DiffLoad(rows=DiffViewBuilder().build(old_lines, new_lines, hunks, mode=mode), message=None)
