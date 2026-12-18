"""Tests for searching a mindspace from the window."""

import os

import pytest

from mindspace.mindspace import Mindspace
from ui.search_results import match_span, pattern_problem, search_mindspace


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace with text in two files."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    os.makedirs(os.path.join(path, "docs"))
    with open(os.path.join(path, "docs", "a.md"), "w", encoding="utf-8") as f:
        f.write("alpha\nneedle one\nneedle two\n")

    with open(os.path.join(path, "needle.txt"), "w", encoding="utf-8") as f:
        f.write("nothing here\n")

    yield model

    model.close_mindspace()


def _search(mindspace: Mindspace, query: str, **options: bool) -> dict:
    defaults = {"case_sensitive": False, "whole_word": False, "regexp": False, "include_hidden": False}
    return search_mindspace(mindspace.mindspace_path(), mindspace.conversations_dir(), query, defaults | options)


def test_matches_are_grouped_by_file_with_their_lines(mindspace):
    """Each file with matches is one group, listing its matching lines, and a name match is marked as one."""
    found = _search(mindspace, "needle")
    groups = {group["path"]: group for group in found["results"]}

    assert found["truncated"] is False
    assert [(match["line"], match["text"]) for match in groups["docs/a.md"]["matches"]] == [
        (2, "needle one"), (3, "needle two"),
    ]
    assert groups["docs/a.md"]["kind"] == "file"
    assert groups["needle.txt"]["matches"][0]["is_path_match"] is True


def test_options_narrow_the_search(mindspace):
    """A case-sensitive search does not match text in another case."""
    assert _search(mindspace, "NEEDLE", case_sensitive=True)["results"] == []


def test_a_bad_regular_expression_is_explained():
    """A regular expression that cannot be compiled is explained, and other queries are not checked."""
    assert "not a regular expression" in pattern_problem("(", True)
    assert pattern_problem("(", False) is None


@pytest.mark.parametrize("text, query, options, expected", [
    ("find the Needle here", "needle", {}, (10, 6)),
    ("find the Needle here", "needle", {"case_sensitive": True}, None),
    ("needles and a needle", "needle", {"whole_word": True}, (15, 6)),
    ("value = 42", r"\d+", {"regexp": True}, (9, 2)),
    ("Straße ß needle", "needle", {}, (10, 6)),
    ("nothing", "(", {"regexp": True}, None),
])
def test_a_match_is_found_in_its_line_as_the_search_found_it(text, query, options, expected):
    """The match's column and length follow the search's options, counted in characters."""
    assert match_span(text, query, options) == expected
