"""Tests for listing a mindspace folder for the Files panel."""

import os

import pytest

from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from ui.folder_listing import list_folder, mindspace_file
from user.user_file_sort_order import UserFileSortOrder


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace holding files and folders of mixed case, beside the menai-lib folder every mindspace starts with."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    for folder in ("beta", "Zeta/inner"):
        os.makedirs(os.path.join(path, folder))

    for name in ("alpha.txt", ".hidden", "Gamma.md", "Zeta/inner/deep.py"):
        with open(os.path.join(path, name), "w", encoding="utf-8") as f:
            f.write("x")

    yield model

    model.close_mindspace()


def _names(listing: dict) -> list[str]:
    return [entry["name"] for entry in listing["entries"]]


def test_folders_come_first_then_names_ignoring_case(mindspace):
    """By default, folders are listed before files, each sorted by name without regard to case."""
    listing = list_folder(mindspace, "", UserFileSortOrder.DIRECTORIES_FIRST)

    assert listing["path"] == ""
    assert _names(listing) == ["beta", "menai-lib", "Zeta", ".hidden", "alpha.txt", "Gamma.md"]
    assert [entry["is_dir"] for entry in listing["entries"]][:2] == [True, True]


def test_alphabetical_order_mixes_folders_and_files(mindspace):
    """In alphabetical order, folders and files are sorted together."""
    assert _names(list_folder(mindspace, "", UserFileSortOrder.ALPHABETICAL)) == [
        ".hidden", "alpha.txt", "beta", "Gamma.md", "menai-lib", "Zeta",
    ]


def test_a_nested_folder_is_listed_by_its_relative_path(mindspace):
    """A folder inside the mindspace is listed with its path relative to the mindspace."""
    listing = list_folder(mindspace, "Zeta/inner", UserFileSortOrder.DIRECTORIES_FIRST)

    assert (listing["path"], _names(listing)) == ("Zeta/inner", ["deep.py"])


@pytest.mark.parametrize("path", ["..", ".humbug", "/etc"])
def test_folders_outside_the_mindspace_or_in_humbug_are_refused(mindspace, path):
    """Nothing outside the mindspace, and nothing in .humbug, is listed."""
    with pytest.raises(MindspaceError):
        list_folder(mindspace, path, UserFileSortOrder.DIRECTORIES_FIRST)


@pytest.mark.parametrize("relative", [True, False])
def test_a_file_is_named_relative_to_the_mindspace(mindspace, relative):
    """A tab's file is named from the mindspace, with "/" between its parts, whether its path was absolute or not."""
    path = os.path.join("Zeta", "inner", "deep.py")
    given = path if relative else os.path.join(mindspace.mindspace_path(), path)

    assert mindspace_file(mindspace, given) == "Zeta/inner/deep.py"


def test_a_file_reached_through_a_link_to_the_mindspace_is_named_as_the_tree_shows_it(mindspace, tmp_path):
    """A path through a link to the mindspace names the file as the folder listing does."""
    link = tmp_path / "link"
    os.symlink(mindspace.mindspace_path(), link)

    assert mindspace_file(mindspace, str(link / "alpha.txt")) == "alpha.txt"


@pytest.mark.parametrize("path", ["", ".", "..", "/elsewhere/file.txt", os.path.join(".humbug", "settings.json")])
def test_no_file_is_named_for_no_path_the_mindspace_itself_or_a_path_the_tree_does_not_show(mindspace, path):
    """A tab with no path, of the mindspace itself, outside it, or inside .humbug names no file."""
    assert mindspace_file(mindspace, path) == ""
