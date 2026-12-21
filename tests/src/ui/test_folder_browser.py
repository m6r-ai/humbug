"""Tests for browsing folders to find a mindspace in."""

import os

import pytest

from ui.folder_browser import browse_folders


def test_only_visible_folders_are_listed_and_mindspaces_are_marked(tmp_path):
    """Files and hidden folders are left out, folders are sorted ignoring case, and mindspaces are marked."""
    for folder in ("beta", "Alpha", ".hidden", "ms"):
        os.makedirs(tmp_path / folder)

    (tmp_path / "file.txt").write_text("x")
    listing = browse_folders(str(tmp_path), lambda path: os.path.basename(path) == "ms")

    assert listing["path"] == str(tmp_path)
    assert listing["parent"] == str(tmp_path.parent)
    assert listing["is_mindspace"] is False
    assert listing["entries"] == [
        {"name": "Alpha", "is_mindspace": False},
        {"name": "beta", "is_mindspace": False},
        {"name": "ms", "is_mindspace": True},
    ]


def test_no_path_means_the_home_folder(tmp_path, monkeypatch):
    """An empty path lists the user's home folder."""
    monkeypatch.setenv("HOME", str(tmp_path))
    assert browse_folders("", lambda _path: False)["path"] == str(tmp_path)


def test_the_top_of_the_file_system_has_no_parent():
    """The root folder has no parent to go up to."""
    assert browse_folders(os.path.abspath(os.sep), lambda _path: False)["parent"] is None


def test_a_relative_or_missing_folder_is_refused(tmp_path):
    """A relative path is refused, and a folder that does not exist cannot be read."""
    with pytest.raises(ValueError):
        browse_folders("somewhere", lambda _path: False)

    with pytest.raises(OSError):
        browse_folders(str(tmp_path / "missing"), lambda _path: False)
