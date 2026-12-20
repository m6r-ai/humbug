"""Tests for the Version Control panel's list of uncommitted changes."""

import asyncio
import os
import shutil
import subprocess

import pytest

from mindspace.mindspace import Mindspace
from ui.ui_file_watcher import UIFileWatcher
from ui.vcs_panel import VCSPanel


pytestmark = pytest.mark.skipif(shutil.which("git") is None, reason="git is not installed")


@pytest.fixture
def mindspace(tmp_path):
    """An open mindspace that is a git repository with one committed file."""
    path = os.path.realpath(str(tmp_path / "ms"))
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    model.create_mindspace(path, [])
    for command in (["init", "-q"], ["config", "user.email", "t@example.com"], ["config", "user.name", "T"]):
        subprocess.run(["git", *command], cwd=path, check=True)

    with open(os.path.join(path, "a.txt"), "w", encoding="utf-8") as f:
        f.write("one\n")

    subprocess.run(["git", "add", "a.txt"], cwd=path, check=True)
    subprocess.run(["git", "commit", "-q", "-m", "first"], cwd=path, check=True)
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _status_after(mindspace: Mindspace, change) -> dict:
    """Start the panel, make a change, and return the status sent once the change is seen."""
    sent: list[dict] = []

    async def run():
        panel = VCSPanel(mindspace, UIFileWatcher(), sent.append)
        change()
        panel.start()
        for _ in range(100):
            await asyncio.sleep(0.05)
            if sent[-1]["files"]:
                break

        panel.stop()

    asyncio.run(run())
    return sent[-1]


def test_changed_and_new_files_are_listed(mindspace):
    """A modified file and an untracked one are sent with their status letters and relative paths."""
    root = mindspace.mindspace_path()

    def change():
        with open(os.path.join(root, "a.txt"), "w", encoding="utf-8") as f:
            f.write("two\n")

        os.makedirs(os.path.join(root, "docs"))
        with open(os.path.join(root, "docs", "b.md"), "w", encoding="utf-8") as f:
            f.write("new\n")

    status = _status_after(mindspace, change)
    assert status["available"] is True
    files = {(entry["status"], entry["path"]) for entry in status["files"]}
    assert ("M", "a.txt") in files
    assert ("?", "docs/b.md") in files


def test_files_are_named_from_a_mindspace_opened_through_a_link(mindspace, tmp_path):
    """A mindspace opened by a path through a link names its changed files from itself, as git sees them."""
    root = mindspace.mindspace_path()
    link = str(tmp_path / "link")
    os.symlink(root, link)
    mindspace.close_mindspace()
    mindspace.open_mindspace(link)

    def change():
        with open(os.path.join(root, "a.txt"), "w", encoding="utf-8") as f:
            f.write("two\n")

    status = _status_after(mindspace, change)
    files = {(entry["status"], entry["path"]) for entry in status["files"]}
    assert ("M", "a.txt") in files
    assert not [path for _status, path in files if path.startswith("..")]


def test_nothing_is_sent_once_stopped(mindspace):
    """After the panel stops, the poller giving up the repository is not sent to the window."""
    sent: list[dict] = []

    async def run():
        panel = VCSPanel(mindspace, UIFileWatcher(), sent.append)
        panel.start()
        for _ in range(100):
            await asyncio.sleep(0.05)
            if sent[-1]["available"]:
                break

        count = len(sent)
        panel.stop()
        return count

    count_when_stopped = asyncio.run(run())
    assert len(sent) == count_when_stopped


def test_a_mindspace_without_a_repository_says_so(tmp_path):
    """Without a repository the panel says none is available."""
    path = os.path.realpath(str(tmp_path / "plain"))
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    sent: list[dict] = []

    async def run():
        panel = VCSPanel(model, UIFileWatcher(), sent.append)
        panel.start()
        await asyncio.sleep(0.3)
        panel.stop()

    try:
        asyncio.run(run())

    finally:
        model.close_mindspace()

    assert sent[-1] == {"type": "vcs", "available": False, "files": []}
