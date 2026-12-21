"""Tests for the status bar's summary of the mindspace's git branch and changes."""

import asyncio
import os
import shutil
import subprocess

import pytest

from ui.git_summary import GitSummary
from ui.ui_file_watcher import UIFileWatcher


pytestmark = pytest.mark.skipif(shutil.which("git") is None, reason="git is not installed")


@pytest.fixture
def repository(tmp_path):
    """A git repository on the branch "trunk", with one committed file."""
    path = os.path.realpath(str(tmp_path / "ms"))
    os.makedirs(path)
    for command in (
        ["init", "-q", "-b", "trunk"], ["config", "user.email", "t@example.com"], ["config", "user.name", "T"],
    ):
        subprocess.run(["git", *command], cwd=path, check=True)

    with open(os.path.join(path, "a.txt"), "w", encoding="utf-8") as f:
        f.write("one\n")

    subprocess.run(["git", "add", "a.txt"], cwd=path, check=True)
    subprocess.run(["git", "commit", "-q", "-m", "first"], cwd=path, check=True)
    return path


def _summaries(path: str, change=None, until=lambda summary: True) -> list[dict]:
    """Follow a folder, make a change once its first summary with a branch arrives, and return what was sent while following."""
    sent: list[dict] = []
    followed: list[dict] = []

    async def run():
        summary = GitSummary(UIFileWatcher(), sent.append)
        summary.follow(path)
        changed = change is None
        for _ in range(200):
            await asyncio.sleep(0.05)
            if not changed and sent and sent[-1]["branch"]:
                change()
                changed = True

            elif changed and sent and until(sent[-1]):
                break

        followed.extend(sent)
        summary.follow("")

    asyncio.run(run())
    return followed


def test_the_branch_and_a_clean_repository_are_sent(repository):
    """A repository with nothing to commit is sent with its branch and no changes."""
    sent = _summaries(repository, until=lambda summary: summary["branch"] != "")

    assert sent[-1] == {"type": "git_summary", "available": True, "branch": "trunk", "changes": 0}


def test_changed_files_are_counted(repository):
    """Each file with uncommitted changes counts."""
    def change():
        with open(os.path.join(repository, "a.txt"), "w", encoding="utf-8") as f:
            f.write("two\n")

        with open(os.path.join(repository, "b.txt"), "w", encoding="utf-8") as f:
            f.write("new\n")

    sent = _summaries(repository, change, until=lambda summary: summary["changes"] == 2)

    assert sent[-1]["changes"] == 2


def test_a_checkout_sends_the_new_branch(repository):
    """Switching branches with nothing changed still sends the branch now checked out."""
    def change():
        subprocess.run(["git", "checkout", "-q", "-b", "feature"], cwd=repository, check=True)

    sent = _summaries(repository, change, until=lambda summary: summary["branch"] == "feature")

    assert sent[-1]["branch"] == "feature"


def test_no_longer_following_sends_nothing_more(repository):
    """Once the mindspace is no longer followed, nothing more is sent: the window clears its status bar itself."""
    sent: list[dict] = []

    async def run():
        summary = GitSummary(UIFileWatcher(), sent.append)
        summary.follow(repository)
        for _ in range(200):
            await asyncio.sleep(0.05)
            if sent and sent[-1]["available"]:
                break

        count = len(sent)
        summary.follow("")
        await asyncio.sleep(0.2)
        return count

    count = asyncio.run(run())

    assert len(sent) == count


def test_a_folder_outside_any_repository_sends_nothing(tmp_path):
    """A folder that is not in a git repository has no branch to show, so nothing is sent."""
    folder = os.path.realpath(str(tmp_path / "plain"))
    os.makedirs(folder)

    assert not _summaries(folder)
