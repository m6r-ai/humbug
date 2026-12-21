import asyncio
import logging
import os
from collections.abc import Callable
from typing import Any

from git.git_error import GitError
from git.git_repository import GitRepository, find_repo_root
from git.git_status import GitFileStatus
from git.git_status_poller import GitStatusPoller

from ui.ui_file_watcher import UIFileWatcher


class GitSummary:
    """
    Sends the window the mindspace's branch and how many files have uncommitted changes, for its status bar.

    The count is kept current by a git status poller, as the Version Control
    panel's is.  The branch is read when the repository is found, and again
    whenever its HEAD changes, which a checkout does even when no file is
    changed.  Nothing is sent until a repository is found, and the window is
    told when one it was sent goes; it clears its status bar itself when the
    mindspace changes.
    """

    def __init__(self, file_watcher: UIFileWatcher, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Prepare the summary.

        Args:
            file_watcher: Watches the repository.
            send: Sends a message to the window.
        """
        self._file_watcher = file_watcher
        self._send = send
        self._logger = logging.getLogger("GitSummary")
        self._path = ""
        self._available = False
        self._changes = 0
        self._branch = ""
        self._head = ""
        self._last = _NO_REPOSITORY
        self._reading: asyncio.Task | None = None
        self._poller = GitStatusPoller(
            file_watcher.watch_file, file_watcher.unwatch_file, self._on_repo_changed, self._on_status_changed
        )

    def follow(self, path: str) -> None:
        """
        Follow the repository a mindspace is in, sending its summary whenever it changes; "" to stop.

        Args:
            path: The mindspace's folder, or "" to follow nothing.
        """
        if path == self._path:
            return

        self._path = path
        self._available = False
        self._changes = 0
        self._branch = ""
        self._last = _NO_REPOSITORY
        self._watch_head("")
        if self._reading is not None:
            self._reading.cancel()
            self._reading = None

        self._poller.set_mindspace(path)

    def _on_repo_changed(self, available: bool) -> None:
        """Note that a repository has been found or has gone, reading the branch of one found."""
        self._available = available
        self._changes = 0
        self._branch = ""
        if available:
            self._read_branch()

        else:
            self._watch_head("")

        self._send_summary()

    def _on_status_changed(self, files: list[GitFileStatus]) -> None:
        """Count the files with uncommitted changes."""
        self._changes = len(files)
        self._send_summary()

    def _on_head_changed(self, _path: str) -> None:
        """Read the branch again, as the repository's HEAD has moved."""
        self._read_branch()

    def _read_branch(self) -> None:
        """Read the repository's current branch on the executor, in place of any read still running."""
        if self._reading is not None:
            self._reading.cancel()

        self._reading = asyncio.get_running_loop().create_task(self._read(self._path))

    async def _read(self, path: str) -> None:
        """Read a mindspace's repository and branch, and keep them if it is still the mindspace followed."""
        try:
            root, branch = await asyncio.get_running_loop().run_in_executor(None, _repository_and_branch, path)

        except GitError as e:
            self._logger.debug("Could not read the branch of %s: %s", path, str(e))
            return

        if path != self._path:
            return

        self._watch_head("" if root == "" else os.path.join(root, ".git", "HEAD"))
        self._branch = branch
        self._send_summary()

    def _watch_head(self, head: str) -> None:
        """Watch a repository's HEAD file, in place of the one watched before; "" to watch none."""
        if head == self._head:
            return

        if self._head != "":
            self._file_watcher.unwatch_file(self._head, self._on_head_changed)

        self._head = head
        if head != "":
            self._file_watcher.watch_file(head, self._on_head_changed)

    def _send_summary(self) -> None:
        """Send the summary if it differs from the last one sent."""
        summary = {"type": "git_summary", "available": self._available, "branch": self._branch, "changes": self._changes}
        if summary != self._last:
            self._last = summary
            self._send(summary)


_NO_REPOSITORY: dict[str, Any] = {"type": "git_summary", "available": False, "branch": "", "changes": 0}


def _repository_and_branch(path: str) -> tuple[str, str]:
    """Return the root of the repository a folder is in and its current branch, or two empty strings if it is in none."""
    root = find_repo_root(path, path)
    return ("", "") if root is None else (root, GitRepository(root).get_current_branch())
