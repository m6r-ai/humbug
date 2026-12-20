import os
from collections.abc import Callable
from typing import Any

from git.git_status import GitFileStatus, GitStatusCode
from git.git_status_poller import GitStatusPoller
from mindspace.mindspace import Mindspace

from ui.ui_file_watcher import UIFileWatcher


STATUS_LETTERS = {
    GitStatusCode.MODIFIED: "M",
    GitStatusCode.ADDED: "A",
    GitStatusCode.DELETED: "D",
    GitStatusCode.RENAMED: "R",
    GitStatusCode.COPIED: "C",
    GitStatusCode.UNTRACKED: "?",
    GitStatusCode.UNKNOWN: "!",
}


class VCSPanel:
    """
    Sends the window the mindspace's uncommitted changes, as git reports them.

    The status is kept current by the shared git status poller, which runs git
    when the repository's index or HEAD changes and every ten seconds, and the
    window is sent the changed files whenever they change.  With no git
    repository, the window is told there is none.
    """

    def __init__(self, mindspace: Mindspace, file_watcher: UIFileWatcher, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Prepare the panel.

        Args:
            mindspace: The mindspace model.
            file_watcher: Watches the repository for the poller.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._send = send
        self._available = False
        self._files: list[GitFileStatus] = []
        self._running = False
        self._poller = GitStatusPoller(
            file_watcher.watch_file, file_watcher.unwatch_file, self._on_repo_changed, self._on_status_changed
        )

    def start(self) -> None:
        """Send the changes, and again whenever they change."""
        self._available = False
        self._files = []
        self._running = True
        self._send_status()
        self._poller.set_mindspace(self._mindspace.mindspace_path())

    def stop(self) -> None:
        """Stop following the repository, sending nothing more."""
        self._running = False
        self._poller.set_mindspace("")

    def _on_repo_changed(self, available: bool) -> None:
        """Note that a repository has been found or has gone."""
        self._available = available
        if not available:
            self._files = []

        self._send_status()

    def _on_status_changed(self, files: list[GitFileStatus]) -> None:
        """Send the files git now reports as changed."""
        self._files = files
        self._send_status()

    def _relative(self, path: str) -> str:
        """
        Return a path relative to the mindspace, with "/" between names.

        Git names files by their real paths, so they are taken relative to the
        mindspace's real path, however the mindspace was opened.
        """
        root = os.path.realpath(self._mindspace.mindspace_path())
        return os.path.relpath(os.path.realpath(path), root).replace(os.sep, "/")

    def _send_status(self) -> None:
        """Send whether there is a repository, and the files changed in it, while the panel is shown."""
        if not self._running:
            return

        self._send({
            "type": "vcs",
            "available": self._available,
            "files": [
                {
                    "status": STATUS_LETTERS[status.code],
                    "path": self._relative(status.path),
                    "original_path": None if status.original_path is None else self._relative(status.original_path),
                }
                for status in self._files
            ],
        })
