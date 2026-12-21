"""Background poller for VCS (git) working-tree status."""

from PySide6.QtCore import QObject, Signal

from git.git_status_poller import GitStatusPoller

from desktop.file_watcher.file_watcher import FileWatcher


class MindspaceVCSPoller(QObject):
    """
    Singleton that tracks git repository state for the open mindspace.

    Emits repo_state_changed when a repository appears or disappears, and
    status_changed whenever the set of modified files changes.  The polling is done
    by a `GitStatusPoller`, which this class connects to the desktop `FileWatcher`.
    """

    repo_state_changed = Signal(bool)               # True = repo found, False = no repo
    status_changed = Signal(list)                   # list[GitFileStatus]

    _instance = None

    def __new__(cls) -> 'MindspaceVCSPoller':
        """Create or return singleton instance."""
        if cls._instance is None:
            cls._instance = super().__new__(cls)

        return cls._instance

    def __init__(self) -> None:
        """Initialise the poller if not already done."""
        if hasattr(self, '_initialized'):
            return

        super().__init__()
        self._initialized = True

        file_watcher = FileWatcher()
        self._poller = GitStatusPoller(
            watch_file=file_watcher.watch_file,
            unwatch_file=file_watcher.unwatch_file,
            on_repo_state_changed=self.repo_state_changed.emit,
            on_status_changed=self.status_changed.emit,
        )

    def set_mindspace(self, path: str) -> None:
        """
        Set the mindspace root to monitor.

        Args:
            path: Absolute path to the mindspace root, or empty string to stop.
        """
        self._poller.set_mindspace(path)

    def has_repo(self) -> bool:
        """Return True if a git repository is currently detected for the mindspace."""
        return self._poller.has_repo()

    def has_vcs_changes(self, path: str) -> bool:
        """
        Return whether the given path has VCS changes in the last poll.

        Args:
            path: Absolute path to the file to check.

        Returns:
            True if the file appears in the current VCS status, False otherwise.
        """
        return self._poller.has_vcs_changes(path)
