"""File change detection service."""

import logging
from collections.abc import Callable

from PySide6.QtCore import QObject, QTimer

from file_watcher import FileChangeTracker


class FileWatcher(QObject):
    """
    Polls files for changes and notifies registered callbacks.

    Change detection is done by a `FileChangeTracker`; this class supplies the clock,
    polling it on a Qt timer that runs only while something is being watched.

    Implements singleton pattern to provide global access to file watching state.
    """

    _instance = None
    _logger = logging.getLogger("FileWatcher")

    def __new__(cls) -> 'FileWatcher':
        """Create or return singleton instance."""
        if cls._instance is None:
            cls._instance = super(FileWatcher, cls).__new__(cls)

        return cls._instance

    def __init__(self, poll_interval: int = 1000) -> None:
        """
        Initialize the file watcher if not already initialized.

        Args:
            poll_interval: Time in milliseconds between polling cycles
        """
        if not hasattr(self, '_initialized'):
            super().__init__()
            self._poll_interval = poll_interval
            self._tracker = FileChangeTracker(on_active_changed=self._on_active_changed)
            self._timer = QTimer(self)
            self._timer.timeout.connect(self._tracker.poll)
            self._timer.setSingleShot(False)
            self._initialized = True

    def watch_file(self, file_path: str, callback: Callable[[str], None]) -> None:
        """
        Register a file for watching with a callback.

        Args:
            file_path: Absolute path to the file or directory to watch
            callback: Function to call when the file changes, receives the changed path
        """
        self._tracker.watch_file(file_path, callback)

    def unwatch_file(self, file_path: str, callback: Callable[[str], None]) -> None:
        """
        Unregister a callback for a file.

        Args:
            file_path: Path that was being watched
            callback: Callback function to remove
        """
        self._tracker.unwatch_file(file_path, callback)

    def _on_active_changed(self, active: bool) -> None:
        """
        Start the polling timer when watching begins and stop it when it ends.

        Args:
            active: True if at least one file is now being watched
        """
        if active:
            self._timer.start(self._poll_interval)
            self._logger.debug("File watcher started")
            return

        self._timer.stop()
        self._logger.debug("File watcher stopped")
