import asyncio
from collections.abc import Callable

from file_watcher import FileChangeTracker


class UIFileWatcher:
    """
    Polls watched files on the asyncio event loop, once a second while anything is watched.

    The front-end-agnostic tracker decides what has changed; this only gives it a
    clock, as the Qt desktop's FileWatcher does with a Qt timer.
    """

    POLL_INTERVAL_SECONDS = 1.0

    def __init__(self) -> None:
        """Prepare a watcher with nothing watched."""
        self._tracker = FileChangeTracker(self._on_active_changed)
        self._timer: asyncio.TimerHandle | None = None
        self._active = False

    def watch_file(self, path: str, callback: Callable[[str], None]) -> None:
        """
        Call callback with the path whenever the file or directory at path changes.

        Args:
            path: The path to watch.
            callback: Called with the path when it changes.
        """
        self._tracker.watch_file(path, callback)

    def unwatch_file(self, path: str, callback: Callable[[str], None]) -> None:
        """
        Stop calling callback for changes to path.

        Args:
            path: The watched path.
            callback: The callback it was watched with.
        """
        self._tracker.unwatch_file(path, callback)

    def _on_active_changed(self, active: bool) -> None:
        """Start polling when the first path is watched, and stop when the last one is not."""
        self._active = active
        if active:
            self._schedule()
            return

        if self._timer is not None:
            self._timer.cancel()
            self._timer = None

    def _schedule(self) -> None:
        """Arrange the next poll."""
        self._timer = asyncio.get_running_loop().call_later(self.POLL_INTERVAL_SECONDS, self._poll)

    def _poll(self) -> None:
        """Check the watched paths, then arrange the next poll if anything is still watched."""
        self._timer = None
        self._tracker.poll()
        if self._timer is None and self._active:
            self._schedule()
