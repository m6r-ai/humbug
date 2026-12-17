import logging
from collections.abc import Callable
from dataclasses import dataclass
import os


@dataclass
class FileInfo:
    """Information about a watched file."""
    mtime: float
    exists: bool
    is_dir: bool
    dir_contents: set[str] | None = None  # For directories, track contents


class FileChangeTracker:
    """
    Detects changes to registered files and notifies their callbacks.

    Uses file modification time and directory contents to detect changes.
    Designed for use with remote filesystems where inotify may not work reliably.

    Each (path, callback) registration maintains its own independent FileInfo
    baseline.  This means two watchers on the same file (e.g. an editor tab and
    a diff tab) are completely independent: re-registering one after a deliberate
    write refreshes only that watcher's baseline, leaving the other's stale so it
    still sees the change.

    The tracker does no scheduling of its own: whoever owns it calls `poll` on
    whatever clock its front-end provides, and is told through `on_active_changed`
    when there is something to poll for and when there no longer is.
    """

    _logger = logging.getLogger("FileWatcher")

    def __init__(self, on_active_changed: Callable[[bool], None]) -> None:
        """
        Initialize the file change tracker.

        Args:
            on_active_changed: Called with True when the first file is registered and
                with False when the last registration is removed.
        """
        self._on_active_changed = on_active_changed
        # Per-registration baseline: (path, callback) -> FileInfo
        self._watched_files: dict[tuple, FileInfo] = {}
        # Path -> set of callbacks, used to iterate callbacks per path
        self._callbacks: dict[str, set[Callable[[str], None]]] = {}

    def watch_file(self, file_path: str, callback: Callable[[str], None]) -> None:
        """
        Register a file for watching with a callback.

        Each registration gets its own independent FileInfo baseline snapshotted
        at the moment of registration.

        Args:
            file_path: Absolute path to the file or directory to watch
            callback: Function to call when the file changes, receives the changed path
        """
        was_active = bool(self._callbacks)
        normalized_path = os.path.abspath(file_path)

        if normalized_path not in self._callbacks:
            self._callbacks[normalized_path] = set()

        self._callbacks[normalized_path].add(callback)

        try:
            self._watched_files[(normalized_path, callback)] = self._get_file_info(normalized_path)
            self._logger.debug("Started watching file: %s", normalized_path)

        except OSError as e:
            self._logger.warning("Failed to get initial info for %s: %s", normalized_path, str(e))
            self._watched_files[(normalized_path, callback)] = FileInfo(
                mtime=0.0,
                exists=False,
                is_dir=False
            )

        if not was_active:
            self._on_active_changed(True)

    def unwatch_file(self, file_path: str, callback: Callable[[str], None]) -> None:
        """
        Unregister a callback for a file.

        Args:
            file_path: Path that was being watched
            callback: Callback function to remove
        """
        was_active = bool(self._callbacks)
        normalized_path = os.path.abspath(file_path)

        self._watched_files.pop((normalized_path, callback), None)

        if normalized_path in self._callbacks:
            self._callbacks[normalized_path].discard(callback)

            if not self._callbacks[normalized_path]:
                del self._callbacks[normalized_path]
                self._logger.debug("Stopped watching file: %s", normalized_path)

        if was_active and not self._callbacks:
            self._on_active_changed(False)

    def _get_file_info(self, file_path: str) -> FileInfo:
        """
        Get current information about a file or directory.

        Args:
            file_path: Path to examine

        Returns:
            FileInfo object with current state

        Raises:
            OSError: If file cannot be accessed
        """
        if not os.path.exists(file_path):
            return FileInfo(mtime=0.0, exists=False, is_dir=False)

        stat_info = os.stat(file_path)
        is_dir = os.path.isdir(file_path)

        dir_contents = None
        if is_dir:
            try:
                dir_contents = set(os.listdir(file_path))

            except OSError as e:
                self._logger.warning("Failed to list directory contents for %s: %s", file_path, str(e))
                dir_contents = set()

        return FileInfo(
            mtime=stat_info.st_mtime,
            exists=True,
            is_dir=is_dir,
            dir_contents=dir_contents
        )

    def poll(self) -> None:
        """Check all watched files for changes."""
        try:
            # Stat each unique path once, then compare against each registration's
            # individual baseline.
            unique_paths = list(self._callbacks.keys())
            current_infos: dict[str, FileInfo] = {}

            for file_path in unique_paths:
                try:
                    current_infos[file_path] = self._get_file_info(file_path)

                except OSError as e:
                    self._logger.warning("Error checking file %s: %s", file_path, str(e))

            # Iterate over a snapshot of registrations to avoid mutation issues.
            for (file_path, callback), old_info in list(self._watched_files.items()):
                try:
                    current_info = current_infos.get(file_path)
                    if current_info is None:
                        continue

                    # Skip if this registration was removed during iteration.
                    if (file_path, callback) not in self._watched_files:
                        continue

                    changed = False

                    if current_info.exists != old_info.exists:
                        changed = True
                        if current_info.exists:
                            self._logger.debug("File appeared: %s", file_path)

                        else:
                            self._logger.debug("File disappeared: %s", file_path)

                    elif current_info.exists and current_info.mtime != old_info.mtime:
                        changed = True
                        self._logger.debug("File modified: %s", file_path)

                    elif (current_info.exists and current_info.is_dir and
                          current_info.dir_contents != old_info.dir_contents):
                        changed = True
                        self._logger.debug("Directory contents changed: %s", file_path)

                    if changed:
                        self._watched_files[(file_path, callback)] = current_info

                        try:
                            callback(file_path)

                        except Exception as e:
                            self._logger.error(
                                "Error in file change callback for %s: %s", file_path, str(e), exc_info=True
                            )

                except Exception as e:
                    self._logger.error(
                        "Unexpected error checking file %s: %s", file_path, str(e), exc_info=True
                    )

        except Exception as e:
            self._logger.error("Error in file polling: %s", str(e), exc_info=True)
