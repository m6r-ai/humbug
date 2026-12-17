"""
Manages Humbug application user settings, primarily API keys.
"""

import logging

from PySide6.QtCore import QObject, Signal

from user.user_settings import UserSettings
from user.user_settings_store import UserSettingsStore

from desktop.file_watcher.file_watcher import FileWatcher


class UserManager(QObject):
    """
    Qt-facing access to Humbug's user settings.

    Implements singleton pattern for global access to user settings.  The settings
    themselves are owned by a `UserSettingsStore`; this class exposes its changes as a
    Qt signal and watches the shared settings file for changes by other instances.
    """

    # Signal emitted when user settings change
    settings_changed = Signal()

    _instance = None
    _logger = logging.getLogger("UserManager")

    def __new__(cls) -> 'UserManager':
        """Create or return singleton instance."""
        if cls._instance is None:
            cls._instance = super(UserManager, cls).__new__(cls)

        return cls._instance

    def __init__(self) -> None:
        """Initialize user manager if not already initialized."""
        if not hasattr(self, '_initialized'):
            super().__init__()
            self._store = UserSettingsStore(on_settings_changed=self.settings_changed.emit)
            self._watching = False
            self._initialized = True

    def update_settings(self, new_settings: UserSettings) -> None:
        """
        Replace all user settings, save to file, and refresh AI backends.

        Args:
            new_settings: UserSettings object with the full set of desired settings

        Raises:
            UserError: If settings cannot be saved
        """
        self._store.update_settings(new_settings)

    def update_settings_fields(self, **fields: object) -> None:
        """
        Update individual user settings fields, save to file, and refresh AI backends.

        Args:
            **fields: Field names to new values

        Raises:
            UserError: If a field name is unknown or settings cannot be saved
        """
        self._store.update_settings_fields(**fields)

    def start_watching(self) -> None:
        """
        Watch the shared settings file for changes made by other Humbug instances.

        The file is the single source of truth for global settings, shared by every
        instance.  Watching it is how a change made in one instance reaches the others
        without an IPC channel.
        """
        if self._watching:
            return

        # FileWatcher is a singleton whose poll interval is fixed at first construction,
        # so the interval is not specified here: other components construct it with the
        # default, and that default is well inside the agreed latency budget.
        watcher = FileWatcher()
        watcher.watch_file(self._store.settings_path(), self._on_settings_file_changed)
        self._watching = True
        self._logger.info("Watching user settings file for external changes")

    def _on_settings_file_changed(self, _path: str) -> None:
        """
        Handle a detected change to the shared settings file.

        The change may be this instance's own write, so the on-disk revision is
        compared against the in-memory one and the reload is skipped when they match.
        """
        try:
            self._store.reload_if_changed()

        except Exception:  # pylint: disable=broad-except
            self._logger.exception("Failed to reload user settings after external change")

    def settings(self) -> UserSettings:
        """
        Get the current user settings.

        Returns:
            The current UserSettings object
        """
        return self._store.settings()
