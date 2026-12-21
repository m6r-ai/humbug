import os
from typing import Any

from PySide6.QtCore import QObject, Signal

from mindspace.mindspace import Mindspace
from mindspace.mindspace_change_poller import MindspaceChangePoller
from mindspace.mindspace_log_level import MindspaceLogLevel
from mindspace.mindspace_message import MindspaceMessage
from mindspace.mindspace_interactions import MindspaceInteractions
from mindspace.mindspace_session import MindspaceSession
from mindspace.mindspace_settings import MindspaceSettings

from desktop.mindspace.mindspace_directory_tracker import MindspaceDirectoryTracker


class MindspaceManager(QObject):
    """
    Qt-facing singleton that owns the process's MindspaceSession.

    Wraps the session with Qt signals and adds the one UI-only concern that does
    not belong in it: directory tracking (last-used file dialog paths).

    All mindspace logic lives in Mindspace and MindspaceSession.  This class only
    adds the Qt observer machinery and the UI-specific state.
    """

    settings_changed = Signal()
    interactions_updated = Signal()
    usage_updated = Signal()

    MINDSPACE_DIR = Mindspace.MINDSPACE_DIR

    _instance = None

    def __new__(cls) -> 'MindspaceManager':
        """Create or return singleton instance."""
        if cls._instance is None:
            cls._instance = super().__new__(cls)

        return cls._instance

    def __init__(self) -> None:
        """Initialise if not already done."""
        if not hasattr(self, '_initialized'):
            super().__init__()
            self._session = MindspaceSession(
                home_config_path=os.path.expanduser("~/.humbug/mindspace.json"),
                on_settings_changed=self.settings_changed.emit,
                on_interactions_updated=self.interactions_updated.emit,
                on_usage_updated=self.usage_updated.emit,
            )
            self._mindspace = self._session.mindspace()
            self._directory_tracker = MindspaceDirectoryTracker()
            self._initialized = True

    def mindspace(self) -> Mindspace:
        """Return the underlying Mindspace model for direct access."""
        return self._mindspace

    def change_poller(self) -> MindspaceChangePoller:
        """Return the poller that checkpoints the open mindspace's tree."""
        return self._session.change_poller()

    def mindspace_path(self) -> str:
        """Return the absolute path to the open mindspace, or empty string."""
        return self._mindspace.mindspace_path()

    def has_mindspace(self) -> bool:
        """Return True if a mindspace is currently open."""
        return self._mindspace.has_mindspace()

    def settings(self) -> MindspaceSettings | None:
        """Return current mindspace settings, or None if no mindspace is open."""
        return self._mindspace.settings()

    def check_mindspace(self, path: str) -> bool:
        """Return True if a mindspace exists at path."""
        return self._mindspace.check_mindspace(path)

    def create_mindspace(self, path: str, folders: list) -> None:
        """Create a new mindspace at path with the given subdirectories."""
        self._mindspace.create_mindspace(path, folders)

    def open_mindspace(self, path: str) -> None:
        """
        Open an existing mindspace and load its state.

        Args:
            path: Path of the mindspace to open.

        Raises:
            MindspaceAlreadyOpenError: The mindspace is open elsewhere.
            MindspaceError: The mindspace could not be opened.
        """
        self._session.open_mindspace(path)
        self._directory_tracker.load_tracking(path)

    def close_mindspace(self) -> None:
        """Close the current mindspace and persist directory tracking."""
        if self._mindspace.has_mindspace():
            self._directory_tracker.save_tracking(self._mindspace.mindspace_path())

        self._session.close_mindspace()
        self._directory_tracker.clear_tracking()

    def update_settings(self, new_settings: MindspaceSettings) -> None:
        """Persist and apply updated mindspace settings."""
        self._mindspace.update_settings(new_settings)

    def get_last_mindspace(self) -> str | None:
        """Return the path of the last opened mindspace, or None."""
        return self._session.get_last_mindspace()

    def recent_mindspaces(self) -> list[str]:
        """Return recently used mindspace paths, most-recent first, excluding the open one."""
        return self._session.recent_mindspaces()

    def can_pin_path(self, abs_path: str) -> bool:
        """Return True if the given absolute path is allowed to be pinned."""
        return self._mindspace.can_pin_path(abs_path)

    def is_path_pinned(self, abs_path: str) -> bool:
        """Return True if the given absolute path is pinned."""
        return self._mindspace.is_path_pinned(abs_path)

    def is_effectively_pinned(self, abs_path: str) -> bool:
        """Return True if the given absolute path is pinned directly or via an ancestor folder."""
        return self._mindspace.is_effectively_pinned(abs_path)

    def folder_has_pinned_content(self, folder_abs_path: str) -> bool:
        """Return True if the folder is pinned, or has any pinned conversation inside it."""
        return self._mindspace.folder_has_pinned_content(folder_abs_path)

    def set_path_pinned(self, abs_path: str, pinned: bool) -> None:
        """Pin or unpin an absolute path, persisting the change."""
        self._mindspace.set_path_pinned(abs_path, pinned)

    def migrate_pinned_path(self, old_abs_path: str, new_abs_path: str) -> None:
        """Update pinned entries after a path is renamed or moved."""
        self._mindspace.migrate_pinned_path(old_abs_path, new_abs_path)

    def unpin_path_tree(self, abs_path: str) -> None:
        """Remove pinned entries for a path and anything nested under it."""
        self._mindspace.unpin_path_tree(abs_path)

    def pinned_root_paths(self) -> list[str]:
        """Return absolute paths for pinned entries to lift into the Pinned section."""
        return self._mindspace.pinned_root_paths()

    def get_absolute_path(self, path: str) -> str:
        """Convert a mindspace-relative path to an absolute path."""
        return self._mindspace.get_absolute_path(path)

    def get_relative_path(self, path: str) -> str:
        """Convert an absolute path to a mindspace-relative path if possible."""
        return self._mindspace.get_relative_path(path)

    def get_mindspace_relative_path(self, path: str) -> str | None:
        """Convert an absolute path to a mindspace-relative path, or None if outside."""
        return self._mindspace.get_mindspace_relative_path(path)

    def ensure_mindspace_dir(self, dir_path: str) -> str:
        """Ensure a directory exists within the mindspace, creating it if needed."""
        return self._mindspace.ensure_mindspace_dir(dir_path)

    def add_interaction(
        self,
        level: MindspaceLogLevel,
        content: str,
        context: dict[str, str] | None = None
    ) -> MindspaceMessage:
        """Append a message to the interaction log and persist it."""
        return self._mindspace.add_interaction(level, content, context=context)

    def conversation_log_context(self, requester: Any) -> dict[str, str] | None:
        """Return log context that attributes an interaction to the requester's conversation."""
        return self._mindspace.conversation_log_context(requester)

    def interactions(self) -> MindspaceInteractions:
        """Return the interaction log store for sequence-addressed reads."""
        return self._mindspace.interactions()

    def save_mindspace_state(self, state: dict) -> None:
        """Persist session state (open tabs, layout) to disk."""
        self._mindspace.save_mindspace_state(state)

    def load_mindspace_state(self) -> dict:
        """Load session state from disk."""
        return self._mindspace.load_mindspace_state()

    def file_dialog_directory(self) -> str:
        """Return the last directory used in a file dialog."""
        return self._directory_tracker.file_dialog_directory()

    def update_file_dialog_directory(self, path: str) -> None:
        """Update and persist the last used file dialog directory."""
        if self._mindspace.has_mindspace():
            self._directory_tracker.update_file_dialog_directory(path)
            self._directory_tracker.save_tracking(self._mindspace.mindspace_path())

    def conversations_directory(self) -> str:
        """Return the last directory used when opening or saving conversations."""
        return self._directory_tracker.conversations_directory()

    def update_conversations_directory(self, path: str) -> None:
        """Update and persist the last used conversations directory."""
        if self._mindspace.has_mindspace():
            self._directory_tracker.update_conversations_directory(path)
            self._directory_tracker.save_tracking(self._mindspace.mindspace_path())
