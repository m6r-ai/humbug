import logging
import os
from collections.abc import Callable

from ai_tool_setup import register_ai_tools
from context_model_setup import register_model_factories
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from mindspace.mindspace_session import MindspaceSession
from user.user_settings import UserSettings
from user.user_settings_store import UserSettingsStore


class UIBackend:
    """
    The backend the UI server serves: user settings, the open mindspace, its AI
    tools and its context models.

    It is assembled from the same shared definitions the Qt desktop uses, so the AI
    tools and context models behave the same with either frontend.
    """

    def __init__(self, home_config_path: str) -> None:
        """
        Load the user settings and prepare a session with no mindspace open.

        Args:
            home_config_path: The file holding the last and recently opened
                mindspaces, shared with the Qt desktop.
        """
        self._settings_listener: Callable[[], None] = lambda: None
        self._settings_store = UserSettingsStore(on_settings_changed=self._on_settings_changed)
        self._session = MindspaceSession(
            home_config_path=home_config_path,
            on_settings_changed=lambda: None,
            on_interactions_updated=lambda: None,
            on_usage_updated=lambda: None,
        )
        mindspace = self._session.mindspace()
        register_ai_tools(mindspace, self._settings_store.settings)
        register_model_factories(mindspace, self._session.change_poller().trigger)
        self._logger = logging.getLogger("UIBackend")

    def mindspace(self) -> Mindspace:
        """Return the mindspace model."""
        return self._session.mindspace()

    def user_settings(self) -> UserSettings:
        """Return the user's settings."""
        return self._settings_store.settings()

    def watch_settings(self, watch_file: Callable[[str, Callable[[str], None]], None], listener: Callable[[], None]) -> None:
        """
        Be told whenever the user's settings change, including when another instance changes them.

        Args:
            watch_file: The front-end's file watching function.
            listener: Called after the settings change.
        """
        self._settings_listener = listener
        self._settings_store.start_watching(watch_file)

    def update_user_settings(self, **fields: object) -> None:
        """
        Change some of the user's settings, leaving the rest as they are, even if another instance changed them.

        Raises:
            UserError: If the settings cannot be saved.
        """
        self._settings_store.update_settings_fields(**fields)

    def _on_settings_changed(self) -> None:
        """Tell the listener the settings changed."""
        self._settings_listener()

    def recent_mindspaces(self) -> list[str]:
        """Return the mindspaces opened recently, most recent first, leaving out the open one."""
        return self._session.recent_mindspaces()

    def is_mindspace(self, path: str) -> bool:
        """Return True if a folder is a mindspace."""
        return self._session.mindspace().check_mindspace(path)

    def create_mindspace(self, path: str) -> None:
        """
        Make a folder a mindspace, as the Qt desktop does when it adopts a folder that is not one.

        Raises:
            MindspaceExistsError: The folder is already a mindspace.
            MindspaceError: The mindspace could not be created.
        """
        self._session.mindspace().create_mindspace(path, [])

    def last_mindspace(self) -> str | None:
        """Return the path of the last mindspace opened by any frontend, or None."""
        return self._session.get_last_mindspace()

    def open_mindspace(self, path: str) -> None:
        """
        Open a mindspace and restore the contexts it had open.

        Must be called with the event loop running, because restoring starts
        terminals and the change poller.

        Args:
            path: Path of the mindspace to open.

        Raises:
            MindspaceAlreadyOpenError: The mindspace is open elsewhere.
            MindspaceError: The mindspace could not be opened.
        """
        self._session.open_mindspace(os.path.abspath(path))
        self._session.change_poller().start()
        mindspace = self._session.mindspace()
        try:
            state = mindspace.load_mindspace_state()

        except MindspaceError as e:
            self._logger.error("Failed to load mindspace state: %s", str(e))
            return

        if state:
            mindspace.contexts().restore_state(state)

    def close_mindspace(self, current_by_column: dict[int, str]) -> None:
        """
        Save the open contexts, then close the mindspace, as the user does to switch to another.

        Unlike shut_down, the mindspace is no longer recorded as the last one opened.

        Args:
            current_by_column: The tab the window last showed in each column.
        """
        if self._save_state(current_by_column):
            self._session.change_poller().stop()
            self._session.close_mindspace()

    def shut_down(self, current_by_column: dict[int, str]) -> None:
        """
        Save the open contexts, then close the mindspace, which releases their models.

        The mindspace stays recorded as the last one opened, as it does when the Qt
        desktop quits, so the next start reopens it.

        Args:
            current_by_column: The tab the window last showed in each column.
        """
        if self._save_state(current_by_column):
            self._session.change_poller().stop()
            self._session.shut_down()

    def _save_state(self, current_by_column: dict[int, str]) -> bool:
        """
        Save the open contexts, if a mindspace is open.

        Returns:
            True if a mindspace is open, whether or not its state could be saved.
        """
        mindspace = self._session.mindspace()
        if not mindspace.has_mindspace():
            return False

        contexts = mindspace.contexts()
        try:
            mindspace.save_mindspace_state(contexts.save_state(current_by_column=current_by_column))

        except MindspaceError as e:
            self._logger.error("Failed to save mindspace state: %s", str(e))

        return True
