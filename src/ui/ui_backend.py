import logging
import os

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
        self._settings_store = UserSettingsStore(on_settings_changed=lambda: None)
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

    def shut_down(self, current_by_column: dict[int, str]) -> None:
        """
        Save the open contexts, then close the mindspace, which releases their models.

        The mindspace stays recorded as the last one opened, as it does when the Qt
        desktop quits, so the next start reopens it.

        Args:
            current_by_column: The tab the window last showed in each column.
        """
        mindspace = self._session.mindspace()
        if not mindspace.has_mindspace():
            return

        contexts = mindspace.contexts()
        try:
            mindspace.save_mindspace_state(contexts.save_state(current_by_column=current_by_column))

        except MindspaceError as e:
            self._logger.error("Failed to save mindspace state: %s", str(e))

        self._session.change_poller().stop()
        self._session.shut_down()
