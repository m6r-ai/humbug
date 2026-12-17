"""
Tests for MainWindow mindspace opening and the instance registry.

These drive the real MainWindow methods against a lightweight host that supplies
only the collaborators the methods touch, so the ordering of the registry update
relative to the fallible UI restoration steps can be asserted without building
the whole application window.
"""

import logging
import os
import tempfile

import pytest
from PySide6.QtWidgets import QDialog, QWidget

from user.instance_registry import InstanceRegistry

from desktop.language.en.en_strings import get_english_strings
from desktop.language.language_strings import LanguageStrings
from desktop.main_window import MainWindow
from desktop.message_box import MessageBoxButton, MessageBoxType
from mindspace.mindspace_error import MindspaceError, MindspaceExistsError


class FakeChangePoller:
    """Stands in for the mindspace change poller, recording whether it is running."""

    def __init__(self) -> None:
        self.running = False

    def start(self) -> None:
        self.running = True

    def stop(self) -> None:
        self.running = False


class FakeMindspaceManager:
    """Stands in for MindspaceManager, recording calls and raising on demand."""

    def __init__(self, mindspace_path: str = "", last_mindspace: str | None = None) -> None:
        self._mindspace_path = mindspace_path
        self._last_mindspace = last_mindspace
        self.open_error: Exception | None = None
        self.is_mindspace = True
        self.create_error: Exception | None = None
        self.created: list[tuple[str, list[str]]] = []
        self.poller = FakeChangePoller()

    def change_poller(self) -> FakeChangePoller:
        return self.poller

    def get_last_mindspace(self) -> str | None:
        return self._last_mindspace

    def mindspace_path(self) -> str:
        return self._mindspace_path

    def has_mindspace(self) -> bool:
        return bool(self._mindspace_path)

    def check_mindspace(self, path: str) -> bool:
        return self.is_mindspace

    def create_mindspace(self, path: str, folders: list[str]) -> None:
        if self.create_error is not None:
            raise self.create_error

        self.created.append((path, folders))
        self.is_mindspace = True

    def open_mindspace(self, path: str) -> None:
        if self.open_error is not None:
            raise self.open_error

        self._mindspace_path = path

    def close_mindspace(self) -> None:
        self._mindspace_path = ""


class FakeLanguageManager:
    """Stands in for LanguageManager, serving the real English strings."""

    def strings(self) -> LanguageStrings:
        return get_english_strings()


class FakeSidebarManager:
    """Stands in for SidebarManager, recording the mindspace paths it is given."""

    def __init__(self) -> None:
        self.paths: list[str] = []

    def set_mindspace(self, path: str) -> None:
        self.paths.append(path)


class FakeTimer:
    """Stands in for the menu timer, which the folder choosers pause around their dialogs."""

    def stop(self) -> None:
        pass

    def start(self) -> None:
        pass


class FakeHost:
    """A minimal stand-in for MainWindow carrying just the collaborators used."""

    def __init__(
        self,
        mindspace_manager: FakeMindspaceManager,
        sidebar_manager: FakeSidebarManager,
        instance_registry: InstanceRegistry,
    ) -> None:
        self._mindspace_manager = mindspace_manager
        self._sidebar_manager = sidebar_manager
        self._instance_registry = instance_registry
        self._language_manager = FakeLanguageManager()
        self._logger = logging.getLogger("test_main_window")
        self._initial_mindspace_path: str | None = None
        self._restore_state_error: Exception | None = None
        self.restored_state = False
        self.tabs_can_close = True
        self.closed_tabs = False
        self.saved_state = False
        self.already_open_shown: list[object] = []
        self._menu_timer = FakeTimer()

    def _confirm_mindspace_initialization(self, path: str) -> bool:
        return MainWindow._confirm_mindspace_initialization(self, path)  # pylint: disable=protected-access

    def _create_mindspace_at(self, path: str, folders: list[str]) -> bool:
        return MainWindow._create_mindspace_at(self, path, folders)  # pylint: disable=protected-access

    def _spawn_mindspace_window(self, mindspace_path: str) -> None:
        MainWindow._spawn_mindspace_window(self, mindspace_path)  # pylint: disable=protected-access

    def _open_mindspace_path(self, path: str) -> None:
        MainWindow._open_mindspace_path(self, path)  # pylint: disable=protected-access

    def _show_already_open_message(self, existing: object) -> None:
        self.already_open_shown.append(existing)

    def _update_instance_registry(self) -> None:
        MainWindow._update_instance_registry(self)  # pylint: disable=protected-access

    def _restore_mindspace_state(self) -> None:
        if self._restore_state_error is not None:
            raise self._restore_state_error

        self.restored_state = True

    def _restore_prompt_marker_setting(self) -> None:
        pass

    def _save_mindspace_state(self) -> None:
        self.saved_state = True

    def _close_all_tabs(self) -> bool:
        self.closed_tabs = True
        return self.tabs_can_close


@pytest.fixture
def registry(tmp_path):
    """An instance registry backed by a temporary humbug directory."""
    return InstanceRegistry(str(tmp_path))


@pytest.fixture
def host(registry):
    """A fake host wired to a fresh mindspace manager, sidebar manager and registry."""
    mindspace_manager = FakeMindspaceManager()
    sidebar_manager = FakeSidebarManager()
    return FakeHost(mindspace_manager, sidebar_manager, registry)


def registered_path(registry: InstanceRegistry) -> str:
    """Return the mindspace path this process has registered, or empty if none."""
    path = registry._record_path(os.getpid())  # pylint: disable=protected-access
    if not os.path.exists(path):
        return ""

    record = registry._read_record(path)  # pylint: disable=protected-access
    assert record is not None
    return record.mindspace_path


class TestRestoreLastMindspaceRegistersTheOpenMindspace:
    def test_registers_the_mindspace_it_opens(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            host._initial_mindspace_path = mindspace_path  # pylint: disable=protected-access

            MainWindow._restore_last_mindspace(host)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == mindspace_path  # pylint: disable=protected-access

    def test_registers_even_when_state_restoration_fails(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            host._initial_mindspace_path = mindspace_path  # pylint: disable=protected-access
            host._restore_state_error = MindspaceError("state restoration failed")  # pylint: disable=protected-access

            MainWindow._restore_last_mindspace(host)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == mindspace_path  # pylint: disable=protected-access

    def test_registers_nothing_when_the_mindspace_fails_to_open(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            host._initial_mindspace_path = mindspace_path  # pylint: disable=protected-access
            host._mindspace_manager.open_error = MindspaceError("cannot open")  # pylint: disable=protected-access

            MainWindow._restore_last_mindspace(host)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access


class TestOpenMindspacePathRegistersTheOpenMindspace:
    def test_registers_the_mindspace_it_opens(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            MainWindow._open_mindspace_path(host, mindspace_path)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == mindspace_path  # pylint: disable=protected-access

    def test_registers_even_when_state_restoration_fails(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            host._restore_state_error = MindspaceError("state restoration failed")  # pylint: disable=protected-access

            with pytest.raises(MindspaceError):
                MainWindow._open_mindspace_path(host, mindspace_path)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == mindspace_path  # pylint: disable=protected-access

    def test_starts_checkpointing_the_mindspace_it_opens(self, host):
        with tempfile.TemporaryDirectory() as mindspace_path:
            MainWindow._open_mindspace_path(host, mindspace_path)  # pylint: disable=protected-access

            assert host._mindspace_manager.poller.running  # pylint: disable=protected-access


class FakeMessageBox:
    """Records the message boxes shown and answers them with a canned button."""

    def __init__(self, answer: MessageBoxButton = MessageBoxButton.YES) -> None:
        self.answer = answer
        self.shown: list[tuple[MessageBoxType, str]] = []
        self.buttons: list[list[MessageBoxButton] | None] = []

    def show_message(
        self,
        parent: QWidget | None,  # pylint: disable=unused-argument
        msg_type: MessageBoxType,
        title: str,  # pylint: disable=unused-argument
        text: str,
        buttons: list[MessageBoxButton] | None = None,
        destructive: bool = False,  # pylint: disable=unused-argument
    ) -> MessageBoxButton:
        """Match MessageBox.show_message, recording the call instead of showing a dialog."""
        self.shown.append((msg_type, text))
        self.buttons.append(buttons)
        return self.answer


@pytest.fixture
def message_box(monkeypatch):
    """
    Replace MessageBox.show_message so dialogs are recorded rather than shown.

    The class attribute is replaced with the fake's bound method, which takes the
    place of the real classmethod: MainWindow's ``MessageBox.show_message(self, ...)`` then reaches
    ``FakeMessageBox.show_message`` with the window as ``parent``, exactly as the real
    call would.
    """
    fake = FakeMessageBox()
    monkeypatch.setattr("desktop.main_window.MessageBox.show_message", fake.show_message)
    return fake


class TestInitializingAFolderThatIsNotAMindspace:
    def test_the_user_is_asked_before_anything_is_created(self, host, message_box):
        message_box.answer = MessageBoxButton.NO
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == []  # pylint: disable=protected-access
            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access
            assert host._sidebar_manager.paths == []  # pylint: disable=protected-access

        assert [msg_type for msg_type, _ in message_box.shown] == [MessageBoxType.QUESTION]

    def test_the_question_offers_only_yes_and_no(self, host, message_box):
        """A title-bar close reports OK, so OK must never be one of the choices."""
        message_box.answer = MessageBoxButton.NO
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

        assert message_box.buttons == [[MessageBoxButton.YES, MessageBoxButton.NO]]

    def test_closing_the_dialog_creates_nothing(self, host, message_box):
        """A dialog closed from its title bar reports OK, which must not count as a yes."""
        message_box.answer = MessageBoxButton.OK
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == []  # pylint: disable=protected-access

    def test_declining_leaves_the_open_mindspace_alone(self, host, message_box):
        """The question comes before the switch-out, so saying no costs the user nothing."""
        message_box.answer = MessageBoxButton.NO
        host._mindspace_manager = FakeMindspaceManager("/existing/mindspace")  # pylint: disable=protected-access
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

        assert host._mindspace_manager.mindspace_path() == "/existing/mindspace"  # pylint: disable=protected-access
        assert host.saved_state is False
        assert host.closed_tabs is False


    def test_accepting_creates_the_mindspace_and_opens_it(self, host, message_box):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == [(path, [])]  # pylint: disable=protected-access
            assert registered_path(host._instance_registry) == path  # pylint: disable=protected-access

    def test_nothing_is_created_when_a_tab_refuses_to_close(self, host, message_box):
        """A mindspace left on disk that was never opened would be a stray directory."""
        host.tabs_can_close = False
        host._mindspace_manager = FakeMindspaceManager("/existing/mindspace")  # pylint: disable=protected-access
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == []  # pylint: disable=protected-access
            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access

    def test_a_creation_failure_is_reported_and_stops_the_open(self, host, message_box):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        host._mindspace_manager.create_error = MindspaceError("disk full")  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access

        assert [msg_type for msg_type, _ in message_box.shown] == [
            MessageBoxType.QUESTION, MessageBoxType.CRITICAL
        ]
        assert "disk full" in message_box.shown[-1][1]

    def test_creating_reports_a_mindspace_that_appeared_after_the_check(self, host, message_box):
        """Another process can win the race between the check and the create."""
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        host._mindspace_manager.create_error = MindspaceExistsError("already there")  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            assert MainWindow._create_mindspace_at(host, path, []) is False  # pylint: disable=protected-access

        assert [msg_type for msg_type, _ in message_box.shown] == [MessageBoxType.CRITICAL]

    def test_an_existing_mindspace_is_opened_without_asking(self, host, message_box):
        with tempfile.TemporaryDirectory() as path:
            MainWindow._open_mindspace_path(host, path)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == []  # pylint: disable=protected-access
            assert registered_path(host._instance_registry) == path  # pylint: disable=protected-access

        assert message_box.shown == []


class FakeLaunchContext:
    """Stands in for LaunchContext, recording the windows it is asked to start."""

    def __init__(self) -> None:
        self.spawned: list[str] = []
        self.spawn_error: OSError | None = None

    def spawn(self, mindspace_path: str) -> None:
        if self.spawn_error is not None:
            raise self.spawn_error

        self.spawned.append(mindspace_path)


@pytest.fixture
def launch_context(monkeypatch):
    """Replace LaunchContext.current so no real process is started."""
    fake = FakeLaunchContext()
    monkeypatch.setattr("desktop.main_window.LaunchContext.current", lambda: fake)
    return fake


def choose_folder(monkeypatch, path: str) -> None:
    """Make the folder chooser return path rather than showing a dialog."""
    monkeypatch.setattr(
        "desktop.main_window.QFileDialog.getExistingDirectory", lambda *args, **kwargs: path
    )


class TestInitializingAFolderForANewWindow:
    def test_declining_creates_nothing_and_starts_no_window(self, host, message_box, launch_context, monkeypatch):
        message_box.answer = MessageBoxButton.NO
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

        assert host._mindspace_manager.created == []  # pylint: disable=protected-access
        assert launch_context.spawned == []

    def test_accepting_creates_the_mindspace_and_opens_a_window_on_it(
        self, host, message_box, launch_context, monkeypatch
    ):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == [(path, [])]  # pylint: disable=protected-access
            assert launch_context.spawned == [path]

    def test_a_window_that_fails_to_start_is_reported(self, host, message_box, launch_context, monkeypatch):
        """The mindspace stays created, so the user can still open it from here."""
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        launch_context.spawn_error = OSError("no such executable")

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == [(path, [])]  # pylint: disable=protected-access

        assert [msg_type for msg_type, _ in message_box.shown] == [
            MessageBoxType.QUESTION, MessageBoxType.CRITICAL
        ]
        assert "no such executable" in message_box.shown[-1][1]

    def test_a_creation_failure_starts_no_window(self, host, message_box, launch_context, monkeypatch):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        host._mindspace_manager.create_error = MindspaceError("disk full")  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

        assert launch_context.spawned == []
        assert message_box.shown[-1][0] == MessageBoxType.CRITICAL

    def test_the_mindspace_open_here_is_reported_without_asking(
        self, host, message_box, launch_context, monkeypatch
    ):
        """A deleted .humbug/ under the open mindspace must not be recreated just to say so."""
        with tempfile.TemporaryDirectory() as path:
            host._mindspace_manager = FakeMindspaceManager(path)  # pylint: disable=protected-access
            host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

        assert host._mindspace_manager.created == []  # pylint: disable=protected-access
        assert launch_context.spawned == []
        assert [msg_type for msg_type, _ in message_box.shown] == [MessageBoxType.INFORMATION]

    def test_a_mindspace_open_in_another_window_is_reported_without_asking(
        self, host, message_box, launch_context, monkeypatch
    ):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        other_window = object()
        monkeypatch.setattr(host._instance_registry, "find_live_instance", lambda path: other_window)  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_choose_mindspace_folder_for_new_window(host)  # pylint: disable=protected-access

        assert host._mindspace_manager.created == []  # pylint: disable=protected-access
        assert launch_context.spawned == []
        assert host.already_open_shown == [other_window]
        assert message_box.shown == []


class FakeFoldersDialog:
    """Stands in for MindspaceFoldersDialog, accepting with a fixed choice of folders."""

    def __init__(self, path: str, parent: QWidget | None) -> None:  # pylint: disable=unused-argument
        pass

    def exec(self) -> QDialog.DialogCode:
        return QDialog.DialogCode.Accepted

    def get_selected_folders(self) -> list[str]:
        return ["src"]


class TestNewMindspace:
    @pytest.fixture(autouse=True)
    def folders_dialog(self, monkeypatch):
        """Replace the folders dialog so no window is shown."""
        monkeypatch.setattr("desktop.main_window.MindspaceFoldersDialog", FakeFoldersDialog)

    def test_creates_the_mindspace_with_the_chosen_folders_and_opens_it(self, host, message_box, monkeypatch):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_new_mindspace(host)  # pylint: disable=protected-access

            assert host._mindspace_manager.created == [(path, ["src"])]  # pylint: disable=protected-access
            assert registered_path(host._instance_registry) == path  # pylint: disable=protected-access

        assert message_box.shown == []

    def test_a_folder_that_is_already_a_mindspace_is_refused(self, host, message_box, monkeypatch):
        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_new_mindspace(host)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access

        assert host._mindspace_manager.created == []  # pylint: disable=protected-access
        assert [msg_type for msg_type, _ in message_box.shown] == [MessageBoxType.CRITICAL]

    def test_a_creation_failure_is_reported_and_nothing_is_opened(self, host, message_box, monkeypatch):
        host._mindspace_manager.is_mindspace = False  # pylint: disable=protected-access
        host._mindspace_manager.create_error = MindspaceError("disk full")  # pylint: disable=protected-access

        with tempfile.TemporaryDirectory() as path:
            choose_folder(monkeypatch, path)
            MainWindow._on_new_mindspace(host)  # pylint: disable=protected-access

            assert registered_path(host._instance_registry) == ""  # pylint: disable=protected-access

        assert "disk full" in message_box.shown[-1][1]
