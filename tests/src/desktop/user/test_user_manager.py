"""Tests for the Qt-facing UserManager."""

import os

import pytest

from user.user_settings import UserSettings

from desktop.user.user_manager import UserManager


@pytest.fixture
def user_manager(tmp_path, monkeypatch):
    """A UserManager instance isolated to a temporary home directory."""
    monkeypatch.setattr(UserManager, "_instance", None)
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.delenv("ANTHROPIC_API_KEY", raising=False)

    manager = UserManager()
    yield manager

    monkeypatch.setattr(UserManager, "_instance", None)


class TestSettingsChangedSignal:
    def test_emits_when_a_field_is_updated(self, user_manager):
        received = []
        user_manager.settings_changed.connect(lambda: received.append(True))

        user_manager.update_settings_fields(check_for_updates=False)

        assert received == [True]
        assert user_manager.settings().check_for_updates is False

    def test_emits_when_the_settings_are_replaced(self, user_manager):
        received = []
        user_manager.settings_changed.connect(lambda: received.append(True))

        replacement = UserSettings.create_default()
        replacement.check_for_updates = False
        user_manager.update_settings(replacement)

        assert received == [True]
        assert user_manager.settings().check_for_updates is False


class TestSettingsFileChange:
    def test_a_newer_revision_on_disk_is_loaded_and_signalled(self, user_manager):
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")
        on_disk = UserSettings.load(settings_path)
        on_disk.check_for_updates = False
        on_disk.save(settings_path)

        received = []
        user_manager.settings_changed.connect(lambda: received.append(True))

        user_manager._on_settings_file_changed(settings_path)  # pylint: disable=protected-access

        assert received == [True]
        assert user_manager.settings().check_for_updates is False

    def test_an_unchanged_file_is_not_signalled(self, user_manager):
        received = []
        user_manager.settings_changed.connect(lambda: received.append(True))

        user_manager._on_settings_file_changed(  # pylint: disable=protected-access
            os.path.expanduser("~/.humbug/user-settings.json")
        )

        assert received == []
