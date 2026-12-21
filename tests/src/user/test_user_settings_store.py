"""Tests for the UserSettingsStore settings mutation and reload behaviour."""

import json
import os

import pytest

from user.user_settings import UserSettings
from user.user_settings_store import UserError, UserSettingsStore


@pytest.fixture
def notifications():
    """Records each settings-changed notification."""
    return []


@pytest.fixture
def store(tmp_path, monkeypatch, notifications):
    """A UserSettingsStore isolated to a temporary home directory."""
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.delenv("ANTHROPIC_API_KEY", raising=False)

    return UserSettingsStore(on_settings_changed=lambda: notifications.append(True))


class TestUpdateSettingsFields:
    def test_applies_a_single_field(self, store):
        store.update_settings_fields(check_for_updates=False)

        assert store.settings().check_for_updates is False

    def test_applies_multiple_fields(self, store):
        store.update_settings_fields(
            onboarding_tour_status=store.settings().onboarding_tour_status,
            onboarding_tour_version=7
        )

        assert store.settings().onboarding_tour_version == 7

    def test_persists_the_change_to_disk(self, store):
        store.update_settings_fields(check_for_updates=False)

        settings_path = os.path.expanduser("~/.humbug/user-settings.json")
        with open(settings_path, encoding="utf-8") as f:
            data = json.load(f)

        assert data["checkForUpdates"] is False

    def test_rejects_an_unknown_field(self, store):
        with pytest.raises(UserError):
            store.update_settings_fields(not_a_real_setting=1)

    def test_notifies_settings_changed(self, store, notifications):
        store.update_settings_fields(check_for_updates=False)

        assert notifications == [True]


class TestConcurrentInstanceUpdates:
    """Tests that a field update preserves changes written by another instance."""

    def test_a_field_changed_elsewhere_is_preserved(self, store):
        """A field another instance changed survives this instance's update."""
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        elsewhere = UserSettings.load(settings_path)
        elsewhere.check_for_updates = False
        elsewhere.save(settings_path)

        store.update_settings_fields(onboarding_tour_version=7)

        stored = UserSettings.load(settings_path)
        assert stored.onboarding_tour_version == 7
        assert stored.check_for_updates is False

    def test_the_in_memory_settings_adopt_the_merged_state(self, store):
        """After an update this instance sees the other instance's change too."""
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        elsewhere = UserSettings.load(settings_path)
        elsewhere.check_for_updates = False
        elsewhere.save(settings_path)

        store.update_settings_fields(onboarding_tour_version=7)

        assert store.settings().check_for_updates is False
        assert store.settings().onboarding_tour_version == 7

    def test_an_update_still_advances_the_revision(self, store):
        """A merged update is ordered after the write it merged with."""
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        elsewhere = UserSettings.load(settings_path)
        elsewhere.check_for_updates = False
        elsewhere.save(settings_path)

        store.update_settings_fields(onboarding_tour_version=7)

        assert UserSettings.load(settings_path).revision > elsewhere.revision


class TestRevisionOrdering:
    def test_saving_increments_the_revision(self, store):
        before = store.settings().revision
        store.update_settings_fields(check_for_updates=False)

        assert store.settings().revision == before + 1

    def test_adopts_a_higher_on_disk_revision_before_writing(self, store):
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        # Simulate another instance having written a newer revision.
        on_disk = UserSettings.load(settings_path)
        on_disk.revision = 50
        on_disk.save(settings_path)
        written_revision = UserSettings.load(settings_path).revision

        store.update_settings_fields(check_for_updates=False)

        assert store.settings().revision == written_revision + 1


class TestReloadIfChanged:
    def test_returns_false_when_the_revision_is_not_newer(self, store):
        assert store.reload_if_changed() is False

    def test_returns_false_when_the_file_does_not_exist(self, store):
        os.remove(os.path.expanduser("~/.humbug/user-settings.json"))

        assert store.reload_if_changed() is False

    def test_loads_a_newer_revision_from_disk(self, store):
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        on_disk = UserSettings.load(settings_path)
        on_disk.check_for_updates = False
        on_disk.save(settings_path)

        assert store.reload_if_changed() is True
        assert store.settings().check_for_updates is False

    def test_notifies_settings_changed_on_reload(self, store, notifications):
        settings_path = os.path.expanduser("~/.humbug/user-settings.json")

        on_disk = UserSettings.load(settings_path)
        on_disk.save(settings_path)

        store.reload_if_changed()

        assert notifications == [True]

    def test_does_not_notify_when_nothing_changed(self, store, notifications):
        store.reload_if_changed()

        assert notifications == []


class TestStartWatching:
    def test_registers_the_settings_file(self, store):
        registrations = []

        store.start_watching(lambda path, callback: registrations.append(path))

        assert registrations == [os.path.expanduser("~/.humbug/user-settings.json")]

    def test_registers_only_once(self, store):
        registrations = []

        store.start_watching(lambda path, callback: registrations.append(path))
        store.start_watching(lambda path, callback: registrations.append(path))

        assert len(registrations) == 1

    def test_a_newer_revision_on_disk_is_loaded_when_the_file_changes(self, store, notifications):
        callbacks = []
        store.start_watching(lambda path, callback: callbacks.append(callback))

        settings_path = os.path.expanduser("~/.humbug/user-settings.json")
        on_disk = UserSettings.load(settings_path)
        on_disk.check_for_updates = False
        on_disk.save(settings_path)
        callbacks[0](settings_path)

        assert store.settings().check_for_updates is False
        assert notifications == [True]

    def test_an_unreadable_file_is_logged_rather_than_raised(self, store, notifications):
        callbacks = []
        store.start_watching(lambda path, callback: callbacks.append(callback))

        settings_path = os.path.expanduser("~/.humbug/user-settings.json")
        with open(settings_path, "w", encoding="utf-8") as f:
            f.write("{not json")

        callbacks[0](settings_path)

        assert notifications == []
