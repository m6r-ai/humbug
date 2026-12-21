"""Tests for FileChangeTracker change detection."""

import os

import pytest

from file_watcher import FileChangeTracker


@pytest.fixture
def activity():
    """Records each on_active_changed notification."""
    return []


@pytest.fixture
def tracker(activity):
    """A tracker that records its activity notifications."""
    return FileChangeTracker(on_active_changed=activity.append)


def _touch(path, mtime):
    """Write a file and give it an exact modification time."""
    with open(path, "w", encoding="utf-8") as f:
        f.write("x")

    os.utime(path, (mtime, mtime))


class TestChangeDetection:
    def test_an_unchanged_file_is_not_reported(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []
        tracker.watch_file(path, changes.append)

        tracker.poll()

        assert changes == []

    def test_a_modified_file_is_reported(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []
        tracker.watch_file(path, changes.append)

        _touch(path, 2000)
        tracker.poll()

        assert changes == [path]

    def test_a_change_is_reported_once(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []
        tracker.watch_file(path, changes.append)

        _touch(path, 2000)
        tracker.poll()
        tracker.poll()

        assert changes == [path]

    def test_a_file_that_appears_is_reported(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        changes = []
        tracker.watch_file(path, changes.append)

        _touch(path, 1000)
        tracker.poll()

        assert changes == [path]

    def test_a_file_that_disappears_is_reported(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []
        tracker.watch_file(path, changes.append)

        os.remove(path)
        tracker.poll()

        assert changes == [path]

    def test_a_directory_whose_contents_change_is_reported(self, tracker, tmp_path):
        directory = tmp_path / "dir"
        directory.mkdir()
        os.utime(directory, (1000, 1000))
        changes = []
        tracker.watch_file(str(directory), changes.append)

        _touch(str(directory / "new.txt"), 1000)
        os.utime(directory, (1000, 1000))
        tracker.poll()

        assert changes == [str(directory)]

    def test_a_relative_path_is_reported_as_absolute(self, tracker, tmp_path, monkeypatch):
        monkeypatch.chdir(tmp_path)
        _touch("a.txt", 1000)
        changes = []
        tracker.watch_file("a.txt", changes.append)

        _touch("a.txt", 2000)
        tracker.poll()

        assert changes == [str(tmp_path / "a.txt")]


class TestRegistrations:
    def test_each_registration_keeps_its_own_baseline(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        first = []
        second = []
        tracker.watch_file(path, first.append)
        tracker.watch_file(path, second.append)

        _touch(path, 2000)
        tracker.unwatch_file(path, first.append)
        tracker.watch_file(path, first.append)
        tracker.poll()

        assert first == []
        assert second == [path]

    def test_an_unwatched_file_is_not_reported(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []
        tracker.watch_file(path, changes.append)
        tracker.unwatch_file(path, changes.append)

        _touch(path, 2000)
        tracker.poll()

        assert changes == []

    def test_a_failing_callback_does_not_stop_the_others(self, tracker, tmp_path):
        path = str(tmp_path / "a.txt")
        _touch(path, 1000)
        changes = []

        def failing(_path):
            raise RuntimeError("listener failed")

        tracker.watch_file(path, failing)
        tracker.watch_file(path, changes.append)

        _touch(path, 2000)
        tracker.poll()

        assert changes == [path]


class TestActivity:
    def test_the_first_registration_activates(self, tracker, activity, tmp_path):
        tracker.watch_file(str(tmp_path / "a.txt"), print)

        assert activity == [True]

    def test_further_registrations_do_not_reactivate(self, tracker, activity, tmp_path):
        tracker.watch_file(str(tmp_path / "a.txt"), print)
        tracker.watch_file(str(tmp_path / "b.txt"), print)

        assert activity == [True]

    def test_removing_the_last_registration_deactivates(self, tracker, activity, tmp_path):
        tracker.watch_file(str(tmp_path / "a.txt"), print)
        tracker.watch_file(str(tmp_path / "b.txt"), print)
        tracker.unwatch_file(str(tmp_path / "a.txt"), print)
        tracker.unwatch_file(str(tmp_path / "b.txt"), print)

        assert activity == [True, False]

    def test_unwatching_when_nothing_is_watched_does_not_notify(self, tracker, activity, tmp_path):
        tracker.unwatch_file(str(tmp_path / "a.txt"), print)

        assert activity == []
