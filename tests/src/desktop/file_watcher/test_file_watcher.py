"""Tests for the Qt-facing FileWatcher."""

import os

import pytest

from desktop.file_watcher import FileWatcher


@pytest.fixture
def watcher(qapp, monkeypatch):
    """A fresh FileWatcher singleton."""
    monkeypatch.setattr(FileWatcher, "_instance", None)
    instance = FileWatcher()
    yield instance

    instance.deleteLater()
    qapp.processEvents()
    monkeypatch.setattr(FileWatcher, "_instance", None)


class TestPollingTimer:
    def test_the_timer_is_idle_until_a_file_is_watched(self, watcher):
        assert not watcher._timer.isActive()  # pylint: disable=protected-access

    def test_watching_a_file_starts_the_timer(self, watcher, tmp_path):
        watcher.watch_file(str(tmp_path / "a.txt"), print)

        assert watcher._timer.isActive()  # pylint: disable=protected-access

    def test_unwatching_the_last_file_stops_the_timer(self, watcher, tmp_path):
        watcher.watch_file(str(tmp_path / "a.txt"), print)
        watcher.unwatch_file(str(tmp_path / "a.txt"), print)

        assert not watcher._timer.isActive()  # pylint: disable=protected-access

    def test_a_timer_tick_reports_changes(self, watcher, tmp_path):
        path = str(tmp_path / "a.txt")
        changes = []
        watcher.watch_file(path, changes.append)

        with open(path, "w", encoding="utf-8") as f:
            f.write("x")

        watcher._timer.timeout.emit()  # pylint: disable=protected-access

        assert changes == [os.path.abspath(path)]
