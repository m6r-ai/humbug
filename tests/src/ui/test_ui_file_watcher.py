"""Tests for polling watched files on the event loop."""

import asyncio
import os

import pytest

from ui.ui_file_watcher import UIFileWatcher


@pytest.fixture(autouse=True)
def _fast_polls(monkeypatch):
    """Poll often enough for the tests to finish quickly."""
    monkeypatch.setattr(UIFileWatcher, "POLL_INTERVAL_SECONDS", 0.01)


def _touch(path, mtime: float) -> None:
    """Rewrite a file with a modification time the watcher cannot miss."""
    path.write_text(f"{mtime}", encoding="utf-8")
    os.utime(path, (mtime, mtime))


def test_a_change_to_a_watched_file_is_reported(tmp_path):
    """Changing a watched file calls its callback with the path."""
    path = tmp_path / "watched.txt"
    _touch(path, 1000)
    changes: list[str] = []

    async def run() -> None:
        watcher = UIFileWatcher()
        watcher.watch_file(str(path), changes.append)
        _touch(path, 2000)
        for _ in range(100):
            if changes:
                break

            await asyncio.sleep(0.01)

        watcher.unwatch_file(str(path), changes.append)

    asyncio.run(run())
    assert changes == [str(path)]


def test_an_unwatched_file_is_no_longer_reported(tmp_path):
    """Once unwatched, changes to a file call nothing, and polling stops."""
    path = tmp_path / "watched.txt"
    _touch(path, 1000)
    changes: list[str] = []

    async def run() -> bool:
        watcher = UIFileWatcher()
        watcher.watch_file(str(path), changes.append)
        watcher.unwatch_file(str(path), changes.append)
        _touch(path, 2000)
        await asyncio.sleep(0.05)
        return watcher._timer is None  # pylint: disable=protected-access

    assert asyncio.run(run())
    assert changes == []


def test_polling_continues_after_a_change(tmp_path):
    """Every change is reported, not only the first."""
    path = tmp_path / "watched.txt"
    _touch(path, 1000)
    changes: list[str] = []

    async def wait_for(count: int) -> None:
        for _ in range(100):
            if len(changes) >= count:
                return

            await asyncio.sleep(0.01)

    async def run() -> None:
        watcher = UIFileWatcher()
        watcher.watch_file(str(path), changes.append)
        _touch(path, 2000)
        await wait_for(1)
        _touch(path, 3000)
        await wait_for(2)
        watcher.unwatch_file(str(path), changes.append)

    asyncio.run(run())
    assert len(changes) == 2
