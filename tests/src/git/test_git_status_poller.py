"""Tests for the background git status poller."""

import asyncio
import os
import subprocess

import pytest

from git.git_status_poller import GitStatusPoller


def _git(args: list[str], cwd: str) -> None:
    """Run a git command, raising on failure."""
    subprocess.run(["git", *args], cwd=cwd, capture_output=True, text=True, check=True)


class _FakeFileWatcher:
    """Records the paths the poller asks to have watched."""

    def __init__(self) -> None:
        self.watched: set[str] = set()

    def watch_file(self, path, _callback) -> None:
        self.watched.add(path)

    def unwatch_file(self, path, _callback) -> None:
        self.watched.discard(path)


class _Listener:
    """Records the notifications the poller sends."""

    def __init__(self) -> None:
        self.repo_states: list[bool] = []
        self.statuses: list[list] = []


@pytest.fixture(autouse=True)
def _event_loop():
    """Give each test a current event loop, which the poller dispatches onto."""
    loop = asyncio.new_event_loop()
    asyncio.set_event_loop(loop)

    try:
        yield loop

    finally:
        pending = asyncio.all_tasks(loop)
        for task in pending:
            task.cancel()

        if pending:
            loop.run_until_complete(asyncio.gather(*pending, return_exceptions=True))

        loop.close()
        asyncio.set_event_loop(None)


@pytest.fixture
def repo(tmp_path) -> str:
    """A git repository with one committed file."""
    path = os.path.realpath(str(tmp_path))
    _git(["init"], path)
    _git(["config", "user.email", "test@test.com"], path)
    _git(["config", "user.name", "Test User"], path)
    with open(os.path.join(path, "file.txt"), "w", encoding="utf-8") as f:
        f.write("one\n")

    _git(["add", "file.txt"], path)
    _git(["commit", "-m", "Initial commit"], path)
    return path


@pytest.fixture
def watcher() -> _FakeFileWatcher:
    return _FakeFileWatcher()


@pytest.fixture
def listener() -> _Listener:
    return _Listener()


@pytest.fixture
def poller(watcher, listener) -> GitStatusPoller:
    return GitStatusPoller(
        watch_file=watcher.watch_file,
        unwatch_file=watcher.unwatch_file,
        on_repo_state_changed=listener.repo_states.append,
        on_status_changed=listener.statuses.append,
    )


def _finish_polls() -> None:
    """Run the event loop until every dispatched poll has completed."""
    loop = asyncio.get_event_loop()
    while asyncio.all_tasks(loop):
        loop.run_until_complete(asyncio.gather(*asyncio.all_tasks(loop)))


class TestRepositoryDetection:
    def test_a_repository_is_reported(self, poller, listener, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        assert listener.repo_states == [True]
        assert poller.has_repo()

    def test_a_folder_without_a_repository_is_not_reported(self, poller, listener, tmp_path):
        poller.set_mindspace(os.path.realpath(str(tmp_path)))
        _finish_polls()

        assert listener.repo_states == []
        assert not poller.has_repo()

    def test_the_repository_files_and_mindspace_are_watched(self, poller, watcher, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        assert watcher.watched == {
            repo,
            os.path.join(repo, ".git", "HEAD"),
            os.path.join(repo, ".git", "index"),
        }


class TestStatus:
    def test_a_clean_tree_sends_no_status_change(self, poller, listener, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        assert listener.statuses == []

    def test_a_modified_file_is_reported(self, poller, listener, repo):
        modified = os.path.join(repo, "file.txt")
        with open(modified, "a", encoding="utf-8") as f:
            f.write("two\n")

        poller.set_mindspace(repo)
        _finish_polls()

        assert [s.path for s in listener.statuses[-1]] == [modified]
        assert poller.has_vcs_changes(modified)
        assert not poller.has_vcs_changes(os.path.join(repo, "other.txt"))

    def test_an_unchanged_status_is_not_reported_twice(self, poller, listener, repo):
        with open(os.path.join(repo, "file.txt"), "a", encoding="utf-8") as f:
            f.write("two\n")

        poller.set_mindspace(repo)
        _finish_polls()
        poller._on_trigger()  # pylint: disable=protected-access
        _finish_polls()

        assert len(listener.statuses) == 1


class TestStopping:
    def test_clearing_the_mindspace_reports_the_repository_gone(self, poller, listener, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        poller.set_mindspace("")

        assert listener.repo_states == [True, False]
        assert not poller.has_repo()

    def test_clearing_the_mindspace_removes_its_watches(self, poller, watcher, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        poller.set_mindspace("")

        assert watcher.watched == set()

    def test_clearing_the_mindspace_cancels_the_periodic_poll(self, poller, repo):
        poller.set_mindspace(repo)
        _finish_polls()

        poller.set_mindspace("")

        assert poller._poll_timer is None  # pylint: disable=protected-access

    def test_a_poll_for_a_previous_mindspace_is_discarded(self, poller, listener, repo, tmp_path_factory):
        other = os.path.realpath(str(tmp_path_factory.mktemp("other")))

        poller.set_mindspace(repo)
        poller.set_mindspace(other)
        _finish_polls()

        assert listener.repo_states == []
        assert not poller.has_repo()


class TestOverlap:
    def test_a_trigger_during_a_poll_does_not_start_another(self, poller, repo):
        poller.set_mindspace(repo)
        running = len(asyncio.all_tasks(asyncio.get_event_loop()))

        poller._on_trigger()  # pylint: disable=protected-access

        assert len(asyncio.all_tasks(asyncio.get_event_loop())) == running
        _finish_polls()
