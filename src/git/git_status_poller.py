"""Background poller for VCS (git) working-tree status."""

import asyncio
import logging
import os
from collections.abc import Callable
from dataclasses import dataclass

from git.git_error import GitCommandError, GitNotFoundError, GitNotRepositoryError
from git.git_repository import GitRepository, find_repo_root
from git.git_status import GitFileStatus


# The VCS polling interval is set at 10 seconds because Windows systems loaded
# with some types of corporate anti-malware solutions become completely unusable
# if we reduce this.  The UX isn't ideal, but "works everywhere" matters.
_POLL_INTERVAL_MS = 10000


@dataclass
class _PollResult:
    """Result of a single background poll cycle."""
    repo_root: str
    status: list[GitFileStatus]
    error: Exception | None


def _poll_worker(mindspace_path: str, current_repo_root: str) -> _PollResult:
    """
    Blocking poll worker executed on a thread-pool thread.

    Performs the .git filesystem walk and git status subprocess call so that
    neither blocks the event loop's thread.  Returns a plain _PollResult — no
    front-end objects are created or touched here.

    Args:
        mindspace_path: Absolute path to the mindspace root.
        current_repo_root: The repo root discovered on the previous poll, or
            empty string if none was known.

    Returns:
        _PollResult with the detected repo root and current status list.
    """
    repo_root = _detect_repo_root(mindspace_path, current_repo_root)

    if not repo_root:
        return _PollResult(repo_root="", status=[], error=None)

    try:
        status = GitRepository(repo_root).get_status(mindspace_path)
        return _PollResult(repo_root=repo_root, status=status, error=None)

    except (GitNotFoundError, GitNotRepositoryError, GitCommandError) as e:
        return _PollResult(repo_root=repo_root, status=[], error=e)


def _detect_repo_root(mindspace_path: str, current_repo_root: str) -> str:
    """
    Return the git repo root for the mindspace, or empty string if none.

    Uses a cheap filesystem check first (.git directory existence) to verify
    the previously known repo root is still valid, then falls back to
    find_repo_root with the mindspace as boundary for discovery.

    Args:
        mindspace_path: Absolute path to the mindspace root.
        current_repo_root: Previously known repo root, or empty string.

    Returns:
        Absolute repo root path, or empty string.
    """
    if current_repo_root:
        git_dir = os.path.join(current_repo_root, ".git")
        if os.path.exists(git_dir):
            return current_repo_root

    try:
        repo_root = find_repo_root(mindspace_path, mindspace_path)
        return repo_root if repo_root else ""

    except (GitNotFoundError, GitCommandError):
        return ""


WatchFunction = Callable[[str, Callable[[str], None]], None]


class GitStatusPoller:
    """
    Background poller that tracks git repository state for a mindspace.

    Calls on_repo_state_changed when a repository appears or disappears, and
    on_status_changed whenever the set of modified files changes.

    Change detection uses two mechanisms:

    - The front-end's file watcher monitors .git/HEAD, .git/index, and the
      mindspace directory itself for changes.  Any change triggers an immediate
      git status run.  After each git status completes the watches are
      re-registered so that the post-status mtime becomes the new baseline,
      preventing the index refresh side-effect of git status from re-triggering
      the watcher.

    - A 10-second periodic timer catches working-tree file modifications that
      the file watcher cannot see (it is not recursive).

    The blocking filesystem walk and git subprocess are executed on a
    thread-pool thread via asyncio's default executor so that neither ever
    stalls the event loop's thread.  A guard flag prevents overlapping poll
    cycles if a previous git call has not yet completed.
    """

    _logger = logging.getLogger("MindspaceVCSPoller")

    def __init__(
        self,
        watch_file: WatchFunction,
        unwatch_file: WatchFunction,
        on_repo_state_changed: Callable[[bool], None],
        on_status_changed: Callable[[list[GitFileStatus]], None],
    ) -> None:
        """
        Initialise the poller.

        Args:
            watch_file: The front-end's file watching service: called with a path to
                watch and the callback to run when that path changes.
            unwatch_file: Removes a registration made with watch_file.
            on_repo_state_changed: Called with True when a repository is found and
                with False when it goes away.
            on_status_changed: Called with the new status list whenever it changes.
        """
        self._watch_file = watch_file
        self._unwatch_file = unwatch_file
        self._on_repo_state_changed = on_repo_state_changed
        self._on_status_changed = on_status_changed

        self._mindspace_path: str = ""
        self._repo_root: str = ""
        self._has_repo: bool = False
        self._last_status: list[GitFileStatus] = []
        self._poll_running: bool = False
        self._poll_timer: asyncio.TimerHandle | None = None

    def set_mindspace(self, path: str) -> None:
        """
        Set the mindspace root to monitor.

        Stops any existing polling, resets state, and restarts if a non-empty
        path is provided.

        Args:
            path: Absolute path to the mindspace root, or empty string to stop.
        """
        self._cancel_timer()
        self._unregister_watches()

        self._mindspace_path = path
        self._repo_root = ""
        self._last_status = []
        self._poll_running = False

        if self._has_repo:
            self._has_repo = False
            self._on_repo_state_changed(False)

        if path:
            self._on_trigger()
            self._schedule()

    def has_repo(self) -> bool:
        """Return True if a git repository is currently detected for the mindspace."""
        return self._has_repo

    def has_vcs_changes(self, path: str) -> bool:
        """
        Return whether the given path has VCS changes in the last poll.

        Args:
            path: Absolute path to the file to check.

        Returns:
            True if the file appears in the current VCS status, False otherwise.
        """
        return any(s.path == path for s in self._last_status)

    def _cancel_timer(self) -> None:
        """Cancel the pending periodic poll, if there is one."""
        if self._poll_timer is not None:
            self._poll_timer.cancel()
            self._poll_timer = None

    def _schedule(self) -> None:
        """Arm the timer for the next periodic poll."""
        self._poll_timer = asyncio.get_event_loop().call_later(_POLL_INTERVAL_MS / 1000, self._on_timer)

    def _on_timer(self) -> None:
        """Run the periodic poll and arm the timer for the next one."""
        self._schedule()
        self._on_trigger()

    def _on_trigger(self) -> None:
        """Dispatch a poll cycle to the thread pool if none is running."""
        if not self._mindspace_path:
            return

        if self._poll_running:
            return

        self._poll_running = True
        loop = asyncio.get_event_loop()
        loop.create_task(self._run_poll())

    def _on_watch_changed(self, _path: str) -> None:
        """File watcher callback: a watched path changed, trigger a poll."""
        self._on_trigger()

    def _register_watches(self) -> None:
        """Register file watcher callbacks for the repo's key git files and the mindspace dir."""
        if not self._repo_root:
            return

        self._watch_file(self._mindspace_path, self._on_watch_changed)
        self._watch_file(
            os.path.join(self._repo_root, ".git", "HEAD"), self._on_watch_changed
        )
        self._watch_file(
            os.path.join(self._repo_root, ".git", "index"), self._on_watch_changed
        )

    def _unregister_watches(self) -> None:
        """Remove all file watcher callbacks registered by this poller."""
        if not self._mindspace_path:
            return

        self._unwatch_file(self._mindspace_path, self._on_watch_changed)

        if self._repo_root:
            self._unwatch_file(
                os.path.join(self._repo_root, ".git", "HEAD"), self._on_watch_changed
            )
            self._unwatch_file(
                os.path.join(self._repo_root, ".git", "index"), self._on_watch_changed
            )

    async def _run_poll(self) -> None:
        """
        Coroutine that runs the blocking poll worker on the executor and then
        processes the result back on the main thread.
        """
        mindspace_path = self._mindspace_path
        current_repo_root = self._repo_root

        try:
            loop = asyncio.get_event_loop()
            result: _PollResult = await loop.run_in_executor(
                None,
                _poll_worker,
                mindspace_path,
                current_repo_root,
            )

        finally:
            self._poll_running = False

        if self._mindspace_path != mindspace_path:
            return

        self._apply_result(result)

    def _apply_result(self, result: _PollResult) -> None:
        """
        Apply a completed poll result on the main thread.

        Updates internal state, re-registers file watches with the post-poll
        mtime as the new baseline, and notifies listeners as needed.

        Args:
            result: The _PollResult returned by the worker.
        """
        repo_changed = result.repo_root != self._repo_root

        if repo_changed:
            self._unregister_watches()
            self._repo_root = result.repo_root
            has_repo = bool(result.repo_root)

            if has_repo != self._has_repo:
                self._has_repo = has_repo
                self._last_status = []
                self._on_repo_state_changed(has_repo)

        if not self._repo_root:
            return

        # Re-register watches after every poll so that the post-poll mtime of
        # .git/index becomes the new baseline.  This prevents the index refresh
        # side-effect of git status from immediately re-triggering the watcher.
        self._register_watches()

        if result.error is not None:
            if isinstance(result.error, GitNotFoundError):
                self._logger.warning("git not found: %s", result.error)

            else:
                self._logger.warning("git status failed: %s", result.error)

            return

        if result.status != self._last_status:
            self._last_status = result.status
            self._on_status_changed(result.status)
