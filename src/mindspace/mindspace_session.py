import os
from collections.abc import Callable
from typing import IO

from json_store import json_store
from mindspace.mindspace import Mindspace
from mindspace.mindspace_change_poller import MindspaceChangePoller
from mindspace.mindspace_error import MindspaceAlreadyOpenError, MindspaceNotFoundError


def _same_mindspace(a: str, b: str) -> bool:
    """
    Return True if two paths refer to the same mindspace.

    Mindspace paths reach the manager in whatever form the user chose them — with or
    without a trailing separator, through a symlink, or with a different case on a
    case-insensitive filesystem.  Comparing the raw strings would treat those as
    different mindspaces, which would list the currently open mindspace among the
    recent ones and list the same mindspace twice.
    """
    return os.path.realpath(a) == os.path.realpath(b)


class MindspaceSession:
    """
    A process's hold on the mindspace it has open.

    Owns the Mindspace model and adds what comes with having one open in this
    process: the claim that stops another instance opening the same mindspace, the
    record of the last and recently opened mindspaces shared by every instance, and
    the poller that checkpoints the open tree.
    """

    MAX_RECENT_MINDSPACES = 10

    def __init__(
        self,
        home_config_path: str,
        on_settings_changed: Callable[[], None],
        on_interactions_updated: Callable[[], None],
        on_usage_updated: Callable[[], None],
    ) -> None:
        """
        Initialise the session with no mindspace open.

        Args:
            home_config_path: The file holding the last and recently opened mindspaces.
            on_settings_changed: Called whenever settings change or a mindspace is
                opened or closed.
            on_interactions_updated: Called whenever a new interaction is added.
            on_usage_updated: Called whenever usage stats are updated.
        """
        self._mindspace = Mindspace(
            on_settings_changed=on_settings_changed,
            on_interactions_updated=on_interactions_updated,
            on_usage_updated=on_usage_updated,
        )
        self._home_config = home_config_path
        self._claim: IO[str] | None = None
        self._change_poller = MindspaceChangePoller(self._mindspace)

    def mindspace(self) -> Mindspace:
        """Return the underlying Mindspace model."""
        return self._mindspace

    def change_poller(self) -> MindspaceChangePoller:
        """Return the poller that checkpoints the open mindspace's tree."""
        return self._change_poller

    def open_mindspace(self, path: str) -> None:
        """
        Open an existing mindspace and load its state.

        Args:
            path: Path of the mindspace to open.

        Raises:
            MindspaceAlreadyOpenError: The mindspace is open elsewhere.
            MindspaceError: The mindspace could not be opened.
        """
        # Check the path is a mindspace before claiming it.  Claiming creates the
        # .humbug directory if it is missing, so claiming a path that is not a
        # mindspace would leave a stray .humbug directory behind when the open
        # then fails.
        if not self._mindspace.check_mindspace(path):
            raise MindspaceNotFoundError(f"No mindspace found at {path}")

        # Give up our own claim first if this is the mindspace we already hold.  The
        # lock is exclusive even against this process, so re-opening it while still
        # holding it would otherwise look like another instance owning it.
        if self._claim is not None and _same_mindspace(path, self._mindspace.mindspace_path()):
            self._release_claim()

        claim = json_store.acquire(self._claim_path(path))
        if claim is None:
            raise MindspaceAlreadyOpenError(path)

        try:
            self._mindspace.open_mindspace(path)

        except Exception:
            claim.close()
            raise

        self._release_claim()
        self._claim = claim
        self._update_home_tracking()

    def close_mindspace(self) -> None:
        """Close the current mindspace and give up the claim on it."""
        if self._mindspace.has_mindspace():
            self._mindspace.close_mindspace()
            self._update_home_tracking()

        self._release_claim()

    def shut_down(self) -> None:
        """
        Close the current mindspace as the process ends, and give up the claim on it.

        Unlike close_mindspace, this leaves the mindspace recorded as the last one
        opened, so the next start opens it again.
        """
        if self._mindspace.has_mindspace():
            self._mindspace.close_mindspace()

        self._release_claim()

    def _release_claim(self) -> None:
        """Give up this process's claim on the current mindspace, if it holds one."""
        if self._claim is not None:
            self._claim.close()
            self._claim = None

    @staticmethod
    def _claim_path(path: str) -> str:
        """
        Return the file whose lock marks a mindspace as open.

        Args:
            path: Path of the mindspace.

        Returns:
            Path used to claim exclusive use of the mindspace.
        """
        return os.path.join(path, Mindspace.MINDSPACE_DIR, "mindspace")

    def get_last_mindspace(self) -> str | None:
        """Return the path of the last opened mindspace, or None."""
        data = self._load_home_config()
        if data is None:
            return None

        mindspace_path = data.get("lastMindspace")
        if mindspace_path and os.path.exists(mindspace_path):
            return mindspace_path

        return None

    def recent_mindspaces(self) -> list[str]:
        """
        Return recently used mindspace paths, most-recent first.

        Stale paths (no longer existing on disk) are silently pruned.
        The currently open mindspace is excluded from the list.
        """
        data = self._load_home_config()
        if data is None:
            return []

        raw = data.get("recentMindspaces", [])
        if not isinstance(raw, list):
            return []

        current = self._mindspace.mindspace_path()
        seen: set[str] = set()
        result: list[str] = []
        for path in raw:
            if not isinstance(path, str):
                continue

            if current and _same_mindspace(path, current):
                continue

            normalised = os.path.realpath(path)
            if normalised in seen:
                continue

            if not os.path.exists(path):
                continue

            seen.add(normalised)
            result.append(path)

        return result[:self.MAX_RECENT_MINDSPACES]

    def _load_home_config(self) -> dict | None:
        """Load and parse the home config file, returning None on failure."""
        return json_store.read_json(self._home_config)

    def _update_home_tracking(self) -> None:
        """Persist the last-opened mindspace path and recent list to the home config."""
        current = self._mindspace.mindspace_path()
        json_store.update_json(self._home_config, lambda previous: self._merge_home_tracking(previous, current))

    def _merge_home_tracking(self, previous_data: dict, current: str) -> dict:
        """
        Fold the current mindspace into the home config's recent list.

        Called with the config as it is on disk at the moment of writing, so entries
        another instance has recorded since this one last read it are preserved rather
        than overwritten.

        Args:
            previous_data: Home config contents as currently stored.
            current: Path of the mindspace now open, or empty if none.

        Returns:
            The home config contents to store.
        """
        # Build the recent list from the existing config, promoting the previous
        # current mindspace to the front.  The mindspace that is now current is kept in
        # the list: this list records what the user has opened, and it is
        # recent_mindspaces() that excludes the currently open one when the menu is
        # built.  Dropping it here would lose it permanently, which matters when a
        # second instance opens a mindspace that the first instance still has open.
        previous_recent: list[str] = []
        raw = previous_data.get("recentMindspaces", [])
        if isinstance(raw, list):
            previous_recent = [p for p in raw if isinstance(p, str)]

        previous_last = previous_data.get("lastMindspace")
        if not isinstance(previous_last, str):
            previous_last = None

        recent: list[str] = []
        seen: set[str] = set()

        # The mindspace we just left goes to the front of the recent list.
        if previous_last and os.path.exists(previous_last):
            recent.append(previous_last)
            seen.add(os.path.realpath(previous_last))

        # Append remaining entries that are not duplicates.
        for path in previous_recent:
            normalised = os.path.realpath(path)
            if normalised in seen:
                continue

            if not os.path.exists(path):
                continue

            seen.add(normalised)
            recent.append(path)

        return {
            "lastMindspace": current,
            "recentMindspaces": recent[:self.MAX_RECENT_MINDSPACES],
        }
