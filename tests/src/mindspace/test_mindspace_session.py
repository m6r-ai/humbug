"""Tests for MindspaceSession's claim and recent-mindspaces tracking."""

import json
import os

import pytest

from json_store import json_store
from mindspace.mindspace_error import MindspaceAlreadyOpenError
from mindspace.mindspace_session import MindspaceSession


@pytest.fixture
def session(tmp_path):
    """A MindspaceSession with an isolated home config file."""
    sess = MindspaceSession(
        home_config_path=str(tmp_path / "mindspace.json"),
        on_settings_changed=lambda: None,
        on_interactions_updated=lambda: None,
        on_usage_updated=lambda: None,
    )

    yield sess

    # Release any claim the test took on a mindspace.
    sess._release_claim()


def _create_mindspace_dir(base: str, name: str) -> str:
    """Create a mindspace directory with a .humbug subfolder and return its path."""
    path = os.path.join(base, name)
    os.makedirs(os.path.join(path, ".humbug"))
    return path


def _set_current(sess: MindspaceSession, path: str, monkeypatch) -> None:
    """Set the current mindspace path on the underlying Mindspace model."""
    monkeypatch.setattr(sess._mindspace, "_path", path)


def _create_openable_mindspace(sess: MindspaceSession, base: str, name: str) -> str:
    """Create a real mindspace that can be opened, and return its path."""
    path = os.path.join(base, name)
    sess.mindspace().create_mindspace(path, [])
    return path


class TestRecentMindspaces:
    """Tests for the recent_mindspaces() method."""

    def test_returns_empty_when_no_config(self, session, tmp_path):
        """recent_mindspaces() returns [] when the config file does not exist."""
        assert session.recent_mindspaces() == []

    def test_returns_empty_when_no_recent_key(self, session, tmp_path):
        """recent_mindspaces() returns [] when the config has no recentMindspaces key."""
        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({"lastMindspace": ""}, f)

        assert session.recent_mindspaces() == []

    def test_returns_recent_paths(self, session, tmp_path):
        """recent_mindspaces() returns paths from the config file."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": [ms1, ms2],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms1, ms2]

    def test_prunes_stale_paths(self, session, tmp_path):
        """recent_mindspaces() silently removes paths that no longer exist on disk."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        stale = os.path.join(str(tmp_path), "deleted")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": [ms1, stale],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms1]

    def test_excludes_current_mindspace(self, session, tmp_path, monkeypatch):
        """recent_mindspaces() excludes the currently open mindspace."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        # Simulate that ms1 is the current mindspace.
        _set_current(session, ms1, monkeypatch)

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [ms1, ms2],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms2]

    def test_deduplicates_paths(self, session, tmp_path):
        """recent_mindspaces() removes duplicate entries."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": [ms1, ms1, ms1],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms1]

    def test_excludes_current_mindspace_despite_trailing_separator(self, session, tmp_path, monkeypatch):
        """
        recent_mindspaces() excludes the current mindspace when the stored path has a
        trailing separator and the current path does not.
        """
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        _set_current(session, ms1, monkeypatch)

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1 + os.sep,
                "recentMindspaces": [ms1 + os.sep, ms2],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms2]

    def test_deduplicates_paths_differing_only_by_trailing_separator(self, session, tmp_path):
        """
        recent_mindspaces() treats a path and the same path with a trailing separator
        as one entry.
        """
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": [ms1, ms1 + os.sep],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms1]

    def test_caps_at_max(self, session, tmp_path):
        """recent_mindspaces() caps the result at MAX_RECENT_MINDSPACES."""
        paths = []
        for i in range(session.MAX_RECENT_MINDSPACES + 5):
            p = _create_mindspace_dir(str(tmp_path), f"ms{i}")
            paths.append(p)

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": paths,
            }, f)

        result = session.recent_mindspaces()
        assert len(result) == session.MAX_RECENT_MINDSPACES

    def test_ignores_non_string_entries(self, session, tmp_path):
        """recent_mindspaces() silently skips non-string entries in the list."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": [ms1, 42, None, True],
            }, f)

        result = session.recent_mindspaces()
        assert result == [ms1]

    def test_ignores_non_list_recent(self, session, tmp_path):
        """recent_mindspaces() returns [] when recentMindspaces is not a list."""
        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": "",
                "recentMindspaces": "not-a-list",
            }, f)

        assert session.recent_mindspaces() == []


class TestUpdateHomeTracking:
    """Tests for the _update_home_tracking() method."""

    def test_writes_last_mindspace_and_recent(self, session, tmp_path, monkeypatch):
        """_update_home_tracking() writes both lastMindspace and recentMindspaces."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        # Simulate opening ms1 (no previous config).
        _set_current(session, ms1, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms1
        assert data["recentMindspaces"] == []

    def test_promotes_previous_to_recent(self, session, tmp_path, monkeypatch):
        """Switching from ms1 to ms2 promotes ms1 to the front of recent."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        # Start with ms1 open.
        _set_current(session, ms1, monkeypatch)
        session._update_home_tracking()

        # Now switch to ms2.
        _set_current(session, ms2, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms2
        assert data["recentMindspaces"] == [ms1]

    def test_preserves_existing_recent(self, session, tmp_path, monkeypatch):
        """Switching mindspaces preserves existing recent entries."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")
        ms3 = _create_mindspace_dir(str(tmp_path), "gamma")

        # Start with ms1 and an existing recent list containing ms2 and ms3.
        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [ms2, ms3],
            }, f)

        # Switch to ms2.
        _set_current(session, ms2, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms2
        # ms1 is promoted to the front; ms2 and ms3 keep their existing order.
        assert data["recentMindspaces"] == [ms1, ms2, ms3]

    def test_keeps_current_in_recent(self, session, tmp_path, monkeypatch):
        """
        The current mindspace stays in the stored recent list.

        The stored list records what the user has opened; it is recent_mindspaces()
        that excludes the currently open mindspace when a menu is built.  Dropping it
        here would lose it permanently, so a second instance opening a mindspace that
        the first still has open would remove it from the list.
        """
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        # Start with ms1, recent contains [ms2].
        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [ms2],
            }, f)

        # Switch to ms2.
        _set_current(session, ms2, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms2
        assert data["recentMindspaces"] == [ms1, ms2]

    def test_prunes_stale_on_write(self, session, tmp_path, monkeypatch):
        """_update_home_tracking() prunes stale paths from the recent list."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        stale = os.path.join(str(tmp_path), "deleted")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [stale],
            }, f)

        _set_current(session, ms1, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert stale not in data["recentMindspaces"]

    def test_caps_recent_at_max(self, session, tmp_path, monkeypatch):
        """_update_home_tracking() caps the recent list at MAX_RECENT_MINDSPACES."""
        ms_current = _create_mindspace_dir(str(tmp_path), "current")
        paths = []
        for i in range(session.MAX_RECENT_MINDSPACES + 5):
            p = _create_mindspace_dir(str(tmp_path), f"ms{i}")
            paths.append(p)

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": paths[0],
                "recentMindspaces": paths[1:],
            }, f)

        _set_current(session, ms_current, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert len(data["recentMindspaces"]) == session.MAX_RECENT_MINDSPACES

    def test_handles_no_previous_config(self, session, tmp_path, monkeypatch):
        """_update_home_tracking() works when no config file exists yet."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        _set_current(session, ms1, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms1
        assert data["recentMindspaces"] == []

    def test_deduplicates_recent_on_write(self, session, tmp_path, monkeypatch):
        """_update_home_tracking() deduplicates the recent list."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [ms2, ms2, ms2],
            }, f)

        _set_current(session, ms2, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["recentMindspaces"] == [ms1, ms2]

    def test_keeps_current_mindspace_without_duplicating_it(self, session, tmp_path, monkeypatch):
        """
        _update_home_tracking() keeps the current mindspace in the recent list exactly
        once, even when the stored representation differs only by a trailing separator.
        """
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")
        ms2 = _create_mindspace_dir(str(tmp_path), "beta")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": ms1,
                "recentMindspaces": [ms2 + os.sep],
            }, f)

        # The current path carries a trailing separator; the stored one does not.
        _set_current(session, ms2 + os.sep, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert data["lastMindspace"] == ms2 + os.sep
        assert data["recentMindspaces"] == [ms1, ms2 + os.sep]

    def test_keeps_a_mindspace_that_a_second_instance_opened(self, session, tmp_path, monkeypatch):
        """
        A mindspace opened by a second instance stays in the recent list.

        This is the case that matters for multiple windows: the first instance has the
        mindspace open and recorded as lastMindspace, and the second instance is started
        with that same mindspace.  It must not be dropped from the list, or the first
        instance becomes unreachable from the menu.
        """
        parent = _create_mindspace_dir(str(tmp_path), "parent")
        other = _create_mindspace_dir(str(tmp_path), "other")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({
                "lastMindspace": parent,
                "recentMindspaces": [other],
            }, f)

        # The second instance opens the mindspace the first instance already has open.
        _set_current(session, parent, monkeypatch)
        session._update_home_tracking()

        with open(session._home_config, encoding='utf-8') as f:
            data = json.load(f)

        assert parent in data["recentMindspaces"]


class TestGetLastMindspace:
    """Tests for the get_last_mindspace() method."""

    def test_returns_none_when_no_config(self, session):
        """get_last_mindspace() returns None when no config file exists."""
        assert session.get_last_mindspace() is None

    def test_returns_path(self, session, tmp_path):
        """get_last_mindspace() returns the last opened mindspace path."""
        ms1 = _create_mindspace_dir(str(tmp_path), "alpha")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({"lastMindspace": ms1}, f)

        assert session.get_last_mindspace() == ms1

    def test_returns_none_for_stale_path(self, session, tmp_path):
        """get_last_mindspace() returns None when the path no longer exists."""
        stale = os.path.join(str(tmp_path), "deleted")

        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({"lastMindspace": stale}, f)

        assert session.get_last_mindspace() is None

    def test_returns_none_for_empty_path(self, session):
        """get_last_mindspace() returns None when lastMindspace is empty."""
        with open(session._home_config, 'w', encoding='utf-8') as f:
            json.dump({"lastMindspace": ""}, f)

        assert session.get_last_mindspace() is None

    def test_returns_none_for_invalid_json(self, session):
        """get_last_mindspace() returns None when the config is invalid JSON."""
        with open(session._home_config, 'w', encoding='utf-8') as f:
            f.write("not json")

        assert session.get_last_mindspace() is None


class TestMindspaceClaim:
    """Tests for claiming exclusive use of a mindspace while it is open."""

    def test_opening_claims_the_mindspace(self, session, tmp_path):
        """Opening a mindspace takes a claim on it."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")

        session.open_mindspace(ms_path)

        assert json_store.acquire(session._claim_path(ms_path)) is None

    def test_a_mindspace_open_elsewhere_cannot_be_opened(self, session, tmp_path):
        """Opening a mindspace already claimed elsewhere is refused."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        elsewhere = json_store.acquire(session._claim_path(ms_path))
        assert elsewhere is not None

        try:
            with pytest.raises(MindspaceAlreadyOpenError):
                session.open_mindspace(ms_path)

        finally:
            elsewhere.close()

    def test_a_refused_open_leaves_the_previous_mindspace_intact(self, session, tmp_path):
        """A mindspace that cannot be claimed does not disturb the one already open."""
        first = _create_openable_mindspace(session, str(tmp_path), "alpha")
        second = _create_openable_mindspace(session, str(tmp_path), "beta")
        session.open_mindspace(first)

        elsewhere = json_store.acquire(session._claim_path(second))
        assert elsewhere is not None

        try:
            with pytest.raises(MindspaceAlreadyOpenError):
                session.open_mindspace(second)

            assert session.mindspace().mindspace_path() == first

        finally:
            elsewhere.close()

    def test_reopening_our_own_mindspace_is_allowed(self, session, tmp_path):
        """Opening the mindspace this instance already holds is not refused."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        session.open_mindspace(ms_path)

        session.open_mindspace(ms_path)

        assert session.mindspace().mindspace_path() == ms_path

    def test_reopening_our_own_mindspace_keeps_the_claim(self, session, tmp_path):
        """A re-open still leaves the mindspace claimed against other instances."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        session.open_mindspace(ms_path)
        session.open_mindspace(ms_path)

        assert json_store.acquire(session._claim_path(ms_path)) is None

    def test_closing_releases_the_claim(self, session, tmp_path):
        """Closing a mindspace lets another window open it."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        session.open_mindspace(ms_path)

        session.close_mindspace()

        released = json_store.acquire(session._claim_path(ms_path))
        assert released is not None
        released.close()

    def test_shutting_down_releases_the_claim(self, session, tmp_path):
        """Shutting down closes the mindspace and lets another instance open it."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        session.open_mindspace(ms_path)

        session.shut_down()

        assert not session.mindspace().has_mindspace()
        released = json_store.acquire(session._claim_path(ms_path))
        assert released is not None
        released.close()

    def test_shutting_down_keeps_the_mindspace_as_the_last_opened(self, session, tmp_path):
        """A mindspace open when the process shuts down is the one the next start opens."""
        ms_path = _create_openable_mindspace(session, str(tmp_path), "alpha")
        session.open_mindspace(ms_path)

        session.shut_down()

        assert session.get_last_mindspace() == ms_path

    def test_switching_mindspaces_releases_the_previous_claim(self, session, tmp_path):
        """Opening a second mindspace gives up the claim on the first."""
        first = _create_openable_mindspace(session, str(tmp_path), "alpha")
        second = _create_openable_mindspace(session, str(tmp_path), "beta")

        session.open_mindspace(first)
        session.open_mindspace(second)

        released = json_store.acquire(session._claim_path(first))
        assert released is not None
        released.close()


class TestHomeTrackingMerge:
    """Tests for folding a mindspace into the shared recent list."""

    def test_entries_written_by_another_window_are_preserved(self, session, tmp_path):
        """Recent entries added elsewhere survive this window's update."""
        mine = _create_mindspace_dir(str(tmp_path), "mine")
        theirs = _create_mindspace_dir(str(tmp_path), "theirs")

        merged = session._merge_home_tracking({"recentMindspaces": [theirs]}, mine)

        assert merged["lastMindspace"] == mine
        assert theirs in merged["recentMindspaces"]

    def test_the_mindspace_being_left_moves_to_the_front(self, session, tmp_path):
        """The previously open mindspace becomes the most recent entry."""
        previous = _create_mindspace_dir(str(tmp_path), "previous")
        older = _create_mindspace_dir(str(tmp_path), "older")
        current = _create_mindspace_dir(str(tmp_path), "current")

        merged = session._merge_home_tracking(
            {"lastMindspace": previous, "recentMindspaces": [older]}, current
        )

        assert merged["recentMindspaces"] == [previous, older]

    def test_the_stored_list_keeps_the_current_mindspace(self, session, tmp_path):
        """The mindspace now open stays in the stored list of what the user has opened."""
        current = _create_mindspace_dir(str(tmp_path), "current")

        merged = session._merge_home_tracking({"recentMindspaces": [current]}, current)

        assert merged["recentMindspaces"] == [current]

    def test_the_current_mindspace_is_not_offered_as_a_switch_target(self, session, tmp_path, monkeypatch):
        """The mindspace open in this window is excluded when the menu list is built."""
        current = _create_mindspace_dir(str(tmp_path), "current")
        other = _create_mindspace_dir(str(tmp_path), "other")
        _set_current(session, current, monkeypatch)

        json_store.write_json(
            session._home_config,
            {"lastMindspace": current, "recentMindspaces": [current, other]}
        )

        assert session.recent_mindspaces() == [other]

    def test_a_path_is_not_listed_twice_in_a_different_form(self, session, tmp_path):
        """The same mindspace reached by two path spellings appears once."""
        current = _create_mindspace_dir(str(tmp_path), "current")
        other = _create_mindspace_dir(str(tmp_path), "other")

        merged = session._merge_home_tracking(
            {"recentMindspaces": [other, other + os.sep]}, current
        )

        assert merged["recentMindspaces"] == [other]

    def test_the_recent_list_is_capped(self, session, tmp_path):
        """The recent list retains no more than its maximum number of entries."""
        existing = [
            _create_mindspace_dir(str(tmp_path), f"ms{i}")
            for i in range(MindspaceSession.MAX_RECENT_MINDSPACES + 5)
        ]
        current = _create_mindspace_dir(str(tmp_path), "current")

        merged = session._merge_home_tracking({"recentMindspaces": existing}, current)

        assert len(merged["recentMindspaces"]) == MindspaceSession.MAX_RECENT_MINDSPACES
