"""Tests for the backend the UI server serves."""

import asyncio
import json
import os

import pytest

from ai_tool import AIToolManager
from editor_context.editor_context import EditorContext
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceAlreadyOpenError, MindspaceNotFoundError
from ui.ui_backend import UIBackend
from user.color_theme import ColorTheme


@pytest.fixture(autouse=True)
def _isolated_home(tmp_path, monkeypatch):
    """Keep user settings and the tool manager away from the real home directory and other tests."""
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setattr(AIToolManager, "_instance", None)
    yield

    monkeypatch.setattr(AIToolManager, "_instance", None)


@pytest.fixture
def mindspace_path(tmp_path):
    """A mindspace with one file in it."""
    path = os.path.realpath(str(tmp_path / "ms"))
    Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None).create_mindspace(path, [])
    with open(os.path.join(path, "notes.txt"), "w", encoding="utf-8") as f:
        f.write("hello\n")

    return path


def _backend(tmp_path) -> UIBackend:
    """
    Return a backend whose record of opened mindspaces is in tmp_path.

    Each backend stands for a separate process, so each gets its own tool manager.
    """
    AIToolManager._instance = None  # pylint: disable=protected-access
    return UIBackend(str(tmp_path / "mindspace.json"))


def _in_loop(action):
    """Run action with an event loop running, as the server does."""
    async def run():
        return action()

    return asyncio.run(run())


def _session_file(path: str) -> str:
    return os.path.join(path, Mindspace.MINDSPACE_DIR, Mindspace.SESSION_FILE)


class TestOpenMindspace:
    """Opening a mindspace."""

    def test_restores_the_saved_contexts_with_their_models(self, tmp_path, mindspace_path):
        """The contexts saved with the mindspace are reopened, each with its model built."""
        notes = os.path.join(mindspace_path, "notes.txt")
        first = _backend(tmp_path)

        def open_and_close() -> str:
            first.open_mindspace(mindspace_path)
            context_id = first.mindspace().contexts().open("editor", path=notes, title="notes.txt")
            first.shut_down({})
            return context_id

        context_id = _in_loop(open_and_close)
        second = _backend(tmp_path)

        def reopen() -> str:
            second.open_mindspace(mindspace_path)
            model = second.mindspace().contexts().get_model(context_id, EditorContext)
            assert model is not None
            text = model.document().to_plain_text()
            second.shut_down({})
            return text

        assert _in_loop(reopen) == "hello\n"

    def test_records_the_mindspace_as_the_last_opened(self, tmp_path, mindspace_path):
        """An opened mindspace is the one a later start opens by default."""
        backend = _backend(tmp_path)
        _in_loop(lambda: backend.open_mindspace(mindspace_path))
        _in_loop(lambda: backend.shut_down({}))
        assert _backend(tmp_path).last_mindspace() == mindspace_path

    def test_refuses_a_folder_that_is_not_a_mindspace(self, tmp_path):
        """A folder without a mindspace in it is not opened."""
        backend = _backend(tmp_path)
        with pytest.raises(MindspaceNotFoundError):
            _in_loop(lambda: backend.open_mindspace(str(tmp_path)))

    def test_refuses_a_mindspace_another_session_has_open(self, tmp_path, mindspace_path):
        """A mindspace another session holds is not opened a second time."""
        holder = _backend(tmp_path)
        _in_loop(lambda: holder.open_mindspace(mindspace_path))
        try:
            with pytest.raises(MindspaceAlreadyOpenError):
                _in_loop(lambda: _backend(tmp_path).open_mindspace(mindspace_path))

        finally:
            _in_loop(lambda: holder.shut_down({}))

    def test_opens_with_no_contexts_when_the_saved_state_is_unreadable(self, tmp_path, mindspace_path):
        """A corrupt session file leaves the mindspace open with nothing restored."""
        with open(_session_file(mindspace_path), "w", encoding="utf-8") as f:
            f.write("{not json")

        backend = _backend(tmp_path)

        def open_mindspace() -> int:
            backend.open_mindspace(mindspace_path)
            count = len(backend.mindspace().contexts())
            assert backend.mindspace().has_mindspace()
            backend.shut_down({})
            return count

        assert _in_loop(open_mindspace) == 0


class TestShutDown:
    """Shutting down."""

    def test_saves_the_open_contexts(self, tmp_path, mindspace_path):
        """The open contexts are written to the mindspace's session file, with paths made relative."""
        backend = _backend(tmp_path)
        notes = os.path.join(mindspace_path, "notes.txt")

        def open_and_close() -> None:
            backend.open_mindspace(mindspace_path)
            backend.mindspace().contexts().open("editor", path=notes, title="notes.txt")
            backend.shut_down({})

        _in_loop(open_and_close)
        with open(_session_file(mindspace_path), encoding="utf-8") as f:
            saved = json.load(f)

        assert [entry["layout"]["path"] for entry in saved["contexts"]] == ["notes.txt"]

    def test_releases_the_mindspace(self, tmp_path, mindspace_path):
        """After shutting down, another session can open the mindspace."""
        backend = _backend(tmp_path)
        _in_loop(lambda: backend.open_mindspace(mindspace_path))
        _in_loop(lambda: backend.shut_down({}))
        other = _backend(tmp_path)
        _in_loop(lambda: other.open_mindspace(mindspace_path))
        _in_loop(lambda: other.shut_down({}))
        assert not backend.mindspace().has_mindspace()

    def test_shutting_down_with_nothing_open_does_nothing(self, tmp_path):
        """Shutting down when no mindspace is open is harmless."""
        backend = _backend(tmp_path)
        backend.shut_down({})
        assert not backend.mindspace().has_mindspace()


class TestSwitching:
    """Closing, creating and listing mindspaces, as the window's mindspace picker does."""

    def test_closing_saves_the_contexts_and_forgets_the_mindspace_as_last_opened(self, tmp_path, mindspace_path):
        """A closed mindspace keeps its contexts for next time, but is no longer the one a start opens."""
        backend = _backend(tmp_path)
        notes = os.path.join(mindspace_path, "notes.txt")

        def open_and_close() -> None:
            backend.open_mindspace(mindspace_path)
            context_id = backend.mindspace().contexts().open("editor", path=notes, title="notes.txt")
            backend.close_mindspace({0: context_id})

        _in_loop(open_and_close)
        with open(_session_file(mindspace_path), encoding="utf-8") as f:
            saved = json.load(f)

        assert len(saved["contexts"]) == 1
        assert not backend.mindspace().has_mindspace()
        assert backend.last_mindspace() is None
        assert backend.recent_mindspaces() == [mindspace_path]

    def test_a_folder_can_be_made_a_mindspace(self, tmp_path):
        """A plain folder becomes a mindspace."""
        backend = _backend(tmp_path)
        folder = tmp_path / "plain"
        folder.mkdir()
        assert backend.is_mindspace(str(folder)) is False

        backend.create_mindspace(str(folder))
        assert backend.is_mindspace(str(folder)) is True

    def test_settings_changes_are_reported(self, tmp_path):
        """The listener is told when the settings change, and the settings file is watched for other instances."""
        backend = _backend(tmp_path)
        watched: list[str] = []
        changes: list[bool] = []
        backend.watch_settings(lambda path, _callback: watched.append(path), lambda: changes.append(True))
        backend._settings_store.update_settings_fields(theme=backend.user_settings().theme)  # pylint: disable=protected-access

        assert watched and watched[0].endswith("settings.json")
        assert changes


def test_settings_changes_are_saved_leaving_other_fields(tmp_path):
    """Changing some settings saves them, and the others keep their values."""
    backend = _backend(tmp_path)
    order = backend.user_settings().file_sort_order
    backend.update_user_settings(theme=ColorTheme.DARK)

    assert backend.user_settings().theme == ColorTheme.DARK
    assert backend.user_settings().file_sort_order == order
