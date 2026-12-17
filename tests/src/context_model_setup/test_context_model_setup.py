"""Tests for the shared context model factories."""

import os

import pytest

from context_model_setup import register_model_factories
from diff_context import DiffContext
from mindspace.mindspace import Mindspace
from preview_context import PreviewContext


@pytest.fixture
def mindspace(tmp_path):
    """A mindspace model with a real mindspace open."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    path = os.path.realpath(str(tmp_path / "ms"))
    model.create_mindspace(path, [])
    model.open_mindspace(path)
    yield model

    model.close_mindspace()


def _restored(state: dict) -> Mindspace:
    """Return a fresh mindspace model with factories, restored from a saved session."""
    model = Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)
    register_model_factories(model)
    model.contexts().restore_state(state)
    return model


class TestDiffModels:
    """Diff contexts get their model from the registry."""

    def test_an_opened_diff_has_a_model(self, mindspace) -> None:
        """Opening a diff builds its model with no frontend involved."""
        register_model_factories(mindspace)
        registry = mindspace.contexts()

        cid = registry.open(context_type="diff", path="/tmp/example.py", parameters={"line": 4})

        model = registry.get_model(cid, DiffContext)
        assert model is not None
        assert model.initial_line() == 4

    def test_a_restored_journal_diff_still_compares_against_the_recorded_version(self, mindspace) -> None:
        """A diff against a recorded version is restored comparing against that version, not HEAD."""
        register_model_factories(mindspace)
        cid = mindspace.contexts().open(
            context_type="diff", path="/tmp/example.py", parameters={"journal_sequence": 7}
        )

        restored = _restored(mindspace.contexts().save_state())

        model = restored.contexts().get_model(cid, DiffContext)
        assert model is not None
        assert model.journal_sequence() == 7


class TestPreviewModels:
    """Preview contexts get their model from the registry."""

    def test_an_opened_preview_can_be_searched_with_no_frontend(self, mindspace) -> None:
        """A preview opened with nothing showing it can still be searched."""
        register_model_factories(mindspace)
        path = os.path.join(mindspace.mindspace_path(), "notes.md")
        with open(path, "w", encoding="utf-8") as f:
            f.write("findable words\n")

        cid = mindspace.contexts().open(context_type="preview", path=path, parameters={"line": 2})

        model = mindspace.contexts().get_model(cid, PreviewContext)
        assert model is not None
        assert model.initial_line() == 2
        assert model.search("findable")["total_matches"] == 1

    def test_a_restored_preview_previews_the_same_path(self, mindspace) -> None:
        """Restoring a session rebuilds a preview of the same path."""
        register_model_factories(mindspace)
        path = os.path.join(mindspace.mindspace_path(), "notes.md")
        cid = mindspace.contexts().open(context_type="preview", path=path)

        restored = _restored(mindspace.contexts().save_state())

        model = restored.contexts().get_model(cid, PreviewContext)
        assert model is not None
        assert model.path() == path
