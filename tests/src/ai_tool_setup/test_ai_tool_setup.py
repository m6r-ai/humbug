"""Tests for the shared AI tool setup."""

import os

import pytest

from ai_tool import AIToolManager
from ai_tool_setup import register_ai_tools
from ai_tool_setup.ai_tool_setup import (
    _filesystem_access_settings, _http_access_settings, _resolve_mindspace_path
)
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceHumbugPathError
from user.user_settings import UserSettings


@pytest.fixture
def tool_manager(monkeypatch):
    """A fresh tool manager singleton, so registrations do not leak between tests."""
    monkeypatch.setattr(AIToolManager, "_instance", None)
    yield AIToolManager()

    monkeypatch.setattr(AIToolManager, "_instance", None)


@pytest.fixture
def closed_mindspace():
    """A mindspace model with nothing open."""
    return Mindspace(on_settings_changed=lambda: None, on_interactions_updated=lambda: None)


@pytest.fixture
def mindspace(closed_mindspace, tmp_path):
    """A mindspace model with a real mindspace open."""
    path = os.path.realpath(str(tmp_path / "ms"))
    closed_mindspace.create_mindspace(path, [])
    closed_mindspace.open_mindspace(path)
    yield closed_mindspace

    closed_mindspace.close_mindspace()


class TestRegistration:
    def test_every_tool_is_registered(self, tool_manager, closed_mindspace):
        register_ai_tools(closed_mindspace, UserSettings.create_default)

        assert sorted(tool_manager.get_tool_names()) == [
            "clock", "conversation", "delegate_ai", "document_converter", "editor", "filesystem",
            "git", "help", "http", "menai", "preview", "system", "terminal",
        ]

    def test_access_lists_are_read_from_the_current_settings(self, tool_manager, mindspace):
        settings = UserSettings.create_default()
        register_ai_tools(mindspace, lambda: settings)

        settings.external_http_allowlist = ["https://example.com/**"]
        http_tool = tool_manager.get_tool("http")

        assert http_tool._get_access_settings().external_http_allowlist == [  # pylint: disable=protected-access
            "https://example.com/**"
        ]


class TestFilesystemAccessSettings:
    def test_the_mindspace_humbug_directory_is_always_denied(self, mindspace):
        settings = UserSettings.create_default()
        settings.external_file_denylist = ["~/.ssh/**"]

        access = _filesystem_access_settings(mindspace, settings)

        assert access.external_denylist == [
            "~/.ssh/**",
            os.path.join(mindspace.mindspace_path(), ".humbug", "**"),
        ]

    def test_the_user_denylist_is_not_modified(self, mindspace):
        settings = UserSettings.create_default()
        settings.external_file_denylist = ["~/.ssh/**"]

        _filesystem_access_settings(mindspace, settings)

        assert settings.external_file_denylist == ["~/.ssh/**"]

    def test_nothing_is_added_when_no_mindspace_is_open(self, closed_mindspace):
        settings = UserSettings.create_default()
        settings.external_file_denylist = ["~/.ssh/**"]

        access = _filesystem_access_settings(closed_mindspace, settings)

        assert access.external_denylist == ["~/.ssh/**"]

    def test_the_user_choices_are_carried_over(self, mindspace):
        settings = UserSettings.create_default()
        settings.allow_external_file_access = True
        settings.external_file_allowlist = ["~/Documents/**"]

        access = _filesystem_access_settings(mindspace, settings)

        assert access.allow_external_access is True
        assert access.external_allowlist == ["~/Documents/**"]


class TestHttpAccessSettings:
    def test_the_user_choices_are_carried_over(self):
        settings = UserSettings.create_default()
        settings.allow_external_http_access = True
        settings.external_http_allowlist = ["https://example.com/**"]
        settings.external_http_denylist = ["https://example.com/private/**"]

        access = _http_access_settings(settings)

        assert access.allow_external_http_access is True
        assert access.external_http_allowlist == ["https://example.com/**"]
        assert access.external_http_denylist == ["https://example.com/private/**"]


class TestResolveMindspacePath:
    def test_a_relative_path_resolves_inside_the_mindspace(self, mindspace):
        resolved, relative = _resolve_mindspace_path(mindspace, "notes.md")

        assert str(resolved) == os.path.join(mindspace.mindspace_path(), "notes.md")
        assert relative == "notes.md"

    def test_an_absolute_path_inside_the_mindspace_is_accepted(self, mindspace):
        target = os.path.join(mindspace.mindspace_path(), "notes.md")

        resolved, relative = _resolve_mindspace_path(mindspace, target)

        assert str(resolved) == target
        assert relative == "notes.md"

    def test_a_path_outside_the_mindspace_is_rejected(self, mindspace, tmp_path):
        with pytest.raises(ValueError):
            _resolve_mindspace_path(mindspace, str(tmp_path / "elsewhere.md"))

    def test_a_humbug_path_is_rejected_as_such(self, mindspace):
        with pytest.raises(MindspaceHumbugPathError):
            _resolve_mindspace_path(mindspace, ".humbug/settings.json")

    def test_nothing_resolves_without_an_open_mindspace(self, closed_mindspace):
        with pytest.raises(ValueError):
            _resolve_mindspace_path(closed_mindspace, "notes.md")
