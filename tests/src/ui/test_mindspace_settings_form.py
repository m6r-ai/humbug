"""Tests for the mindspace settings the window offers, and the changes it sends back."""

import pytest

from ai import AIConversationSettings
from ai_tool.ai_tool_config import AIToolConfig
from mindspace.mindspace_settings import MindspaceSettings
from ui.mindspace_settings_form import mindspace_settings_for_window, mindspace_settings_from_window

from tests.src.ui.test_conversation_settings import _chosen, _model_with_efforts


class _Tools:
    """AI tools as the tool manager lists them."""

    def get_all_tool_configs(self) -> list[AIToolConfig]:
        return [
            AIToolConfig(name="git", display_name="Git", description="Reads the repository."),
            AIToolConfig(name="clock", display_name="Clock", description="Tells the time.", enabled_by_default=False),
        ]


def _settings() -> MindspaceSettings:
    model, provider = _model_with_efforts()
    return MindspaceSettings(
        enabled_tools={"git": False},
        model=model,
        provider=provider,
        auto_backup=True,
        prompt_markers_visible=True,
        pinned_paths=["notes.md"],
    )


def _sent(settings: MindspaceSettings, **changes) -> dict:
    """Return settings as the window sends them back: as offered, the tools by name, with any changes."""
    model, provider = _model_with_efforts()
    value = mindspace_settings_for_window(settings, {provider: object()}, _Tools())
    value["ai"] = _chosen(model, provider)
    value["tools"] = {tool["name"]: tool["enabled"] for tool in value["tools"]}
    del value["limits"]
    value.update(changes)
    return value


class TestForWindow:
    """The settings sent to the window."""

    def test_the_settings_this_window_honours_are_offered(self):
        """The model, tools, editor, diff, terminal and journal settings are sent, with their limits."""
        settings = _settings()
        _model, provider = _model_with_efforts()
        value = mindspace_settings_for_window(settings, {provider: object()}, _Tools())

        assert value["ai"]["settings"]["model"] == settings.model
        assert (value["soft_tabs"], value["tab_size"], value["diff_side_by_side"]) == (True, 4, False)
        assert value["terminal_scrollback_lines"] == settings.terminal_scrollback_lines
        assert value["journal_pruned_paths"] == list(settings.journal_pruned_paths)
        assert value["limits"]["tab_size"] == (1, 8)
        assert (value["auto_backup"], value["auto_backup_interval"], value["prompt_markers_visible"]) == (
            settings.auto_backup, settings.auto_backup_interval, settings.prompt_markers_visible,
        )
        assert value["limits"]["auto_backup_interval"] == (60, 3600)

    def test_each_tool_is_offered_by_name_with_whether_it_is_on(self):
        """A tool the mindspace names has its setting; another has its default; they are in name order."""
        _model, provider = _model_with_efforts()
        tools = mindspace_settings_for_window(_settings(), {provider: object()}, _Tools())["tools"]

        assert tools == [
            {"name": "clock", "label": "Clock", "enabled": False},
            {"name": "git", "label": "Git", "enabled": False},
        ]


class TestFromWindow:
    """Changes the window sends back."""

    def test_changes_are_taken_and_everything_else_is_kept(self):
        """The settings sent replace those offered; those not offered keep their values."""
        settings = _settings()
        _model, provider = _model_with_efforts()
        changed = mindspace_settings_from_window(
            settings,
            _sent(settings, tab_size=2, soft_tabs=False, tools={"git": True, "clock": True},
                  journal_pruned_paths=[" build ", "", "dist"], journal_checkpoint_interval=30),
            {provider: object()},
            _Tools(),
        )

        assert (changed.tab_size, changed.use_soft_tabs) == (2, False)
        assert changed.enabled_tools == {"clock": True, "git": True}
        assert changed.journal_pruned_paths == ["build", "dist"]
        assert changed.journal_checkpoint_interval == 30.0
        assert changed.temperature == 0.5
        assert (changed.auto_backup, changed.prompt_markers_visible, changed.pinned_paths) == (True, True, ["notes.md"])

    def test_backups_and_prompt_markers_are_taken(self):
        """Automatic backups, their interval and prompt markers are changed as sent."""
        settings = _settings()
        _model, provider = _model_with_efforts()
        changed = mindspace_settings_from_window(
            settings,
            _sent(settings, auto_backup=False, auto_backup_interval=600, prompt_markers_visible=False),
            {provider: object()},
            _Tools(),
        )

        assert (changed.auto_backup, changed.auto_backup_interval, changed.prompt_markers_visible) == (False, 600, False)

    @pytest.mark.parametrize("changes, reason", [
        ({"tab_size": 9}, "from 1 to 8"),
        ({"tab_size": 2.5}, "whole number"),
        ({"terminal_fixed_width": 20}, "from 40 to 200"),
        ({"auto_backup_interval": 30}, "from 60 to 3600"),
        ({"prompt_markers_visible": 1}, "on or off"),
        ({"terminal_close_on_exit": "yes"}, "on or off"),
        ({"tools": {"git": True}}, "Every AI tool"),
        ({"ai": {"model": "none", "provider": "none"}}, "not one Humbug offered"),
        ({"journal_pruned_paths": "build"}, "must be a list"),
    ])
    def test_settings_that_were_not_offered_are_refused(self, changes, reason):
        """A value outside what was offered, or a missing tool, is refused rather than corrected."""
        settings = _settings()
        _model, provider = _model_with_efforts()
        with pytest.raises(ValueError, match=reason):
            mindspace_settings_from_window(settings, _sent(settings, **changes), {provider: object()}, _Tools())

    def test_the_mindspaces_own_model_is_kept_without_its_backend(self):
        """The model sent back unchanged is kept when no backend offers it, so other settings can be saved."""
        settings = _settings()
        value = _sent(settings, tab_size=3)
        value["ai"] = mindspace_settings_for_window(settings, {}, _Tools())["ai"]["settings"]
        changed = mindspace_settings_from_window(settings, value, {}, _Tools())

        assert (changed.model, changed.provider, changed.tab_size) == (settings.model, settings.provider, 3)

    def test_settings_that_are_not_an_object_are_refused(self):
        """Anything but an object of settings is refused."""
        with pytest.raises(ValueError):
            mindspace_settings_from_window(_settings(), [], {}, _Tools())


def test_a_mindspace_starts_new_conversations_with_its_model():
    """The model offered is the one the mindspace's new conversations start with."""
    settings = _settings()
    _model, provider = _model_with_efforts()
    offered = mindspace_settings_for_window(settings, {provider: object()}, _Tools())["ai"]["settings"]

    assert offered == AIConversationSettings(
        model=settings.model, provider=settings.provider, temperature=settings.temperature,
        reasoning=settings.reasoning, reasoning_effort=settings.reasoning_effort,
    ).to_dict()
