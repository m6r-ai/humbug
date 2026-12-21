"""The settings of the open mindspace that the window offers, and the changes it sends back."""

import dataclasses
from typing import Any

from ai import AIBackend, AIConversationSettings
from ai_tool import AIToolManager
from mindspace.mindspace_settings import MindspaceSettings

from ui.conversation_settings import settings_from_window, settings_options


TAB_SIZES = (1, 8)
BACKUP_SECONDS = (60, 3600)
TERMINAL_WIDTHS = (40, 200)
SCROLLBACK_LINES = (500, 10000)
CHECKPOINT_SECONDS = (1.0, 600.0)


def _model_of(settings: MindspaceSettings) -> AIConversationSettings:
    """Return the AI settings a mindspace's new conversations start with."""
    return AIConversationSettings(
        model=settings.model,
        provider=settings.provider,
        temperature=settings.temperature,
        reasoning=settings.reasoning,
        reasoning_effort=settings.reasoning_effort,
    )


def mindspace_settings_for_window(
    settings: MindspaceSettings, backends: dict[str, AIBackend], tools: AIToolManager
) -> dict[str, Any]:
    """
    Return a mindspace's settings as the window shows them, with the choices it can offer.

    Only settings this front-end honours are offered: the AI model new
    conversations start with, the AI tools, the editor's indentation, how a diff
    is first laid out, the terminal, and what the change journal watches.

    Args:
        settings: The mindspace's settings.
        backends: The AI backends that are configured.
        tools: The AI tools, each with whether it is enabled here.

    Returns:
        The settings and their limits.
    """
    return {
        "ai": settings_options(_model_of(settings), backends),
        "tools": [
            {
                "name": config.name,
                "label": config.display_name,
                "enabled": settings.enabled_tools.get(config.name, config.enabled_by_default),
            }
            for config in sorted(tools.get_all_tool_configs(), key=lambda config: config.display_name.lower())
        ],
        "soft_tabs": settings.use_soft_tabs,
        "tab_size": settings.tab_size,
        "auto_backup": settings.auto_backup,
        "auto_backup_interval": settings.auto_backup_interval,
        "prompt_markers_visible": settings.prompt_markers_visible,
        "diff_side_by_side": settings.diff_side_by_side,
        "terminal_fixed_width_enabled": settings.terminal_fixed_width_enabled,
        "terminal_fixed_width": settings.terminal_fixed_width,
        "terminal_scrollback_enabled": settings.terminal_scrollback_enabled,
        "terminal_scrollback_lines": settings.terminal_scrollback_lines,
        "terminal_close_on_exit": settings.terminal_close_on_exit,
        "journal_checkpoint_interval": settings.journal_checkpoint_interval,
        "journal_pruned_paths": list(settings.journal_pruned_paths),
        "limits": {
            "tab_size": TAB_SIZES,
            "auto_backup_interval": BACKUP_SECONDS,
            "terminal_fixed_width": TERMINAL_WIDTHS,
            "terminal_scrollback_lines": SCROLLBACK_LINES,
            "journal_checkpoint_interval": CHECKPOINT_SECONDS,
        },
    }


def _flag(value: Any, name: str) -> bool:
    """Return a setting that is on or off, or raise ValueError naming it if it is not."""
    if not isinstance(value, bool):
        raise ValueError(f"{name} must be on or off")

    return value


def _number(value: Any, name: str, limits: tuple[float, float], whole: bool) -> Any:
    """Return a number within its limits, whole if it must be, or raise ValueError naming it."""
    if isinstance(value, bool) or not isinstance(value, (int, float)) or (whole and not isinstance(value, int)):
        raise ValueError(f"{name} must be a {'whole ' if whole else ''}number")

    low, high = limits
    if not low <= value <= high:
        raise ValueError(f"{name} must be from {low:g} to {high:g}")

    return value


def mindspace_settings_from_window(
    settings: MindspaceSettings, value: Any, backends: dict[str, AIBackend], tools: AIToolManager
) -> MindspaceSettings:
    """
    Return a mindspace's settings with the changes the window sent.

    Every setting the window was not offered is kept as it was.  A value
    outside what the window was offered is refused rather than corrected, except
    that the model the mindspace already has is kept when the window sends it
    back unchanged, even if its backend is no longer configured, so the other
    settings can still be saved.

    Args:
        settings: The mindspace's settings now.
        value: The settings as the window sent them, in the form `mindspace_settings_for_window` sends them.
        backends: The AI backends that are configured.
        tools: The AI tools.

    Returns:
        The new settings.

    Raises:
        ValueError: If a setting is missing or is not one the window was offered.
    """
    if not isinstance(value, dict):
        raise ValueError("The settings must be an object")

    current = _model_of(settings)
    model = settings_from_window(value.get("ai"), backends)
    if model is None:
        if value.get("ai") != current.to_dict():
            raise ValueError("That model is not one Humbug offered")

        model = current

    names = {config.name for config in tools.get_all_tool_configs()}
    chosen = value.get("tools")
    if not isinstance(chosen, dict) or set(chosen) != names:
        raise ValueError("Every AI tool must be turned on or off")

    paths = value.get("journal_pruned_paths")
    if not isinstance(paths, list) or not all(isinstance(path, str) for path in paths):
        raise ValueError("The paths the journal ignores must be a list")

    return dataclasses.replace(
        settings,
        model=model.model,
        provider=model.provider,
        temperature=model.temperature,
        reasoning=model.reasoning,
        reasoning_effort=model.reasoning_effort,
        enabled_tools={name: _flag(chosen[name], name) for name in sorted(names)},
        use_soft_tabs=_flag(value.get("soft_tabs"), "Spaces for tabs"),
        tab_size=_number(value.get("tab_size"), "The tab size", TAB_SIZES, True),
        auto_backup=_flag(value.get("auto_backup"), "Automatic backups"),
        auto_backup_interval=_number(value.get("auto_backup_interval"), "The backup interval", BACKUP_SECONDS, True),
        prompt_markers_visible=_flag(value.get("prompt_markers_visible"), "Prompt markers"),
        diff_side_by_side=_flag(value.get("diff_side_by_side"), "Side by side"),
        terminal_fixed_width_enabled=_flag(value.get("terminal_fixed_width_enabled"), "A fixed terminal width"),
        terminal_fixed_width=_number(value.get("terminal_fixed_width"), "The terminal width", TERMINAL_WIDTHS, True),
        terminal_scrollback_enabled=_flag(value.get("terminal_scrollback_enabled"), "Limited scrollback"),
        terminal_scrollback_lines=_number(
            value.get("terminal_scrollback_lines"), "The scrollback", SCROLLBACK_LINES, True
        ),
        terminal_close_on_exit=_flag(value.get("terminal_close_on_exit"), "Closing on exit"),
        journal_checkpoint_interval=float(_number(
            value.get("journal_checkpoint_interval"), "The checkpoint interval", CHECKPOINT_SECONDS, False
        )),
        journal_pruned_paths=[path.strip() for path in paths if path.strip()],
    )
