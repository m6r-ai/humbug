from collections.abc import Callable
from typing import Any

from ai import AIConversation, AIConversationSettings
from context.context_info import ContextInfo
from conversation_context.conversation_context import (
    ConversationContext, ConversationInteractionLog, create_conversation_context
)
from diff_context.diff_context import create_diff_context
from editor_context.editor_context import EditorContext, create_editor_context
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel
from preview_context.preview_context import PreviewContext, create_preview_context
from terminal_context.terminal_context import TerminalContext, create_terminal_context


def register_model_factories(mindspace: Mindspace, on_terminal_activity: Callable[[], None]) -> None:
    """
    Give the mindspace's context registry the factory that builds each context type's model.

    This is the one definition of how context models are built, so that every
    frontend, and the AI tools acting with none, find the same models.  See
    ADR-0026.

    Args:
        mindspace: The mindspace model whose registry gets the factories.
        on_terminal_activity: Called whenever input reaches a terminal's process or
            output arrives from it.  A frontend triggers the mindspace's change
            poller here, so a checkpoint is taken when a command may change files.
    """
    def conversation_factory(info: ContextInfo, parameters: dict[str, Any]) -> ConversationContext:
        return create_conversation_context(
            info, parameters, _default_conversation_settings(mindspace), conversation_interaction_log(mindspace)
        )

    def editor_factory(info: ContextInfo, parameters: dict[str, Any]) -> EditorContext:
        return create_editor_context(info, parameters, mindspace)

    def preview_factory(info: ContextInfo, parameters: dict[str, Any]) -> PreviewContext:
        return create_preview_context(info, parameters, mindspace)

    def terminal_factory(info: ContextInfo, parameters: dict[str, Any]) -> TerminalContext:
        return create_terminal_context(info, parameters, mindspace, on_terminal_activity)

    registry = mindspace.contexts()
    registry.register_model_factory("conversation", conversation_factory, ConversationContext.close)
    registry.register_model_factory("diff", create_diff_context)
    registry.register_model_factory("editor", editor_factory)
    registry.register_model_factory("preview", preview_factory)
    registry.register_model_factory("terminal", terminal_factory, TerminalContext.close)


def conversation_interaction_log(mindspace: Mindspace) -> ConversationInteractionLog:
    """
    Return the function a conversation records its activity in the mindspace's interaction log with.

    Each entry is attributed to the conversation it belongs to.  Nothing is
    recorded while no mindspace is open.

    Args:
        mindspace: The mindspace whose interaction log receives the entries.
    """
    def log_interaction(conversation: AIConversation, content: str, is_error: bool) -> None:
        if not mindspace.has_mindspace():
            return

        level = MindspaceLogLevel.ERROR if is_error else MindspaceLogLevel.INFO
        mindspace.add_interaction(level, content, context=mindspace.conversation_log_context(conversation))

    return log_interaction


def _default_conversation_settings(mindspace: Mindspace) -> AIConversationSettings | None:
    """Return the settings a conversation read from its transcript starts from, or None."""
    settings = mindspace.settings()
    if settings is None:
        return None

    return AIConversationSettings(
        model=settings.model,
        provider=settings.provider,
        temperature=settings.temperature,
        reasoning=settings.reasoning,
        reasoning_effort=settings.reasoning_effort,
    )
