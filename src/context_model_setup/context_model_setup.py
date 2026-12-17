from typing import Any

from ai import AIConversationSettings
from context.context_info import ContextInfo
from conversation_context.conversation_context import ConversationContext, create_conversation_context
from diff_context.diff_context import create_diff_context
from editor_context.editor_context import EditorContext, create_editor_context
from mindspace.mindspace import Mindspace
from preview_context.preview_context import PreviewContext, create_preview_context


def register_model_factories(mindspace: Mindspace) -> None:
    """
    Give the mindspace's context registry the factory that builds each context type's model.

    This is the one definition of how context models are built, so that every
    frontend, and the AI tools acting with none, find the same models.  See
    ADR-0026.

    Args:
        mindspace: The mindspace model whose registry gets the factories.
    """
    def conversation_factory(info: ContextInfo, parameters: dict[str, Any]) -> ConversationContext:
        return create_conversation_context(info, parameters, _default_conversation_settings(mindspace))

    def editor_factory(info: ContextInfo, parameters: dict[str, Any]) -> EditorContext:
        return create_editor_context(info, parameters, mindspace)

    def preview_factory(info: ContextInfo, parameters: dict[str, Any]) -> PreviewContext:
        return create_preview_context(info, parameters, mindspace)

    registry = mindspace.contexts()
    registry.register_model_factory("conversation", conversation_factory)
    registry.register_model_factory("diff", create_diff_context)
    registry.register_model_factory("editor", editor_factory)
    registry.register_model_factory("preview", preview_factory)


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
