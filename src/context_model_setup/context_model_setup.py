from typing import Any

from context.context_info import ContextInfo
from diff_context.diff_context import create_diff_context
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
    def preview_factory(info: ContextInfo, parameters: dict[str, Any]) -> PreviewContext:
        return create_preview_context(info, parameters, mindspace)

    registry = mindspace.contexts()
    registry.register_model_factory("diff", create_diff_context)
    registry.register_model_factory("preview", preview_factory)
