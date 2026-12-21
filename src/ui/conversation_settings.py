from typing import Any, TypeGuard

from ai import AIBackend, AIConversationSettings, AIReasoningCapability


_REASONING_ORDER = [
    AIReasoningCapability.NO_REASONING,
    AIReasoningCapability.HIDDEN_REASONING,
    AIReasoningCapability.VISIBLE_REASONING,
]


def settings_options(settings: AIConversationSettings, backends: dict[str, AIBackend]) -> dict[str, Any]:
    """
    Return a conversation's settings, and every choice the window can offer for them.

    The choices are the models whose provider has a backend configured, each
    with the reasoning and effort it supports, the efforts at which it takes a
    temperature (None standing for a model with no effort levels), and its
    limits, so the window can offer what the Qt desktop's settings dialog offers
    without knowing anything about models itself.

    Args:
        settings: The conversation's current settings.
        backends: The AI backends that are configured.

    Returns:
        The settings and the models to choose from.
    """
    models = []
    for model, provider in AIConversationSettings.iter_models_by_backends(backends):
        capabilities = AIConversationSettings.get_reasoning_capability(model, provider)
        efforts = AIConversationSettings.get_supported_reasoning_efforts(model, provider)
        limits = AIConversationSettings.get_model_limits(model, provider)
        effort_choices: list[str | None] = [*efforts] if efforts else [None]
        models.append({
            "model": model,
            "provider": provider,
            "name": AIConversationSettings.get_display_name(model, provider),
            "reasoning": [capability.name for capability in _REASONING_ORDER if capability & capabilities],
            "efforts": efforts,
            "temperature": [
                effort for effort in effort_choices
                if AIConversationSettings.supports_temperature(model, provider, effort)
            ],
            "context_window": limits["context_window"],
            "max_output_tokens": limits["max_output_tokens"],
        })

    return {"settings": settings.to_dict(), "models": models}


def settings_from_window(value: Any, backends: dict[str, AIBackend]) -> AIConversationSettings | None:
    """
    Return the settings the window chose, or None if they are not ones it was offered.

    Args:
        value: The settings as the window sent them, in the form `settings_options` sends them.
        backends: The AI backends that are configured.

    Returns:
        The settings, or None.
    """
    if not isinstance(value, dict):
        return None

    model, provider = value.get("model"), value.get("provider")
    temperature, reasoning, effort = value.get("temperature"), value.get("reasoning"), value.get("reasoning_effort")
    if (
        not isinstance(model, str)
        or not isinstance(provider, str)
        or (model, provider) not in set(AIConversationSettings.iter_models_by_backends(backends))
    ):
        return None

    capabilities = AIConversationSettings.get_reasoning_capability(model, provider)
    supported = [capability for capability in _REASONING_ORDER if capability & capabilities]
    chosen = next((capability for capability in supported if capability.name == reasoning), None)
    efforts = AIConversationSettings.get_supported_reasoning_efforts(model, provider)
    if (
        chosen is None
        or (effort not in efforts if efforts else effort is not None)
        or not _is_temperature(temperature)
    ):
        return None

    return AIConversationSettings(
        model=model,
        provider=provider,
        temperature=float(temperature),
        reasoning=chosen,
        reasoning_effort=effort,
    )


def _is_temperature(value: Any) -> TypeGuard[float]:
    """Return True if a value is a temperature a conversation can have: a number from 0 to 1."""
    return isinstance(value, (int, float)) and not isinstance(value, bool) and 0.0 <= value <= 1.0
