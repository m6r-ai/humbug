"""Tests for the settings choices a conversation offers in the window."""

from ai import AIConversationSettings, AIReasoningCapability
from ui.conversation_settings import settings_from_window, settings_options


def _model_with_efforts() -> tuple[str, str]:
    """Return a model that has reasoning effort levels."""
    return next(key for key in AIConversationSettings.MODELS if AIConversationSettings.get_supported_reasoning_efforts(*key))


def _model_without_efforts() -> tuple[str, str]:
    """Return a model that has no reasoning effort levels and takes a temperature."""
    return next(
        key for key in AIConversationSettings.MODELS
        if not AIConversationSettings.get_supported_reasoning_efforts(*key) and AIConversationSettings.supports_temperature(*key)
    )


def _first_reasoning(model: str, provider: str) -> AIReasoningCapability:
    capabilities = AIConversationSettings.get_reasoning_capability(model, provider)
    return next(capability for capability in AIReasoningCapability if capability & capabilities)


def _chosen(model: str, provider: str, **changes) -> dict:
    """Return settings for a model as the window would send them, with any changes."""
    efforts = AIConversationSettings.get_supported_reasoning_efforts(model, provider)
    value = {
        "model": model,
        "provider": provider,
        "temperature": 0.5,
        "reasoning": _first_reasoning(model, provider).name,
        "reasoning_effort": efforts[0] if efforts else None,
    }
    value.update(changes)
    return value


class TestOptions:
    """The choices sent to the window."""

    def test_only_models_with_a_configured_backend_are_offered(self):
        """The models offered are exactly those whose provider has a backend."""
        model, provider = _model_with_efforts()
        options = settings_options(AIConversationSettings(model=model, provider=provider), {provider: object()})

        assert options["models"]
        assert {entry["provider"] for entry in options["models"]} == {provider}
        assert options["settings"]["model"] == model

    def test_a_model_is_offered_with_what_it_supports(self):
        """Each model comes with its reasoning, efforts, temperature support and limits."""
        model, provider = _model_with_efforts()
        options = settings_options(AIConversationSettings(), {provider: object()})
        entry = next(entry for entry in options["models"] if entry["model"] == model)
        efforts = AIConversationSettings.get_supported_reasoning_efforts(model, provider)

        assert entry["name"] == AIConversationSettings.get_display_name(model, provider)
        assert entry["efforts"] == efforts
        assert entry["temperature"] == [
            effort for effort in efforts if AIConversationSettings.supports_temperature(model, provider, effort)
        ]
        assert entry["context_window"] == AIConversationSettings.get_model_limits(model, provider)["context_window"]
        assert _first_reasoning(model, provider).name == entry["reasoning"][0]

    def test_a_model_without_efforts_says_whether_it_takes_a_temperature(self):
        """A model with no effort levels lists None when it takes a temperature."""
        model, provider = _model_without_efforts()
        options = settings_options(AIConversationSettings(), {provider: object()})
        entry = next(entry for entry in options["models"] if entry["model"] == model)

        assert (entry["efforts"], entry["temperature"]) == ([], [None])


class TestChosenSettings:
    """Settings the window sends back."""

    def test_settings_that_were_offered_are_accepted(self):
        """Settings for an offered model, with choices it supports, become the conversation's settings."""
        model, provider = _model_with_efforts()
        settings = settings_from_window(_chosen(model, provider), {provider: object()})

        assert settings is not None
        assert (settings.model, settings.provider, settings.temperature) == (model, provider, 0.5)
        assert settings.reasoning == _first_reasoning(model, provider)

    def test_settings_that_were_not_offered_are_refused(self):
        """A model without a backend, or a choice the model does not support, is refused."""
        model, provider = _model_with_efforts()
        plain_model, plain_provider = _model_without_efforts()
        backends = {provider: object(), plain_provider: object()}

        for value in [
            None,
            {**_chosen(model, provider), "model": "no-such-model"},
            _chosen(model, provider, temperature=None),
            _chosen(model, provider, reasoning="TELEPATHY"),
            _chosen(model, provider, reasoning_effort="enormous"),
            _chosen(model, provider, reasoning_effort=None),
            _chosen(plain_model, plain_provider, reasoning_effort="low"),
            _chosen(model, provider, temperature=1.5),
            _chosen(model, provider, temperature=True),
            _chosen(model, provider, temperature="0.5"),
        ]:
            assert settings_from_window(value, backends) is None, value

        assert settings_from_window(_chosen(model, provider), {}) is None
