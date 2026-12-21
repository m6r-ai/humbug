"""Tests for the shared AI system prompt."""

from ai.ai_backend import AIBackend
from ai_tool_setup import set_ai_system_prompt
from mindspace.mindspace import Mindspace
from version import CURRENT_VERSION


def test_the_prompt_names_the_version_and_the_menai_library(monkeypatch):
    """Every backend is given a prompt naming the running version and the mindspace's Menai library."""
    monkeypatch.setattr(AIBackend, "_system_prompt", None)

    set_ai_system_prompt()

    prompt = AIBackend._system_prompt  # pylint: disable=protected-access
    assert prompt is not None
    assert f"v{CURRENT_VERSION}" in prompt
    assert Mindspace.MENAI_LIB_DIR in prompt
