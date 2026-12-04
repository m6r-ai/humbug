"""Tests for the delegate AI tool: session ownership, and messages between parent and child."""

import asyncio
import json
import os
from typing import Any

import pytest

from ai import AIConversation, AIConversationEvent, AIMessage, AIMessageSource
from ai_tool import AIToolCall, AIToolExecutionError
from delegate_ai_tool import DelegateAITool
from delegate_ai_tool.delegate_ai_tool import _Helper
from mindspace.mindspace import Mindspace
from mindspace.mindspace_settings import MindspaceSettings


def _make_mindspace(tmp_path, monkeypatch) -> Mindspace:
    """Construct a Mindspace with an open mindspace at a temp path."""
    mindspace = Mindspace(
        on_settings_changed=lambda: None,
        on_interactions_updated=lambda: None,
    )
    path = os.path.join(str(tmp_path), "ms")
    os.makedirs(os.path.join(path, ".humbug"))
    monkeypatch.setattr(mindspace, "_path", path)
    monkeypatch.setattr(mindspace, "_settings", MindspaceSettings(enabled_tools={}))
    return mindspace


def _write_conv(path: str, message_ids: list[str], parent: dict | None = None) -> None:
    """Write a minimal .conv file with the given message IDs and parent metadata."""
    data = {
        "metadata": {"version": "0.1", "parent": parent},
        "conversation": [{"id": mid, "source": "user"} for mid in message_ids],
    }
    with open(path, "w", encoding="utf-8") as f:
        json.dump(data, f)


class _FakeConversation:
    """Minimal stand-in for AIConversation exposing a conversation identity."""

    def __init__(self, conversation_id: str) -> None:
        self._conversation_id = conversation_id

    def conversation_id(self) -> str:
        return self._conversation_id


class TestResolveSessionPath:
    """Tests for _resolve_session_path ownership enforcement."""

    def test_missing_session_is_rejected(self, tmp_path, monkeypatch):
        """An empty session_id is rejected."""
        tool = DelegateAITool(_make_mindspace(tmp_path, monkeypatch))

        with pytest.raises(AIToolExecutionError, match="must not be empty"):
            tool._resolve_session_path("", _FakeConversation(""))  # pylint: disable=protected-access

    def test_path_traversal_is_rejected(self, tmp_path, monkeypatch):
        """A session_id attempting path traversal is rejected."""
        tool = DelegateAITool(_make_mindspace(tmp_path, monkeypatch))

        with pytest.raises(AIToolExecutionError, match="path traversal"):
            tool._resolve_session_path("../secret.conv", _FakeConversation(""))  # pylint: disable=protected-access

    def test_nonexistent_file_is_rejected(self, tmp_path, monkeypatch):
        """A session_id that does not refer to an existing file is rejected."""
        tool = DelegateAITool(_make_mindspace(tmp_path, monkeypatch))

        with pytest.raises(AIToolExecutionError, match="does not refer to an existing file"):
            tool._resolve_session_path(  # pylint: disable=protected-access
                ".humbug/conversations/missing.conv", _FakeConversation("")
            )

    def test_session_delegated_by_requester_is_accepted(self, tmp_path, monkeypatch):
        """A session delegated by the requesting conversation is accepted."""
        mindspace = _make_mindspace(tmp_path, monkeypatch)
        conv_dir = mindspace.conversations_dir()
        parent_path = os.path.join(conv_dir, "parent.conv")
        child_path = os.path.join(conv_dir, "child.conv")
        _write_conv(parent_path, ["m1", "m2"])
        _write_conv(child_path, ["m3"], parent={"message_id": "m2", "tool_call_id": "tc1"})

        tool = DelegateAITool(mindspace)
        requester = _FakeConversation(parent_path)

        resolved = tool._resolve_session_path(  # pylint: disable=protected-access
            ".humbug/conversations/child.conv", requester
        )

        assert resolved == child_path

    def test_session_delegated_by_another_conversation_is_rejected(self, tmp_path, monkeypatch):
        """A session delegated by a different conversation is rejected."""
        mindspace = _make_mindspace(tmp_path, monkeypatch)
        conv_dir = mindspace.conversations_dir()
        parent_path = os.path.join(conv_dir, "parent.conv")
        other_path = os.path.join(conv_dir, "other.conv")
        child_path = os.path.join(conv_dir, "child.conv")
        _write_conv(parent_path, ["m1", "m2"])
        _write_conv(other_path, ["m7"])
        _write_conv(child_path, ["m3"], parent={"message_id": "m2", "tool_call_id": "tc1"})

        tool = DelegateAITool(mindspace)
        requester = _FakeConversation(other_path)

        with pytest.raises(AIToolExecutionError, match="was not delegated by this conversation"):
            tool._resolve_session_path(  # pylint: disable=protected-access
                ".humbug/conversations/child.conv", requester
            )

    def test_root_conversation_is_rejected(self, tmp_path, monkeypatch):
        """A session with no delegation parent is rejected even if it exists."""
        mindspace = _make_mindspace(tmp_path, monkeypatch)
        conv_dir = mindspace.conversations_dir()
        root_path = os.path.join(conv_dir, "root.conv")
        requester_path = os.path.join(conv_dir, "requester.conv")
        _write_conv(root_path, ["m1"])
        _write_conv(requester_path, ["m2"])

        tool = DelegateAITool(mindspace)
        requester = _FakeConversation(requester_path)

        with pytest.raises(AIToolExecutionError, match="was not delegated by this conversation"):
            tool._resolve_session_path(  # pylint: disable=protected-access
                ".humbug/conversations/root.conv", requester
            )

    def test_requester_without_identity_is_rejected(self, tmp_path, monkeypatch):
        """A requester with no conversation identity cannot resume any session."""
        mindspace = _make_mindspace(tmp_path, monkeypatch)
        conv_dir = mindspace.conversations_dir()
        parent_path = os.path.join(conv_dir, "parent.conv")
        child_path = os.path.join(conv_dir, "child.conv")
        _write_conv(parent_path, ["m1", "m2"])
        _write_conv(child_path, ["m3"], parent={"message_id": "m2", "tool_call_id": "tc1"})

        tool = DelegateAITool(mindspace)
        requester = _FakeConversation("")

        with pytest.raises(AIToolExecutionError, match="was not delegated by this conversation"):
            tool._resolve_session_path(  # pylint: disable=protected-access
                ".humbug/conversations/child.conv", requester
            )


class _MessagedConversation(_FakeConversation):
    """Stand-in for an AIConversation that records the messages submitted to it."""

    def __init__(self, conversation_id: str = "", messages: list[AIMessage] | None = None) -> None:
        super().__init__(conversation_id)
        self.received: list[tuple[str | None, str, bool]] = []
        self.closed = False
        self._messages = messages or []

    def is_closed(self) -> bool:
        """Return whether the conversation has been closed."""
        return self.closed

    async def submit_message(self, requester: str | None, user_message: str, interrupts: bool = True) -> None:
        """Record a submitted message."""
        self.received.append((requester, user_message, interrupts))

    def get_conversation_history(self) -> Any:
        """Return a history holding this conversation's messages."""
        messages = self._messages

        class _History:
            def get_messages(self) -> list[AIMessage]:
                return messages

        return _History()


def _messaging_tool(tmp_path, monkeypatch) -> tuple[DelegateAITool, Mindspace]:
    """Return a tool in a mindspace with no conversation tabs open, with logging switched off."""
    mindspace = _make_mindspace(tmp_path, monkeypatch)
    monkeypatch.setattr(mindspace, "add_interaction", lambda *_args, **_kwargs: None)
    monkeypatch.setattr(mindspace, "conversation_log_context", lambda _requester: None)
    tool = DelegateAITool(mindspace)
    monkeypatch.setattr(tool, "_close_conversation_context", lambda _session_id: None)
    monkeypatch.setattr(DelegateAITool, "_display_name", staticmethod(lambda _conversation: "Model"))
    return tool, mindspace


def _register(tool: DelegateAITool, helper: _Helper) -> None:
    """Record a child as at work for its parent."""
    tool._helpers[helper.session_id] = helper  # pylint: disable=protected-access


def _call(operation: str, **arguments: Any) -> AIToolCall:
    """Return a delegate_ai tool call for an operation."""
    return AIToolCall(id="call-1", name="delegate_ai", arguments={"operation": operation, **arguments})


class TestTeammates:
    """Children working for the same parent can find each other and exchange messages."""

    def test_teammates_are_the_other_children_of_the_same_parent(self, tmp_path, monkeypatch):
        """A child is told of the others working for its parent, with their tasks, and not of itself or strangers."""
        parent, other_parent = _MessagedConversation("parent"), _MessagedConversation("other")
        api, ui, stranger = (_MessagedConversation(name) for name in ("api", "ui", "stranger"))
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        _register(tool, _Helper(api, None, parent, "conv/api.conv", "Build the API"))  # type: ignore[arg-type]
        _register(tool, _Helper(ui, None, parent, "conv/ui.conv", "Build the UI"))  # type: ignore[arg-type]
        _register(tool, _Helper(stranger, None, other_parent, "conv/x.conv", "Other work"))  # type: ignore[arg-type]

        result = asyncio.run(tool._teammates(_call("teammates"), api, None))  # type: ignore[arg-type]  # pylint: disable=protected-access

        assert result.content == "session_id: conv/ui.conv, task: Build the UI"

    def test_message_reaches_a_teammate_without_interrupting_it(self, tmp_path, monkeypatch):
        """A message to a teammate is delivered, named with the sender's session, to read at its next step."""
        parent = _MessagedConversation("parent")
        api, ui = _MessagedConversation("api"), _MessagedConversation("ui")
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        _register(tool, _Helper(api, None, parent, "conv/api.conv"))  # type: ignore[arg-type]
        _register(tool, _Helper(ui, None, parent, "conv/ui.conv"))  # type: ignore[arg-type]

        result = asyncio.run(tool._message_teammate(  # pylint: disable=protected-access
            _call("message_teammate", session_id="conv/ui.conv", message="GET /accounts returns a list"),
            api, None  # type: ignore[arg-type]
        ))

        assert not result.error
        assert len(ui.received) == 1 and not parent.received
        _sender, text, interrupts = ui.received[0]
        assert "conv/api.conv" in text and "GET /accounts returns a list" in text
        assert interrupts is False

    def test_only_a_working_teammate_can_be_messaged(self, tmp_path, monkeypatch):
        """A session that is not another child of the same parent at work is refused."""
        parent, other_parent = _MessagedConversation("parent"), _MessagedConversation("other")
        api, stranger = _MessagedConversation("api"), _MessagedConversation("stranger")
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        _register(tool, _Helper(api, None, parent, "conv/api.conv"))  # type: ignore[arg-type]
        _register(tool, _Helper(stranger, None, other_parent, "conv/x.conv"))  # type: ignore[arg-type]

        for session_id in ("conv/x.conv", "conv/api.conv", "conv/finished.conv"):
            with pytest.raises(AIToolExecutionError, match="is not another AI working for your parent"):
                asyncio.run(tool._message_teammate(  # pylint: disable=protected-access
                    _call("message_teammate", session_id=session_id, message="hi"), api, None  # type: ignore[arg-type]
                ))

        assert not stranger.received

    def test_a_conversation_with_no_delegated_task_has_no_team(self, tmp_path, monkeypatch):
        """A conversation not working on a delegated task cannot list or message teammates."""
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        with pytest.raises(AIToolExecutionError, match="no team"):
            asyncio.run(tool._teammates(_call("teammates"), _MessagedConversation("x"), None))  # type: ignore[arg-type]  # pylint: disable=protected-access


class TestMessageParent:
    """Tests for a child sending a message to the conversation that delegated to it."""

    def test_message_reaches_the_parent_without_interrupting_it(self, tmp_path, monkeypatch):
        """
        A child's message is delivered to its parent, named with the child's session, to read at its next step.

        The parent has no tab, as a mission lead run by Mission Control has none, and still receives it.
        """
        parent = _MessagedConversation("parent")
        child = _MessagedConversation("child")
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        _register(tool, _Helper(child, None, parent, "conv/child.conv"))  # type: ignore[arg-type]

        result = asyncio.run(tool._message_parent(  # pylint: disable=protected-access
            _call("message_parent", message="I renamed User to Account"), child, None  # type: ignore[arg-type]
        ))

        assert not result.error
        assert len(parent.received) == 1
        _sender, text, interrupts = parent.received[0]
        assert "conv/child.conv" in text
        assert "I renamed User to Account" in text
        assert interrupts is False

    def test_a_conversation_with_no_delegated_task_has_no_parent(self, tmp_path, monkeypatch):
        """A conversation not working on a delegated task cannot message a parent."""
        stranger = _MessagedConversation("stranger")
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)

        with pytest.raises(AIToolExecutionError, match="no parent"):
            asyncio.run(tool._message_parent(  # pylint: disable=protected-access
                _call("message_parent", message="hello"), stranger, None  # type: ignore[arg-type]
            ))

    def test_a_closed_parent_cannot_be_messaged(self, tmp_path, monkeypatch):
        """A child whose parent has been closed is told its message cannot be delivered."""
        parent = _MessagedConversation("parent")
        parent.closed = True
        child = _MessagedConversation("child")
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        _register(tool, _Helper(child, None, parent, "conv/child.conv"))  # type: ignore[arg-type]

        with pytest.raises(AIToolExecutionError, match="has been closed"):
            asyncio.run(tool._message_parent(  # pylint: disable=protected-access
                _call("message_parent", message="hello"), child, None  # type: ignore[arg-type]
            ))

        assert not parent.received


def _delegated_pair(mindspace: Mindspace) -> tuple[str, str]:
    """Write a parent transcript and a child it delegated to, returning their absolute paths."""
    conv_dir = mindspace.conversations_dir()
    parent_path = os.path.join(conv_dir, "parent.conv")
    child_path = os.path.join(conv_dir, "child.conv")
    _write_conv(parent_path, ["m1", "m2"])
    _write_conv(child_path, ["m3"], parent={"message_id": "m2", "tool_call_id": "tc1"})
    return parent_path, child_path


class TestMessageChild:
    """Tests for a parent sending a message to a child it delegated to."""

    def test_message_reaches_a_working_child_without_interrupting_it(self, tmp_path, monkeypatch):
        """A message to a child at work is delivered to that child, to read at its next step."""
        parent = _MessagedConversation()
        child = _MessagedConversation("child")
        tool, mindspace = _messaging_tool(tmp_path, monkeypatch)
        parent_path, _child_path = _delegated_pair(mindspace)
        parent._conversation_id = parent_path  # pylint: disable=protected-access
        _register(tool, _Helper(child, None, parent, ".humbug/conversations/child.conv"))  # type: ignore[arg-type]

        result = asyncio.run(tool._message(  # pylint: disable=protected-access
            _call("message", session_id=".humbug/conversations/child.conv", message="Use the accounts table"),
            parent, None  # type: ignore[arg-type]
        ))

        assert not result.error
        assert len(child.received) == 1
        _sender, text, interrupts = child.received[0]
        assert "Use the accounts table" in text
        assert interrupts is False

    def test_a_child_delegated_by_another_conversation_cannot_be_messaged(self, tmp_path, monkeypatch):
        """A conversation cannot message a child that a different conversation delegated to."""
        other = _MessagedConversation()
        child = _MessagedConversation("child")
        tool, mindspace = _messaging_tool(tmp_path, monkeypatch)
        _delegated_pair(mindspace)
        other_path = os.path.join(mindspace.conversations_dir(), "other.conv")
        _write_conv(other_path, ["m9"])
        other._conversation_id = other_path  # pylint: disable=protected-access

        with pytest.raises(AIToolExecutionError, match="was not delegated by this conversation"):
            asyncio.run(tool._message(  # pylint: disable=protected-access
                _call("message", session_id=".humbug/conversations/child.conv", message="hello"),
                other, None  # type: ignore[arg-type]
            ))

        assert not child.received

    def test_a_working_child_cannot_be_delegated_to_again(self, tmp_path, monkeypatch):
        """Continuing a child that is still at work is refused, pointing the parent to the message operation."""
        parent = _MessagedConversation()
        child = _MessagedConversation("child")
        tool, mindspace = _messaging_tool(tmp_path, monkeypatch)
        parent_path, _child_path = _delegated_pair(mindspace)
        parent._conversation_id = parent_path  # pylint: disable=protected-access
        _register(tool, _Helper(child, None, parent, ".humbug/conversations/child.conv"))  # type: ignore[arg-type]

        with pytest.raises(AIToolExecutionError, match="still working"):
            asyncio.run(tool._delegate(  # pylint: disable=protected-access
                _call("delegate", task_prompt="more work", session_id=".humbug/conversations/child.conv"),
                parent, None  # type: ignore[arg-type]
            ))


class TestReportWhenDone:
    """Tests for a child working in the background reporting to its parent when its turn ends."""

    def _finished_turn(self) -> asyncio.Future[None]:
        """Return a turn-end future that has already resolved."""
        future: asyncio.Future[None] = asyncio.get_running_loop().create_future()
        future.set_result(None)
        return future

    def test_the_reply_is_sent_to_the_parent(self, tmp_path, monkeypatch):
        """A child's finished turn is delivered to its parent, which has no tab, with its reply and how to answer it."""
        parent = _MessagedConversation("parent")
        reply = AIMessage.create(AIMessageSource.AI, "Which table should I use?", completed=True)
        child = _MessagedConversation("child", [reply])
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        helper = _Helper(child, None, parent, "conv/child.conv")  # type: ignore[arg-type]
        _register(tool, helper)

        async def run() -> None:
            await tool._report_when_done(helper, self._finished_turn())  # pylint: disable=protected-access

        asyncio.run(run())

        assert len(parent.received) == 1
        _sender, text, interrupts = parent.received[0]
        assert "Which table should I use?" in text
        assert "message operation" in text
        assert interrupts is False
        assert "conv/child.conv" not in tool._helpers  # pylint: disable=protected-access

    def test_a_failed_turn_is_reported_as_a_failure(self, tmp_path, monkeypatch):
        """A child whose turn ended in an error tells its parent it stopped without finishing."""
        parent = _MessagedConversation("parent")
        failure = AIMessage.create(AIMessageSource.SYSTEM, "The model is overloaded", completed=True)
        child = _MessagedConversation("child", [failure])
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        helper = _Helper(child, None, parent, "conv/child.conv")  # type: ignore[arg-type]

        async def run() -> None:
            await tool._report_when_done(helper, self._finished_turn())  # pylint: disable=protected-access

        asyncio.run(run())

        _sender, text, _interrupts = parent.received[0]
        assert "stopped without finishing" in text
        assert "The model is overloaded" in text

    def test_nothing_is_sent_to_a_closed_parent(self, tmp_path, monkeypatch):
        """A child's report is not delivered to a parent that has been closed."""
        parent = _MessagedConversation("parent")
        parent.closed = True
        reply = AIMessage.create(AIMessageSource.AI, "Done", completed=True)
        child = _MessagedConversation("child", [reply])
        tool, _mindspace = _messaging_tool(tmp_path, monkeypatch)
        helper = _Helper(child, None, parent, "conv/child.conv")  # type: ignore[arg-type]

        async def run() -> None:
            await tool._report_when_done(helper, self._finished_turn())  # pylint: disable=protected-access

        asyncio.run(run())

        assert not parent.received


class TestTurnEnd:
    """Tests for recognising when a child's turn has ended."""

    def _tool(self, tmp_path, monkeypatch) -> DelegateAITool:
        return DelegateAITool(_make_mindspace(tmp_path, monkeypatch))

    def test_a_completed_turn_ends(self, tmp_path, monkeypatch):
        """A turn that completes with nothing queued has ended."""
        child = AIConversation()

        async def run() -> bool:
            turn_end = self._tool(tmp_path, monkeypatch)._turn_end(child)  # pylint: disable=protected-access
            await child._trigger_event(AIConversationEvent.COMPLETED)  # pylint: disable=protected-access
            return turn_end.done()

        assert asyncio.run(run()) is True

    def test_a_turn_with_a_queued_message_carries_on(self, tmp_path, monkeypatch):
        """A turn that completes while a message is queued for it carries on, so it has not ended."""
        child = AIConversation()

        async def no_ai() -> None:
            """Stand in for the AI request."""

        setattr(child, "_start_ai", no_ai)

        async def run() -> bool:
            turn_end = self._tool(tmp_path, monkeypatch)._turn_end(child)  # pylint: disable=protected-access
            await child.submit_message(None, "start")
            await child.submit_message("Parent", "one more thing", interrupts=False)
            await child._trigger_event(AIConversationEvent.COMPLETED)  # pylint: disable=protected-access
            return turn_end.done()

        assert asyncio.run(run()) is False

    def test_an_error_that_will_be_retried_does_not_end_the_turn(self, tmp_path, monkeypatch):
        """A failure the conversation will retry leaves the turn under way, and one it will not ends it."""
        child = AIConversation()

        async def run() -> tuple[bool, bool]:
            turn_end = self._tool(tmp_path, monkeypatch)._turn_end(child)  # pylint: disable=protected-access
            await child._trigger_event(AIConversationEvent.ERROR, False, None)  # pylint: disable=protected-access
            retried = turn_end.done()
            await child._trigger_event(AIConversationEvent.ERROR, True, None)  # pylint: disable=protected-access
            return retried, turn_end.done()

        assert asyncio.run(run()) == (False, True)
