"""Tests for messages submitted to a conversation while it is busy."""

import asyncio

from ai import AIConversation
from ai_tool import AIToolApprovalKind


def _conversation_with_stub_turns() -> tuple[AIConversation, list[int]]:
    """Return a conversation whose AI turns do nothing, and a list that counts the turns started."""
    conversation = AIConversation()
    turns: list[int] = []

    async def start_ai() -> None:
        """Stand in for the AI request, leaving the turn under way."""
        turns.append(1)

    setattr(conversation, "_start_ai", start_ai)
    return conversation, turns


async def _wait_until_asking(conversation: AIConversation) -> bool:
    """Return True once the conversation waits for an approval, or False if it never does."""
    for _ in range(100):
        if conversation._pending_authorization_future is not None:  # pylint: disable=protected-access
            return True

        await asyncio.sleep(0)

    return False


async def _ask(conversation: AIConversation) -> bool:
    """Ask for authorization, approve it if it reaches a human, and return whether it was granted."""
    request = asyncio.create_task(
        conversation._request_tool_authorization(  # pylint: disable=protected-access
            "http", {}, "GET the URL", None, False, AIToolApprovalKind.STANDARD
        )
    )
    if await _wait_until_asking(conversation):
        await conversation.approve_pending_tool_calls()

    return await request


class TestSubmittingToAnIdleConversation:
    """Tests for messages sent to a conversation that is not replying."""

    def test_two_messages_sent_together_start_one_turn(self) -> None:
        """A second message sent before the first one's turn has started is queued for that turn."""
        conversation, turns = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message("Helper A", "first report")
            await conversation.submit_message("Helper B", "second report")
            await asyncio.sleep(0)

        asyncio.run(run())

        assert len(turns) == 1
        assert conversation.has_queued_messages()

    def test_an_idle_conversation_has_no_queued_messages(self) -> None:
        """A conversation that has been sent nothing has nothing queued."""
        assert not AIConversation().has_queued_messages()


class TestMessagesThatDoNotInterrupt:
    """Tests for queued messages that wait for the AI's next step rather than interrupting it."""

    def test_a_report_does_not_refuse_the_next_authorization(self) -> None:
        """A tool authorization still reaches the user while a non-interrupting message is queued."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> bool:
            await conversation.submit_message(None, "start")
            await conversation.submit_message("Helper", "report", interrupts=False)
            return await _ask(conversation)

        assert asyncio.run(run()) is True

    def test_a_user_message_refuses_the_next_authorization(self) -> None:
        """A message from the user queued mid-turn is read before any further tool runs."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> bool:
            await conversation.submit_message(None, "start")
            await conversation.submit_message(None, "stop, do something else")
            return await _ask(conversation)

        assert asyncio.run(run()) is False

    def test_a_report_keeps_the_standing_approval(self) -> None:
        """A non-interrupting message leaves the user's standing approval for the turn in place."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "start")
            conversation.set_auto_approve_file_changes(True)
            await conversation.submit_message("Helper", "report", interrupts=False)

        asyncio.run(run())

        assert conversation.auto_approve_file_changes()

    def test_a_user_message_ends_the_standing_approval(self) -> None:
        """A message from the user queued mid-turn ends the standing approval given for the turn."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "start")
            conversation.set_auto_approve_file_changes(True)
            await conversation.submit_message(None, "change of plan")

        asyncio.run(run())

        assert not conversation.auto_approve_file_changes()


class TestReadingQueuedMessages:
    """Tests for the message the AI reads when queued messages are delivered."""

    def test_messages_from_one_sender_keep_its_name(self) -> None:
        """Queued messages from a single sender are delivered under that sender's name."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "start")
            await conversation.submit_message("Helper", "first", interrupts=False)
            await conversation.submit_message("Helper", "second", interrupts=False)
            await conversation._handle_pending_user_messages()  # pylint: disable=protected-access

        asyncio.run(run())

        delivered = conversation.get_conversation_history().get_messages()[-1]
        assert delivered.content == "first\n\nsecond"
        assert delivered.user_name == "Helper"
        assert not conversation.has_queued_messages()

    def test_messages_from_several_senders_name_none(self) -> None:
        """Queued messages from more than one sender are delivered without naming a sender."""
        conversation, _turns = _conversation_with_stub_turns()

        async def run() -> None:
            await conversation.submit_message(None, "start")
            await conversation.submit_message("Helper A", "first", interrupts=False)
            await conversation.submit_message("Helper B", "second", interrupts=False)
            await conversation._handle_pending_user_messages()  # pylint: disable=protected-access

        asyncio.run(run())

        delivered = conversation.get_conversation_history().get_messages()[-1]
        assert delivered.user_name is None
