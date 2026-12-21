import os
from collections.abc import Callable, Coroutine
from typing import Any

from ai import AIConversationHistory, AIMessage, AIMessageSource
from ai_transcript_conversation import AITranscriptConversation, AIConversationTranscriptError
from conversation_context.conversation_context import ConversationContext, is_displayable
from ui.attachments import Attachments
from ui.ui_tabs import UITabs


def fork_path(path: str, exists: Callable[[str], bool]) -> str:
    """
    Return where a fork of a conversation is kept, named as the Qt desktop names forks.

    A conversation "notes" forks as "notes - fork", then "notes - fork (2)" and
    so on, and a fork of a fork is named from the conversation it came from.

    Args:
        path: The conversation forked.
        exists: Whether a path is taken.

    Returns:
        A free path beside the conversation.
    """
    folder = os.path.dirname(path)
    name, extension = os.path.splitext(os.path.basename(path))
    suffix = " - fork"
    if name.endswith(suffix):
        name = name[:-len(suffix)]

    elif " - fork (" in name and name.endswith(")"):
        name = name[:name.rfind(" - fork (")]

    counter = 1
    while True:
        candidate = os.path.join(folder, f"{name}{suffix}{extension}" if counter == 1 else f"{name}{suffix} ({counter}){extension}")
        if not exists(candidate):
            return candidate

        counter += 1


class MessageActions:
    """
    What the user can do with a conversation's messages: fork from one, edit or delete from a prompt, and ask again.

    Forking, editing and deleting are the Qt desktop's.  Asking again for a
    reply, which the Qt desktop does only for a failed turn, sends the prompt
    that led to the reply again in place of the reply and what followed it.
    Each takes away messages only once the window has confirmed it with the user.
    """

    def __init__(
        self,
        tabs: UITabs,
        attachments: Attachments,
        send: Callable[[dict[str, Any]], None],
        resend: Callable[[str], None],
    ) -> None:
        """
        Prepare the actions.

        Args:
            tabs: Opens a fork in a tab.
            attachments: The files attached to each conversation's next prompt, which an edit reloads.
            send: Sends a message to the window.
            resend: Sends the window a conversation whole again, once messages are taken from it.
        """
        self._tabs = tabs
        self._attachments = attachments
        self._send = send
        self._resend = resend

    def act(self, model: ConversationContext, action: str, message_id: str, confirmed: bool) -> Coroutine[Any, Any, None] | None:
        """
        Act on one of a conversation's messages.

        Args:
            model: The conversation.
            action: "fork", "delete", "edit" or "regenerate".
            message_id: The message.
            confirmed: Whether the user has agreed to the messages it takes away.

        Returns:
            The turn to run, for an action that asks the AI again, or None.

        Raises:
            ValueError: If the message cannot be acted on so.
        """
        transcript = model.ai_transcript_conversation()
        messages = transcript.get_conversation_history().get_messages()
        index = next((position for position, message in enumerate(messages) if message.id == message_id), -1)
        if index < 0:
            raise ValueError("That message is no longer in the conversation")

        message = messages[index]
        if action == "fork":
            self._fork(model, index + (0 if message.source == AIMessageSource.USER else 1))
            return None

        if action == "regenerate":
            if message.source != AIMessageSource.AI:
                raise ValueError("Only a reply can be asked for again")

            prompt = next((position for position in range(index, -1, -1) if messages[position].source == AIMessageSource.USER), -1)
            if prompt < 0:
                raise ValueError("There is no prompt before this reply to ask again")

            return self._regenerate(model, messages, prompt, index, confirmed)

        if message.source != AIMessageSource.USER:
            raise ValueError("Only a prompt can be edited or deleted from")

        if action == "edit":
            self._edit(model, message)
            return None

        if action == "delete":
            if not confirmed:
                self._confirm(model, message_id, "delete", _shown(messages[index + 1:]))
                return None

            self.truncate(model, message_id, "Human deleted conversation from a prompt")
            return None

        raise ValueError(f"Unknown message action: {action!r}")

    def truncate(self, model: ConversationContext, message_id: str, what: str) -> None:
        """
        Take a prompt and everything after it from a conversation, stopping any turn in progress first.

        Raises:
            ValueError: If the prompt is no longer there.
        """
        if model.is_busy():
            model.cancel()

        if model.ai_transcript_conversation().truncate_to_message(message_id) is None:
            raise ValueError("That prompt is no longer in the conversation")

        model.record_interaction(what)
        self._resend(model.context_id())

    def _fork(self, model: ConversationContext, end: int) -> None:
        """Open, in a new tab, a conversation holding this one's messages before `end`, with its settings."""
        source = model.ai_transcript_conversation()
        path = fork_path(source.path(), os.path.exists)
        fork = AITranscriptConversation(path)
        fork.update_conversation_settings(source.conversation_settings())
        try:
            fork.set_conversation_history(source.fork_history(end))

        except AIConversationTranscriptError as e:
            raise ValueError(f"Could not fork the conversation: {e}") from e

        title = os.path.splitext(os.path.basename(path))[0]
        self._tabs.open_fork(path, title, fork)
        model.record_interaction(f"Human forked conversation to '{path}'")

    def _edit(self, model: ConversationContext, message: AIMessage) -> None:
        """Put a prompt and the files attached to it back in the window's input, to be changed and sent again."""
        history = model.ai_transcript_conversation().get_conversation_history()
        self._attachments.load(model.context_id(), _attached(history, message))
        self._send({
            "type": "conversation_edit", "context_id": model.context_id(), "message_id": message.id, "text": message.content,
        })

    def _regenerate(
        self, model: ConversationContext, messages: list[AIMessage], prompt: int, reply: int, confirmed: bool
    ) -> Coroutine[Any, Any, None] | None:
        """Send again the prompt that led to a reply, in place of everything from that prompt on."""
        if model.is_busy():
            raise ValueError("Wait for the reply in progress to finish, or stop it, before asking again")

        later = _shown(messages[reply + 1:])
        if later > 0 and not confirmed:
            self._confirm(model, messages[reply].id, "regenerate", later)
            return None

        files = _attached(model.ai_transcript_conversation().get_conversation_history(), messages[prompt])
        content = messages[prompt].content
        self.truncate(model, messages[prompt].id, "Human asked for a reply again")
        # Cutting the conversation keeps only the files its remaining messages refer to, so the prompt's are stored again.
        history = model.ai_transcript_conversation().get_conversation_history()
        guids = [history.add_attachment(text, name, "file") for name, text in files]
        return model.submit(content, attachment_guids=guids or None)

    def _confirm(self, model: ConversationContext, message_id: str, action: str, count: int) -> None:
        """Ask the window to confirm an action that takes messages away, saying how many shown messages follow it."""
        self._send({
            "type": "message_confirm", "context_id": model.context_id(), "message_id": message_id, "action": action, "count": count,
        })


def _attached(history: AIConversationHistory, message: AIMessage) -> list[tuple[str, str]]:
    """Return the name and text of each file attached to a message."""
    files = []
    for guid in message.attachments or []:
        attachment = history.get_attachment(guid)
        if attachment is not None:
            files.append((str(attachment["filename"]), str(attachment["content"])))

    return files


def _shown(messages: list[AIMessage]) -> int:
    """Return how many of some messages a conversation shows, which is how many the user is told an action takes away."""
    return sum(1 for message in messages if is_displayable(message))
