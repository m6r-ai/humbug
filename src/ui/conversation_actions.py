import logging
import os
from collections.abc import Callable
from typing import Any

from ai_transcript_conversation import AIConversationTranscriptError, AIConversationTranscriptHandler
from conversation_dag.conversation_dag import ConversationDag
from mindspace.mindspace import Mindspace
from mindspace.mindspace_log_level import MindspaceLogLevel

from ui.ui_tabs import UITabs


CONVERSATION_SUFFIX = ".conv"
COPY_SUFFIX = " - copy"


def duplicate_name(name: str, exists: Callable[[str], bool]) -> str:
    """
    Return the name for a copy, as the Qt desktop names it: "name - copy", then "name - copy (2)" and so on.

    A name that is already a copy's is copied from the name it was copied from,
    so a copy of "a - copy" is "a - copy (2)" rather than "a - copy - copy".

    Args:
        name: The name being copied, without a conversation's suffix.
        exists: Says whether a name is already taken.

    Returns:
        The first such name that is not taken.
    """
    core = name
    if name.endswith(COPY_SUFFIX):
        core = name[:-len(COPY_SUFFIX)]

    elif f"{COPY_SUFFIX} (" in name and name.endswith(")"):
        core = name[:name.rfind(f"{COPY_SUFFIX} (")]

    counter = 1
    while True:
        candidate = f"{core}{COPY_SUFFIX}" if counter == 1 else f"{core}{COPY_SUFFIX} ({counter})"
        if not exists(candidate):
            return candidate

        counter += 1


def _check_name(name: str) -> str:
    """
    Return a name the user typed for a conversation or folder, or say why it cannot be one.

    Raises:
        ValueError: If the name is empty, or names a different folder.
    """
    name = name.strip()
    if not name or name in (".", "..") or "/" in name or "\\" in name:
        raise ValueError(f"{name!r} cannot be used as a name")

    return name


class ConversationActions:
    """
    Pins, renames, duplicates, deletes and makes folders of conversations, as the Qt desktop's Conversations panel does.

    Paths are given relative to the conversations folder, and nothing outside it
    is ever touched.  Deleting moves to the trash, from which the Trash panel
    restores; it takes with it the conversations delegated from the
    deleted one, unless they were also delegated from one that stays, and the
    window is asked to confirm first, with the names of both.
    """

    def __init__(self, mindspace: Mindspace, tabs: UITabs, send: Callable[[dict[str, Any]], None]) -> None:
        """
        Prepare the actions.

        Args:
            mindspace: The mindspace model.
            tabs: Opens and closes the tabs the actions affect.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._tabs = tabs
        self._send = send
        self._logger = logging.getLogger("ConversationActions")

    def act(self, action: str, path: str, data: dict[str, Any]) -> None:
        """
        Carry out an action on a conversation or folder.

        Args:
            action: "pin", "unpin", "rename", "duplicate", "delete", "new_folder" or "new_conversation".
            path: The conversation or folder, relative to the conversations folder; "" for the folder itself.
            data: The rest of the message: a rename's or new folder's "name", and a delete's "confirmed".

        Raises:
            ValueError: If the action cannot be done.
        """
        absolute = self._resolve(path)
        if action in ("pin", "unpin"):
            self._pin(absolute, action == "pin")

        elif action == "rename":
            name = data.get("name")
            self._rename(absolute, name if isinstance(name, str) else "")

        elif action == "duplicate":
            self._duplicate(absolute)

        elif action == "delete":
            self._delete(absolute, path, data.get("confirmed") is True)

        elif action == "new_folder":
            name = data.get("name")
            self._new_folder(absolute, name if isinstance(name, str) else "")

        elif action == "new_conversation":
            if not os.path.isdir(absolute):
                raise ValueError("A conversation can only be started in a folder")

            self._tabs.new_conversation(None if path == "" else absolute)

        else:
            raise ValueError(f"Unknown conversation action: {action}")

    def _root(self) -> str:
        """Return the conversations folder, making it if it is missing."""
        return os.path.realpath(self._mindspace.ensure_mindspace_dir(self._mindspace.conversations_rel_path()))

    def _resolve(self, path: str) -> str:
        """Return the absolute path of a path in the conversations folder, refusing one outside it."""
        root = self._root()
        absolute = os.path.normpath(os.path.join(root, *[part for part in path.split("/") if part]))
        if os.path.commonpath([os.path.realpath(absolute), root]) != root or not os.path.exists(absolute):
            raise ValueError(f"There is no conversation or folder at {path}")

        return absolute

    def _is_conversation(self, absolute: str) -> bool:
        """Return True if a path is a conversation file."""
        return os.path.isfile(absolute) and absolute.endswith(CONVERSATION_SUFFIX)

    def _pin(self, absolute: str, pinned: bool) -> None:
        """Pin or unpin a conversation or folder, refusing to pin one delegated from another."""
        if pinned and not self._mindspace.can_pin_path(absolute):
            raise ValueError("A conversation delegated from another cannot be pinned on its own")

        self._mindspace.set_path_pinned(absolute, pinned)

    def _rename(self, absolute: str, name: str) -> None:
        """Rename a conversation, keeping its suffix, or a folder, and follow it in the tabs and pins."""
        if absolute == self._root():
            raise ValueError("The conversations folder itself cannot be renamed")

        name = _check_name(name)
        is_conversation = self._is_conversation(absolute)
        new_path = os.path.join(os.path.dirname(absolute), name + (CONVERSATION_SUFFIX if is_conversation else ""))
        if os.path.exists(new_path):
            raise ValueError(f"There is already something called {os.path.basename(new_path)}")

        try:
            os.rename(absolute, new_path)

        except OSError as e:
            raise ValueError(f"Could not rename {os.path.basename(absolute)}: {e}") from e

        self._mindspace.migrate_pinned_path(absolute, new_path)
        self._tabs.follow_rename(absolute, new_path)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human renamed file: '{absolute}' -> '{new_path}'")

    def _duplicate(self, absolute: str) -> None:
        """Copy a conversation as a new one that records where it was copied from."""
        if not self._is_conversation(absolute):
            raise ValueError("Only a conversation can be duplicated")

        folder = os.path.dirname(absolute)
        name = duplicate_name(
            os.path.basename(absolute).removesuffix(CONVERSATION_SUFFIX),
            lambda candidate: os.path.exists(os.path.join(folder, candidate + CONVERSATION_SUFFIX)),
        )
        destination = os.path.join(folder, name + CONVERSATION_SUFFIX)
        try:
            AIConversationTranscriptHandler(absolute).duplicate(destination)

        except (OSError, AIConversationTranscriptError) as e:
            raise ValueError(f"Could not duplicate {os.path.basename(absolute)}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human duplicated file: '{absolute}' -> '{destination}'")

    def _new_folder(self, parent: str, name: str) -> None:
        """Make a folder for conversations inside a folder."""
        if not os.path.isdir(parent):
            raise ValueError("A folder can only be made inside a folder")

        path = os.path.join(parent, _check_name(name))
        try:
            os.mkdir(path)

        except OSError as e:
            raise ValueError(f"Could not make the folder {name}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User created folder '{path}'")

    def _delete(self, absolute: str, path: str, confirmed: bool) -> None:
        """Move a conversation, with those delegated from it, or an empty folder, to the trash."""
        if absolute == self._root():
            raise ValueError("The conversations folder itself cannot be deleted")

        if os.path.isdir(absolute):
            if os.listdir(absolute):
                raise ValueError("Only an empty folder can be deleted")

            if not confirmed:
                self._send({"type": "conversation_confirm", "kind": "folder", "path": path, "also": [], "kept": []})
                return

            self._trash(absolute, "User deleted empty folder")
            return

        dag = ConversationDag(self._root())
        included, excluded = dag.compute_operation_scope({absolute})
        if not confirmed:
            self._send({
                "type": "conversation_confirm",
                "kind": "conversation",
                "path": path,
                "also": sorted(self._name(other) for other in included if other != os.path.normpath(absolute)),
                "kept": sorted(self._name(other) for other in excluded),
            })
            return

        for file_path in sorted(included, key=len, reverse=True):
            self._tabs.close_for_path(file_path)
            self._trash(file_path, "User deleted file")

    def _name(self, absolute: str) -> str:
        """Return a conversation's name as the panel shows it."""
        return os.path.basename(absolute).removesuffix(CONVERSATION_SUFFIX)

    def _trash(self, absolute: str, what: str) -> None:
        """Move a path to the trash, unpin it, and log it, ignoring one that has already gone."""
        try:
            self._mindspace.move_to_trash(absolute)

        except FileNotFoundError:
            return

        except OSError as e:
            raise ValueError(f"Could not delete {os.path.basename(absolute)}: {e}") from e

        self._mindspace.unpin_path_tree(absolute)
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"{what} '{absolute}'")
