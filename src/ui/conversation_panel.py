import os
from collections.abc import Callable
from typing import Any

from conversation_dag.conversation_dag import ConversationDag
from mindspace.mindspace import Mindspace
from user.user_file_sort_order import UserFileSortOrder
from user.user_settings import UserSettings

from ui.ui_file_watcher import UIFileWatcher


CONVERSATION_SUFFIX = ".conv"


def _created(path: str) -> float:
    """Return when a file was made, or the nearest the file system records."""
    status = os.stat(path)
    return float(getattr(status, "st_birthtime", status.st_ctime))



def conversation_file(mindspace: Mindspace, path: str) -> str:
    """
    Return a conversation tab's file as the Conversations panel names it, so the panel can mark it.

    Args:
        mindspace: The open mindspace.
        path: The tab's path.

    Returns:
        The path relative to the conversations folder, with "/" between its
        parts, or "" if it is not a conversation file in that folder.
    """
    if not path.endswith(CONVERSATION_SUFFIX) or not mindspace.has_mindspace():
        return ""

    root = os.path.realpath(mindspace.conversations_dir())
    absolute = os.path.realpath(path)
    if os.path.commonpath([absolute, root]) != root:
        return ""

    return os.path.relpath(absolute, root).replace(os.sep, "/")

class ConversationPanel:
    """
    Sends the window the mindspace's conversations, as the Qt desktop's Conversations panel shows them.

    Conversations are shown in their folders, by name without the .conv suffix,
    and a conversation delegated from another is shown beneath it rather than
    in its folder.  Folders come first, then conversations newest first,
    unless the user sorts files alphabetically, when conversations still come
    newest first, before folders, as the Qt desktop sorts them.  Pinned
    conversations and folders are also sent apart, for the Pinned section; a
    pinned conversation is left out of its folder, while a pinned folder stays
    in place too.  The tree is sent again whenever a folder in it changes.
    """

    def __init__(
        self,
        mindspace: Mindspace,
        file_watcher: UIFileWatcher,
        user_settings: Callable[[], UserSettings],
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        """
        Prepare the panel.

        Args:
            mindspace: The mindspace model.
            file_watcher: Watches the conversations folders.
            user_settings: Returns the user's settings, which say how conversations are sorted.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._file_watcher = file_watcher
        self._user_settings = user_settings
        self._send = send
        self._watched: set[str] = set()

    def start(self) -> None:
        """Send the conversations, and again whenever they change."""
        self._refresh()

    def stop(self) -> None:
        """Stop watching the conversations folders."""
        for folder in self._watched:
            self._file_watcher.unwatch_file(folder, self._on_changed)

        self._watched = set()

    def resend(self) -> None:
        """Send the conversations again, as after the user changes how they are sorted."""
        if self._watched:
            self._refresh()

    def _on_changed(self, _path: str) -> None:
        """Send the tree again when a conversations folder changes."""
        self._refresh()

    def _refresh(self) -> None:
        """Watch every conversations folder, and send the tree of conversations."""
        root = os.path.realpath(self._mindspace.ensure_mindspace_dir(self._mindspace.conversations_rel_path()))
        folders = {root}
        for parent, names, _files in os.walk(root):
            folders.update(os.path.join(parent, name) for name in names)

        for folder in self._watched - folders:
            self._file_watcher.unwatch_file(folder, self._on_changed)

        for folder in folders - self._watched:
            self._file_watcher.watch_file(folder, self._on_changed)

        self._watched = folders
        dag = ConversationDag(root)
        resolved = [os.path.realpath(path) for path in self._mindspace.pinned_root_paths()]
        pinned_roots = [path for path in resolved if os.path.commonpath([path, root]) == root and path != root]
        lifted = {path for path in pinned_roots if os.path.isfile(path)}
        pinned = [
            self._node(path, root, True, self._folder(dag, root, path, set())) if os.path.isdir(path)
            else self._conversation(dag, root, path, set(), True)
            for path in pinned_roots
        ]
        self._send({"type": "conversations", "pinned": pinned, "tree": self._folder(dag, root, root, lifted)})

    def _folder(self, dag: ConversationDag, root: str, folder: str, lifted: set[str]) -> list[dict[str, Any]]:
        """
        Return a folder's conversations and folders.

        Conversations shown beneath another are left out, as are pinned ones,
        which are shown in the Pinned section instead.
        """
        nodes = []
        try:
            entries = list(os.scandir(folder))

        except OSError:
            return []

        for entry in entries:
            path = os.path.normpath(entry.path)
            if entry.is_dir():
                nodes.append((0.0, self._node(path, root, True, self._folder(dag, root, path, lifted))))

            elif entry.name.endswith(CONVERSATION_SUFFIX) and path not in lifted and not dag.get_parent_paths(path):
                nodes.append((_created(path), self._conversation(dag, root, path, set(), True)))

        if self._user_settings().file_sort_order == UserFileSortOrder.ALPHABETICAL:
            nodes.sort(key=lambda pair: (-pair[0], pair[1]["name"].lower()))

        else:
            nodes.sort(key=lambda pair: (not pair[1]["is_dir"], -pair[0], pair[1]["name"].lower()))

        return [node for _created_at, node in nodes]

    def _conversation(
        self,
        dag: ConversationDag,
        root: str,
        path: str,
        above: set[str],
        top: bool,
    ) -> dict[str, Any]:
        """
        Return a conversation with the conversations delegated from it beneath it.

        Only a conversation shown at the top of its folder can be pinned: one
        delegated from another stays with it.
        """
        children = [
            self._conversation(dag, root, child, above | {path}, False)
            for child in sorted(dag.get_children(path))
            if child not in above and child != path and os.path.isfile(child)
        ]
        node = self._node(path, root, False, children)
        node["can_pin"] = top and self._mindspace.can_pin_path(path)
        return node

    def _node(self, path: str, root: str, is_dir: bool, children: list[dict[str, Any]]) -> dict[str, Any]:
        """
        Return a node of the tree: its name, its path relative to the conversations folder, what is beneath it,
        and whether it is pinned, itself or by a folder it is in.
        """
        name = os.path.basename(path)
        return {
            "name": name if is_dir else name.removesuffix(CONVERSATION_SUFFIX),
            "path": os.path.relpath(path, root).replace(os.sep, "/"),
            "is_dir": is_dir,
            "children": children,
            "pinned": self._mindspace.is_effectively_pinned(path),
            "can_pin": is_dir,
        }
