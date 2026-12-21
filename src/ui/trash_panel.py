import os
from collections.abc import Callable
from typing import Any

from conversation_dag import first_user_prompt
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from mindspace.trash_manifest import TrashEntry, strip_trash_prefix

from ui.ui_file_watcher import UIFileWatcher
from ui.ui_tabs import UITabs


PROMPT_CHARACTERS = 300


class TrashPanel:
    """
    Sends the window what is in the mindspace's trash, and restores or destroys it.

    A trashed conversation is described by the opening of its first prompt,
    which is usually how a conversation whose name was never changed is
    recognised.  Deleting forever and emptying the trash ask the window to
    confirm first.  A tab showing a trashed conversation follows it when it is
    restored and closes when it is destroyed.
    """

    def __init__(
        self,
        mindspace: Mindspace,
        file_watcher: UIFileWatcher,
        tabs: UITabs,
        send: Callable[[dict[str, Any]], None],
    ) -> None:
        """
        Prepare the panel.

        Args:
            mindspace: The mindspace model.
            file_watcher: Watches the trash folder.
            tabs: Opens trashed conversations, and the tabs restoring or destroying affects.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._file_watcher = file_watcher
        self._tabs = tabs
        self._send = send
        self._watched = ""
        self._prompts: dict[str, tuple[tuple[int, int], str]] = {}

    def start(self) -> None:
        """Send what is in the trash, and again whenever it changes."""
        self._watched = self._mindspace.trash_dir()
        self._file_watcher.watch_file(self._watched, self._on_changed)
        self.resend()

    def stop(self) -> None:
        """Stop watching the trash."""
        if self._watched:
            self._file_watcher.unwatch_file(self._watched, self._on_changed)
            self._watched = ""

        self._prompts.clear()

    def _on_changed(self, _path: str) -> None:
        """Send the trash again when its folder changes."""
        self.resend()

    def resend(self) -> None:
        """Send what is in the trash, newest first."""
        self._send({"type": "trash", "entries": [self._entry(entry) for entry in self._mindspace.list_trashed()]})

    def _entry(self, entry: TrashEntry) -> dict[str, Any]:
        """Describe a trashed item as the panel shows it."""
        path = self._trash_path(entry.trash_name)
        is_conversation = not entry.is_dir and entry.trash_name.endswith(".conv")
        return {
            "name": entry.trash_name,
            "title": os.path.basename(entry.original_path) if entry.original_path else strip_trash_prefix(entry.trash_name),
            "location": os.path.dirname(entry.original_path) if entry.original_path else None,
            "deleted_at": entry.deleted_at,
            "is_dir": entry.is_dir,
            "is_conversation": is_conversation,
            "prompt": self._prompt(path) if is_conversation else "",
        }

    def _prompt(self, path: str) -> str:
        """
        Return the opening of a trashed conversation's first prompt, or "" if it has none.

        The prompt is kept against the file's modification time and size, so
        the trash is not read again each time it is listed.
        """
        try:
            stat_info = os.stat(path)

        except OSError:
            return ""

        version = (stat_info.st_mtime_ns, stat_info.st_size)
        cached = self._prompts.get(path)
        if cached is not None and cached[0] == version:
            return cached[1]

        prompt = " ".join((first_user_prompt(path) or "").split())
        if len(prompt) > PROMPT_CHARACTERS:
            prompt = prompt[:PROMPT_CHARACTERS] + "…"

        self._prompts[path] = (version, prompt)
        return prompt

    def _trash_path(self, trash_name: str) -> str:
        """
        Return where a trashed item is, refusing a name that is not one of the trash's own items.

        Raises:
            ValueError: If the name is not an item's name in the trash folder.
        """
        if trash_name in ("", ".", "..") or "/" in trash_name or "\\" in trash_name:
            raise ValueError(f"There is nothing called {trash_name!r} in the trash")

        return os.path.join(os.path.realpath(self._mindspace.trash_dir()), trash_name)

    def act(self, action: str, trash_name: str, ephemeral: bool, confirmed: bool) -> None:
        """
        Open, restore or delete forever a trashed item, or empty the trash, as the user asked.

        Args:
            action: "open", "restore", "delete" or "empty".
            trash_name: The item's name in the trash; ignored when emptying it.
            ephemeral: For "open", whether the tab closes when another opens in its column.
            confirmed: Whether the user has confirmed deleting forever or emptying the trash.

        Raises:
            ValueError: If the action is unknown, the item is not in the trash, or it cannot be restored.
        """
        if action not in ("open", "restore", "delete", "empty"):
            raise ValueError(f"Unknown trash action: {action}")

        if action == "empty":
            if not confirmed:
                self._send({"type": "trash_confirm", "action": "empty", "name": "", "title": ""})
                return

            for entry in self._mindspace.list_trashed():
                self._tabs.close_for_path(self._trash_path(entry.trash_name))

            self._mindspace.empty_trash()

        else:
            path = self._trash_path(trash_name)
            if not os.path.lexists(path):
                raise ValueError(f"{strip_trash_prefix(trash_name)} is no longer in the trash")

            if action == "open":
                if not trash_name.endswith(".conv") or not os.path.isfile(path):
                    raise ValueError(f"{strip_trash_prefix(trash_name)} is not a conversation")

                self._tabs.open_trashed_conversation(path, strip_trash_prefix(trash_name), ephemeral)
                return

            if action == "restore":
                try:
                    restored = self._mindspace.restore_trashed(trash_name)

                except MindspaceError as e:
                    raise ValueError(str(e)) from e

                self._tabs.follow_rename(path, os.path.realpath(restored))

            else:
                if not confirmed:
                    self._send({
                        "type": "trash_confirm", "action": "delete", "name": trash_name,
                        "title": strip_trash_prefix(trash_name),
                    })
                    return

                self._tabs.close_for_path(path)
                self._mindspace.purge_trashed(path)

        self.resend()
