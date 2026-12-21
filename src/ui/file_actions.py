import os
import shutil
import uuid
from collections.abc import Callable
from typing import Any

from mindspace.journal_entry import JournalActor, JournalEntry
from mindspace.mindspace import Mindspace
from mindspace.mindspace_error import MindspaceError
from mindspace.mindspace_log_level import MindspaceLogLevel

from ui.conversation_actions import duplicate_name
from ui.ui_tabs import UITabs


def _check_name(name: Any) -> str:
    """
    Return a name the user typed for a file or folder, or say why it cannot be one.

    Raises:
        ValueError: If the name is empty, or names a different folder.
    """
    name = name.strip() if isinstance(name, str) else ""
    if not name or name in (".", "..") or "/" in name or "\\" in name:
        raise ValueError(f"{name!r} cannot be used as a name")

    return name


class FileActions:
    """
    Makes, renames, duplicates, moves and deletes the mindspace's files and folders, as the Qt desktop's Files panel does,
    and copies in files and folders dragged in from outside Humbug.

    Every change is recorded in the change journal before it is made, and the
    record is cancelled if the change then fails, so the Journal panel can undo
    it: a new file or folder is recorded as a creation, a file's rename, move or
    duplicate as the writes and removal it amounts to, and a deletion through
    `Mindspace.remove_path`.  A folder's rename or move is not recorded, as the
    journal records files, not folders' names.  Only an empty folder can be
    deleted.  Deleting, moving, and changing a file's extension ask the window
    to confirm first.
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

    def act(self, action: str, path: str, data: dict[str, Any]) -> None:
        """
        Carry out an action on a file or folder.

        Args:
            action: "new_file", "new_folder", "rename", "duplicate", "delete", "move" or "copy_in".
            path: The file or folder, relative to the mindspace with "/" between names; "" for the mindspace itself.
            data: The rest of the message: a "name" for a new item or a rename, the "target"
                folder of a move, the full paths of the "sources" copied in, and "confirmed".

        Raises:
            ValueError: If the action cannot be done.
        """
        absolute = self._resolve(path)
        confirmed = data.get("confirmed") is True
        if action == "copy_in":
            sources = data.get("sources")
            if not os.path.isdir(absolute):
                raise ValueError("Files and folders can only be copied into a folder")

            if not isinstance(sources, list) or not all(isinstance(source, str) and os.path.isabs(source) for source in sources):
                raise ValueError("Copying in needs the files' full paths")

            for source in sources:
                self._copy_in(source, absolute)

        elif action in ("new_file", "new_folder"):
            if not os.path.isdir(absolute):
                raise ValueError("Files and folders can only be made in a folder")

            self._create(os.path.join(absolute, _check_name(data.get("name"))), action == "new_folder")

        elif absolute == os.path.realpath(self._mindspace.mindspace_path()):
            raise ValueError("The mindspace itself cannot be renamed, duplicated or deleted here")

        elif action == "rename":
            self._rename(absolute, path, _check_name(data.get("name")), confirmed)

        elif action == "duplicate":
            self._duplicate(absolute)

        elif action == "delete":
            self._delete(absolute, path, confirmed)

        elif action == "move":
            target = data.get("target")
            if not isinstance(target, str):
                raise ValueError("A move needs the folder to move to")

            self._move(absolute, path, target, confirmed)

        else:
            raise ValueError(f"Unknown file action: {action}")

    def _resolve(self, path: str) -> str:
        """
        Return the absolute path of something in the mindspace, refusing what is outside it or in .humbug.

        Raises:
            ValueError: If the path is outside the mindspace, in .humbug, or does not exist.
        """
        try:
            absolute, _relative = self._mindspace.resolve_tool_path(
                os.path.join(self._mindspace.mindspace_path(), *[part for part in path.split("/") if part])
            )

        except MindspaceError as e:
            raise ValueError(str(e)) from e

        if not os.path.exists(absolute):
            raise ValueError(f"{path or 'The mindspace'} does not exist")

        return absolute

    def _cancel(self, entries: list[JournalEntry]) -> None:
        """Cancel the journal's records of a change that did not happen."""
        if entries:
            pending: list[JournalEntry | None] = list(entries)
            self._mindspace.file_journal().void_entries(pending)

    def _create(self, target: str, is_folder: bool) -> None:
        """Make an empty file or a folder, recorded as a creation, and open a new file in an editor."""
        if os.path.lexists(target):
            raise ValueError(f"{os.path.basename(target)} already exists")

        # A folder is recorded as a creation, and a file as a write of its empty
        # content, which is what lets undoing it check the file is still empty.
        scope = self._mindspace.journal_target(target)
        entry = None
        if scope is not None:
            journal, relative = scope
            entry = (
                journal.record_creation(target, relative, JournalActor.HUMAN, "", is_directory=True) if is_folder
                else journal.record_write(target, relative, b"", JournalActor.HUMAN, "")
            )

        recorded = [] if entry is None else [entry]
        try:
            if is_folder:
                os.mkdir(target)

            else:
                with open(target, "x", encoding="utf-8"):
                    pass

        except OSError as e:
            self._cancel(recorded)
            raise ValueError(f"Could not make {os.path.basename(target)}: {e}") from e

        kind = "folder" if is_folder else "file"
        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User created {kind} '{target}'")
        if not is_folder:
            self._tabs.open_path(target, "editor", False)

    def _rename(self, absolute: str, path: str, name: str, confirmed: bool) -> None:
        """Rename a file or folder in its folder, confirming first a change to a file's extension."""
        target = os.path.join(os.path.dirname(absolute), name)
        if target == absolute:
            return

        # A name differing only in case is the same file on a disk that ignores case.
        if os.path.lexists(target) and not os.path.samefile(target, absolute):
            raise ValueError(f"{name} already exists")

        is_file = os.path.isfile(absolute)
        old_extension = os.path.splitext(absolute)[1].lower()
        new_extension = os.path.splitext(name)[1].lower()
        if is_file and old_extension != new_extension and not confirmed:
            self._send({
                "type": "file_confirm", "action": "rename", "path": path, "name": name,
                "old_extension": old_extension, "new_extension": new_extension,
            })
            return

        try:
            self._relocate(absolute, target)

        except OSError as e:
            raise ValueError(f"Could not rename {os.path.basename(absolute)}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User renamed '{absolute}' to '{target}'")

    def _relocate(self, absolute: str, target: str) -> None:
        """
        Give a file or folder a new path, recorded in the journal, and the tabs showing it the new path.

        Raises:
            OSError: If the file or folder could not be moved; nothing is recorded then.
        """
        recorded: list[JournalEntry] = []
        old_scope, new_scope = self._mindspace.journal_target(absolute), self._mindspace.journal_target(target)
        if os.path.isfile(absolute) and old_scope is not None and new_scope is not None:
            # A rename is a write of the new path and a removal of the old,
            # grouped so that one is never undone without the other.
            journal = old_scope[0]
            group = uuid.uuid4().hex
            for entry in (
                journal.record_write_from_path(target, new_scope[1], absolute, JournalActor.HUMAN, "", group),
                journal.record_removal(absolute, old_scope[1], JournalActor.HUMAN, "", group),
            ):
                if entry is not None:
                    recorded.append(entry)

        try:
            shutil.move(absolute, target)

        except OSError:
            self._cancel(recorded)
            raise

        self._tabs.follow_rename(absolute, target)

    def _copy_in(self, source: str, folder: str) -> None:
        """
        Copy a file or folder from anywhere on the machine into a folder of the mindspace, recorded in the journal.

        A folder is recorded as the creation of each folder in it and the write of
        each file, in one group, so the Journal panel undoes the copy as a whole.
        Nothing is copied over something already there, nor a folder into itself.
        """
        source = os.path.realpath(source)
        name = os.path.basename(source)
        target = os.path.join(folder, name)
        if not os.path.exists(source):
            raise ValueError(f"{name or source} does not exist")

        if os.path.lexists(target):
            raise ValueError(f"{name} already exists in {os.path.basename(folder)}")

        if os.path.isdir(source) and (folder == source or folder.startswith(source + os.sep)):
            raise ValueError(f"{name} cannot be copied into itself")

        group = uuid.uuid4().hex
        recorded: list[JournalEntry] = []
        for created, content, is_directory in _copied_paths(source, target):
            scope = self._mindspace.journal_target(created)
            if scope is None:
                continue

            journal, relative = scope
            entry = (
                journal.record_creation(created, relative, JournalActor.HUMAN, "", group, is_directory=True) if is_directory
                else journal.record_write_from_path(created, relative, content, JournalActor.HUMAN, "", group)
            )
            if entry is not None:
                recorded.append(entry)

        try:
            if os.path.isdir(source):
                shutil.copytree(source, target, symlinks=True)

            else:
                shutil.copy2(source, target)

        except (OSError, shutil.Error) as e:
            self._cancel(recorded)
            raise ValueError(f"Could not copy {name}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User copied '{source}' into '{target}'")

    def _move(self, absolute: str, path: str, target_folder: str, confirmed: bool) -> None:
        """Move a file or folder into another folder of the mindspace, after the window confirms."""
        folder = self._resolve(target_folder)
        if not os.path.isdir(folder):
            raise ValueError("Files and folders can only be moved into a folder")

        name = os.path.basename(absolute)
        if os.path.dirname(absolute) == folder:
            return

        if folder == absolute or folder.startswith(absolute + os.sep):
            raise ValueError(f"{name} cannot be moved into itself")

        target = os.path.join(folder, name)
        if os.path.lexists(target):
            raise ValueError(f"{name} already exists in {os.path.basename(folder) or target_folder}")

        if not confirmed:
            self._send({
                "type": "file_confirm", "action": "move", "path": path, "target": target_folder, "name": name,
                "kind": "folder" if os.path.isdir(absolute) else "file",
            })
            return

        try:
            self._relocate(absolute, target)

        except OSError as e:
            raise ValueError(f"Could not move {name}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User moved '{absolute}' to '{target}'")

    def _duplicate(self, absolute: str) -> None:
        """Copy a file beside itself, named as the Qt desktop names a copy."""
        if not os.path.isfile(absolute):
            raise ValueError("Only a file can be duplicated")

        folder = os.path.dirname(absolute)
        stem, extension = os.path.splitext(os.path.basename(absolute))
        copy = duplicate_name(stem, lambda candidate: os.path.lexists(os.path.join(folder, candidate + extension)))
        target = os.path.join(folder, copy + extension)
        scope = self._mindspace.journal_target(target)
        entry = None if scope is None else scope[0].record_write_from_path(
            target, scope[1], absolute, JournalActor.HUMAN, ""
        )
        recorded = [] if entry is None else [entry]
        try:
            shutil.copy2(absolute, target)

        except (OSError, shutil.Error) as e:
            self._cancel(recorded)
            raise ValueError(f"Could not duplicate {os.path.basename(absolute)}: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"Human duplicated file: '{absolute}' -> '{target}'")

    def _delete(self, absolute: str, path: str, confirmed: bool) -> None:
        """Delete a file or an empty folder, recorded in the journal, after the window confirms."""
        if os.path.isdir(absolute) and os.listdir(absolute):
            raise ValueError("Cannot delete folder: folder is not empty.")

        if not confirmed:
            self._send({
                "type": "file_confirm", "action": "delete", "path": path, "name": os.path.basename(absolute),
                "kind": "folder" if os.path.isdir(absolute) else "file",
            })
            return

        # The tabs showing the path are closed first, as a tab watching a missing
        # file would report a change the user did not make.
        self._tabs.close_for_path(absolute)
        try:
            self._mindspace.remove_path(absolute, JournalActor.HUMAN)

        except MindspaceError as e:
            raise ValueError(f"Could not delete file: {e}") from e

        self._mindspace.add_interaction(MindspaceLogLevel.INFO, f"User deleted '{absolute}'")


def _copied_paths(source: str, target: str) -> list[tuple[str, str, bool]]:
    """
    Return each path a copy of a file or folder makes, with what it is copied from and whether it is a folder.

    Folders come before what is in them.  A link is copied as a link, which is
    not a file's content, so it is left out.
    """
    if not os.path.isdir(source):
        return [(target, source, False)]

    paths: list[tuple[str, str, bool]] = []
    for here, folders, files in os.walk(source):
        made = os.path.join(target, os.path.relpath(here, source))
        paths.append((os.path.normpath(made), here, True))
        folders[:] = [each for each in folders if not os.path.islink(os.path.join(here, each))]
        for each in files:
            if not os.path.islink(os.path.join(here, each)):
                paths.append((os.path.join(made, each), os.path.join(here, each), False))

    return paths
