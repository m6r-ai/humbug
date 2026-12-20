import glob
import os
from collections.abc import Callable
from typing import Any

from mindspace.file_journal import FileJournal, JournalPurgeResult
from mindspace.journal_entry import JournalEntry
from mindspace.journal_index import JournalIndex
from mindspace.journal_reversal import JournalRevertResult
from mindspace.mindspace import Mindspace

from ui.ui_file_watcher import UIFileWatcher
from ui.ui_tabs import UITabs


MAX_ROWS = 500


def replaced_version_available(entry: JournalEntry) -> bool:
    """
    Return True when a change replaced a version the journal or the trash still holds, as the Qt desktop decides it.

    A creation replaced nothing, and a folder has no content to show.
    """
    if entry.pre_image_is_directory:
        return False

    if entry.pre_image_trash is not None:
        return True

    return entry.existed_before and entry.pre_image_hash is not None


def _revert_message(result: JournalRevertResult) -> str:
    """Say what a reversal did: how many paths it restored, and why any could not be."""
    lines = [f"Reverted {len(result.reverted_paths())} of {len(result.outcomes)} files."]
    lines.extend(
        f"{outcome.path} — {outcome.status.value}" + (f": {outcome.detail}" if outcome.detail else "")
        for outcome in result.failed_outcomes()
    )
    return "\n".join(lines)


class JournalPanel:
    """
    Sends the window the newest changes the change journal recorded, and acts on them.

    The newest 500 entries are sent, newest first, with a count of the older
    ones.  New entries are read as the journal grows; a purge or a cancelled
    entry makes the panel read the journal again, since what it holds is then
    out of date.  Reverting asks the window to confirm first, with the number of
    entries the reversal would undo.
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
            file_watcher: Watches the journal's files.
            tabs: Opens the tabs the panel's actions show.
            send: Sends a message to the window.
        """
        self._mindspace = mindspace
        self._file_watcher = file_watcher
        self._tabs = tabs
        self._send = send
        self._entries: list[JournalEntry] = []
        self._count = 0
        self._last_sequence = 0
        self._watched: list[str] = []

    def start(self) -> None:
        """Send the newest entries, and again whenever the journal changes."""
        self._watch()
        self._reload()

    def stop(self) -> None:
        """Stop watching the journal."""
        for path in self._watched:
            self._file_watcher.unwatch_file(path, self._on_changed)

        self._watched = []

    def act(self, action: str, sequence: int, confirmed: bool) -> None:
        """
        View, compare, revert, restore to or forget an entry, as the user asked, as the Qt desktop's Journal panel does.

        Args:
            action: "view" opens the content the entry left, and "view_replaced"
                the content it replaced; "compare" opens a diff of the file now
                against what it replaced; "revert" undoes the entry and the
                entries made with it; "restore" undoes every entry after it;
                "forget_through" forgets the entry and every one before it, and
                "forget_all" every entry, whatever the sequence.
            sequence: The entry.
            confirmed: Whether the user has confirmed a revert, restore or forgetting.

        Raises:
            ValueError: If there is no such entry, or the action cannot be done to it.
        """
        if action == "forget_all":
            self._forget(action, 0, "", len(self._journal().all_entries()), confirmed, self._mindspace.purge_whole_journal)
            return

        found = self._journal().entries_from(sequence, 1)
        if not found or found[0].sequence != sequence:
            raise ValueError("That change is no longer in the journal")

        entry = found[0]
        if action == "view":
            self._view(entry)
            return

        if action == "view_replaced":
            self._view_replaced(entry)
            return

        if action == "forget_through":
            count = sum(1 for other in self._journal().all_entries() if other.sequence <= sequence)
            self._forget(action, sequence, entry.path, count, confirmed, lambda: self._mindspace.purge_journal_through(sequence))
            return

        if action == "compare":
            if entry.post_image_is_directory:
                raise ValueError(f"{entry.path} is a folder, which has nothing to compare")

            self._tabs.open_diff(entry.path, True, journal_sequence=entry.sequence)
            return

        if action == "revert":
            entries = (
                [other for other in self._journal().all_entries() if other.group == entry.group]
                if entry.group else [entry]
            )

        elif action == "restore":
            entries = self._journal().entries_after(sequence)
            if not entries:
                raise ValueError("Nothing has changed since that change")

        else:
            raise ValueError(f"Unknown journal action: {action}")

        if not confirmed:
            self._send({
                "type": "journal_confirm", "action": action, "sequence": sequence,
                "path": entry.path, "count": len(entries),
            })
            return

        result = self._mindspace.revert_journal_entries(entries)
        self._send({"type": "journal_result", "message": _revert_message(result)})
        self._reload()

    def _forget(
        self, action: str, sequence: int, path: str, count: int, confirmed: bool, purge: Callable[[], JournalPurgeResult]
    ) -> None:
        """Ask the window to confirm forgetting changes, or forget them and say what was reclaimed."""
        if not confirmed:
            self._send({"type": "journal_confirm", "action": action, "sequence": sequence, "path": path, "count": count})
            return

        result = purge()
        self._send({
            "type": "journal_result",
            "message": f"Forgot {result.entries_dropped} change(s) and reclaimed {result.bytes_reclaimed / (1024 * 1024):.0f} MB.",
        })
        self._reload()

    def _view_replaced(self, entry: JournalEntry) -> None:
        """Open the text a change replaced, in a read-only editor."""
        if not replaced_version_available(entry):
            raise ValueError(f"That change to {entry.path} replaced no content the journal keeps")

        data = self._mindspace.journal_pre_image(entry)
        if data is None:
            raise ValueError(f"The content {entry.path} held before that change is no longer kept")

        try:
            text = data.decode("utf-8")

        except UnicodeDecodeError as e:
            raise ValueError(f"{entry.path} was not text, so this window cannot show that version") from e

        self._tabs.open_text_version(entry.path, text, True)

    def _view(self, entry: JournalEntry) -> None:
        """Open the text a change left, in a read-only editor."""
        if entry.post_image_is_directory or entry.post_image_hash is None:
            raise ValueError(f"No content was kept for {entry.path} after that change")

        data = self._journal().post_image(entry)
        if data is None:
            raise ValueError(f"The content {entry.path} held after that change is no longer kept")

        try:
            text = data.decode("utf-8")

        except UnicodeDecodeError as e:
            raise ValueError(f"{entry.path} is not text, so this window cannot show that version") from e

        self._tabs.open_text_version(entry.path, text, True)

    def _journal(self) -> FileJournal:
        """Return the open mindspace's change journal."""
        return self._mindspace.file_journal()

    def _watch(self) -> None:
        """Watch the journal's folder, for a new segment, and its newest segment, for new entries."""
        folder = self._mindspace.journal_dir()
        segments = sorted(glob.glob(os.path.join(folder, f"{JournalIndex.SEGMENT_PREFIX}*{JournalIndex.SEGMENT_SUFFIX}")))
        wanted = [folder] + segments[-1:]
        if wanted == self._watched:
            return

        self.stop()
        for path in wanted:
            self._file_watcher.watch_file(path, self._on_changed)

        self._watched = wanted

    def _on_changed(self, _path: str) -> None:
        """Send the entries added since the last were sent, or all of them again if those held are out of date."""
        self._watch()
        journal = self._journal()
        newest = journal.newest_sequence()
        added = newest - self._last_sequence
        if added < 0:
            self._reload()
            return

        if added == 0:
            return

        new_entries = journal.entries_from(self._last_sequence + 1, added)
        if len(new_entries) < added:
            # A cancelled entry is not returned, and cancels one this panel may hold.
            self._reload()
            return

        self._entries.extend(new_entries)
        self._count += len(new_entries)
        self._entries = self._entries[-MAX_ROWS:]
        self._last_sequence = newest
        self._send_entries()

    def _reload(self) -> None:
        """Read the journal again, keeping its newest entries."""
        journal = self._journal()
        entries = journal.all_entries()
        self._count = len(entries)
        self._entries = entries[-MAX_ROWS:]
        self._last_sequence = journal.newest_sequence()
        self._send_entries()

    def _send_entries(self) -> None:
        """Send the entries held, newest first, with how many older ones there are."""
        self._send({
            "type": "journal",
            "entries": [
                {
                    "sequence": entry.sequence,
                    "path": entry.path,
                    "operation": entry.operation.value,
                    "actor": entry.actor.value,
                    "timestamp": entry.timestamp,
                    "conversation": entry.conversation,
                    "revertable": entry.is_revertable(),
                    "replaced": replaced_version_available(entry),
                    "is_directory": entry.post_image_is_directory or entry.pre_image_is_directory,
                }
                for entry in reversed(self._entries)
            ],
            "older": self._count - len(self._entries),
        })
