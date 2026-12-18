import { showMenu } from "./menu.ts";
import { actorLabel, journalBuckets, nameOf } from "./panels.ts";
import type { JournalMessage, JournalRow } from "./protocol.ts";

/**
 * What the Journal panel asks of Humbug.
 */
export interface JournalPanelActions {
  act(action: "view" | "compare" | "revert" | "restore", sequence: number): void;
}

function when(timestamp: string): string {
  const date = new Date(timestamp);
  return Number.isNaN(date.getTime()) ? timestamp : date.toLocaleString();
}

/**
 * The Journal panel: the changes made to the mindspace's files, newest first, which can be looked at and undone.
 *
 * A click compares the file now with the change; the menu also shows the
 * version the change left, reverts the change, or restores every file to how
 * it was just after the change.  Humbug asks before it undoes anything.
 */
export class JournalPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly actions: JournalPanelActions;

  constructor(actions: JournalPanelActions) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "panel";
    this.list = document.createElement("div");
    this.list.className = "panel-list";
    this.element.append(this.list);
  }

  receive(message: JournalMessage): void {
    const rows: HTMLElement[] = [];
    for (const bucket of journalBuckets(message.entries, new Date())) {
      const heading = document.createElement("div");
      heading.className = "panel-heading";
      heading.textContent = bucket.heading;
      rows.push(heading, ...bucket.entries.map((entry) => this.drawRow(entry)));
    }

    if (message.older > 0) {
      const older = document.createElement("div");
      older.className = "panel-empty";
      older.textContent = `${message.older} older changes are not shown.`;
      rows.push(older);
    }

    if (rows.length === 0) {
      const empty = document.createElement("div");
      empty.className = "panel-empty";
      empty.textContent = "No changes have been recorded.";
      rows.push(empty);
    }

    this.list.replaceChildren(...rows);
  }

  /** Forget what the panel showed of the mindspace that was open. */
  reset(): void {
    this.list.replaceChildren();
  }

  private drawRow(entry: JournalRow): HTMLElement {
    const item = document.createElement("div");
    item.className = "file-row journal-row";
    item.style.paddingLeft = "16px";
    const lines = [entry.path, `${entry.operation} · ${actorLabel(entry.actor)} · ${when(entry.timestamp)}`];
    if (entry.conversation !== "") {
      lines.push(`conversation ${entry.conversation}`);
    }

    if (!entry.revertable) {
      lines.push("this change cannot be reverted");
    }

    item.title = lines.join("\n");
    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = nameOf(entry.path);
    const detail = document.createElement("span");
    detail.className = "journal-detail";
    detail.textContent = `${entry.operation} · ${actorLabel(entry.actor)}`;
    item.append(name, detail);
    const file = !entry.is_directory;
    item.addEventListener("click", () => {
      if (file) {
        this.actions.act("compare", entry.sequence);
      }
    });
    item.addEventListener("contextmenu", (event) => {
      showMenu(event, [
        { label: "Compare with Current", action: file ? () => this.actions.act("compare", entry.sequence) : null },
        {
          label: "View This Version",
          action: file && entry.operation !== "delete" ? () => this.actions.act("view", entry.sequence) : null,
        },
        { label: "Revert This Change…", action: entry.revertable ? () => this.actions.act("revert", entry.sequence) : null },
        { label: "Restore to This Point…", action: () => this.actions.act("restore", entry.sequence) },
      ]);
    });
    return item;
  }
}
