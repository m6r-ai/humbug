import { showMenu } from "./menu.ts";
import { actorLabel, journalBuckets, nameOf } from "./panels.ts";
import type { JournalMessage, JournalRow } from "./protocol.ts";
import { plural, t } from "./i18n.ts";

/**
 * What the Journal panel asks of Humbug.
 */
export interface JournalPanelActions {
  act(action: "view" | "view_replaced" | "compare" | "revert" | "restore" | "forget_through" | "forget_all", sequence: number): void;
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
    // Outside a row, as in the Qt desktop, the whole history can be forgotten.
    this.element.addEventListener("contextmenu", (event) => {
      showMenu(event, [{ label: t("Forget All Changes…"), action: () => this.actions.act("forget_all", 0) }]);
    });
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
      older.textContent = plural(message.older, "{count} older change is not shown.", "{count} older changes are not shown.");
      rows.push(older);
    }

    if (rows.length === 0) {
      const empty = document.createElement("div");
      empty.className = "panel-empty";
      empty.textContent = t("No changes have been recorded.");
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
      lines.push(t("conversation {conversation}", { conversation: entry.conversation }));
    }

    if (!entry.revertable) {
      lines.push(t("this change cannot be reverted"));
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
      event.stopPropagation();
      showMenu(event, [
        {
          label: t("View the Version This Change Produced"),
          action: file && entry.operation !== "delete" ? () => this.actions.act("view", entry.sequence) : null,
        },
        {
          label: t("View the Version This Change Replaced"),
          action: file && entry.replaced ? () => this.actions.act("view_replaced", entry.sequence) : null,
        },
        { label: t("Compare with Current"), action: file && entry.replaced ? () => this.actions.act("compare", entry.sequence) : null },
        "separator",
        { label: t("Revert This Change…"), action: entry.revertable ? () => this.actions.act("revert", entry.sequence) : null },
        { label: t("Restore to This Point…"), action: () => this.actions.act("restore", entry.sequence) },
        "separator",
        { label: t("Forget This Change and Everything Before It…"), action: () => this.actions.act("forget_through", entry.sequence) },
      ]);
    });
    return item;
  }
}
