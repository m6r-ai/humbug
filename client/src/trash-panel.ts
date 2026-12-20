import { showMenu } from "./menu.ts";
import { deletedAgo } from "./panels.ts";
import type { TrashMessage, TrashRow } from "./protocol.ts";
import { t } from "./i18n.ts";

/**
 * What the Trash panel asks of Humbug.
 */
export interface TrashPanelActions {
  act(action: "open" | "restore" | "delete" | "empty", name: string, ephemeral?: boolean): void;
}

/**
 * The Trash panel: the conversations and folders deleted from the Conversations panel, newest first.
 *
 * A click opens a trashed conversation in a tab the next one opened replaces,
 * and a double click opens it to stay.  The menu restores an item to where it
 * was deleted from, or deletes it forever; the panel's own menu empties the
 * trash.  Humbug asks before anything is deleted forever.
 */
export class TrashPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly actions: TrashPanelActions;
  private entries: TrashRow[] = [];

  constructor(actions: TrashPanelActions) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "panel";
    this.list = document.createElement("div");
    this.list.className = "panel-list";
    this.list.addEventListener("contextmenu", (event) => {
      if (event.target === this.list) {
        showMenu(event, [{ label: t("Empty Trash"), action: this.entries.length > 0 ? () => this.actions.act("empty", "") : null }]);
      }
    });
    this.element.append(this.list);
  }

  receive(message: TrashMessage): void {
    this.entries = message.entries;
    this.draw();
  }

  /** Forget what the panel showed of the mindspace that was open. */
  reset(): void {
    this.entries = [];
    this.draw();
  }

  private draw(): void {
    if (this.entries.length === 0) {
      const empty = document.createElement("div");
      empty.className = "panel-empty";
      empty.textContent = t("Trash is empty.");
      this.list.replaceChildren(empty);
      return;
    }

    const now = new Date();
    this.list.replaceChildren(...this.entries.map((entry) => this.drawRow(entry, now)));
  }

  private drawRow(entry: TrashRow, now: Date): HTMLElement {
    const row = document.createElement("div");
    row.className = entry.is_dir ? "trash-row folder" : "trash-row";
    const name = document.createElement("span");
    name.className = "trash-name";
    name.textContent = entry.title;
    const detail = document.createElement("span");
    detail.className = "trash-detail";
    detail.textContent = `${entry.location === null ? t("Unknown location") : entry.location || "/"} · ${deletedAgo(entry.deleted_at, now)}`;
    row.append(name, detail);
    const location = entry.location === null ? t("Unknown location") : `${entry.location}/${entry.title}`;
    row.title = entry.prompt === "" ? location : `${entry.prompt}\n\n${location}`;
    if (entry.is_conversation) {
      row.addEventListener("click", () => this.actions.act("open", entry.name, true));
      row.addEventListener("dblclick", () => this.actions.act("open", entry.name, false));
    }

    row.addEventListener("contextmenu", (event) =>
      showMenu(event, [
        { label: t("Open"), action: entry.is_conversation ? () => this.actions.act("open", entry.name, false) : null },
        { label: t("Restore"), action: () => this.actions.act("restore", entry.name) },
        { label: t("Delete Forever…"), action: () => this.actions.act("delete", entry.name) },
      ]),
    );
    return row;
  }
}
