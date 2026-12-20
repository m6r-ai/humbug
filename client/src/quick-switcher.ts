import { t } from "./i18n.ts";
import { icon } from "./ui/icons.ts";
import type { IconName } from "./ui/icons.ts";
import type { QuickSwitcherEntry, QuickSwitcherResultsMessage } from "./protocol.ts";

/**
 * What the Quick Switcher asks of the window.
 */
export interface QuickSwitcherActions {
  /** Ask Humbug for what matches a query; fresh when the switcher has just opened. */
  query(query: string, fresh: boolean, purpose: SwitcherPurpose): void;
  /** Do what an entry offers. */
  pick(entry: QuickSwitcherEntry, purpose: SwitcherPurpose): void;
  /** The switcher has closed. */
  closed(): void;
}

/**
 * What the switcher is open for: anything, choosing a file to open, or choosing a file to see a diff of.
 */
export type SwitcherPurpose = "any" | "file" | "diff";

const PLACEHOLDERS: Record<SwitcherPurpose, string> = {
  any: t("Search files, conversations, and open tabs..."),
  file: t("Choose a file to open..."),
  diff: t("Choose a file to see its uncommitted changes..."),
};

const KIND_ICONS: Record<string, IconName> = {
  tab: "tabs",
  conversation: "conversations",
  file: "editor",
  "file-line": "editor",
  command: "chevronRight",
  goto: "gotoLine",
};

/**
 * The Quick Switcher: a box to type in, over the window, and what Humbug offers for it.
 *
 * Up and Down choose, Enter picks, and Escape or a click outside closes it.
 * Humbug ranks the entries, so a reply for a query no longer typed is ignored.
 */
export class QuickSwitcher {
  private readonly overlay: HTMLElement;
  private readonly input: HTMLInputElement;
  private readonly list: HTMLElement;
  private readonly notice: HTMLElement;
  private readonly actions: QuickSwitcherActions;
  private entries: QuickSwitcherEntry[] = [];
  private selected = 0;
  private purpose: SwitcherPurpose = "any";

  constructor(actions: QuickSwitcherActions) {
    this.actions = actions;
    this.overlay = document.createElement("div");
    this.overlay.className = "quick-switcher-overlay";
    const panel = document.createElement("div");
    panel.className = "quick-switcher";
    panel.setAttribute("role", "dialog");
    panel.setAttribute("aria-label", t("Quick Switcher"));
    this.input = document.createElement("input");
    this.input.type = "text";
    this.input.className = "quick-switcher-input";
    this.input.setAttribute("aria-label", t("Quick Switcher"));
    this.list = document.createElement("div");
    this.list.className = "quick-switcher-list";
    this.list.setAttribute("role", "listbox");
    this.notice = document.createElement("div");
    this.notice.className = "quick-switcher-notice";
    panel.append(this.input, this.list, this.notice);
    this.overlay.append(panel);

    this.input.addEventListener("input", () => this.actions.query(this.input.value, false, this.purpose));
    this.input.addEventListener("keydown", (event) => this.onKey(event));
    this.overlay.addEventListener("pointerdown", (event) => {
      if (event.target === this.overlay) {
        event.preventDefault();
        this.close();
      }
    });
  }

  /** Return whether the switcher is open. */
  isOpen(): boolean {
    return this.overlay.isConnected;
  }

  /**
   * Open the switcher for a purpose, with some text already typed, and ask Humbug what it offers.
   */
  open(purpose: SwitcherPurpose, text: string): void {
    if (!this.isOpen()) {
      document.body.append(this.overlay);
    }

    this.purpose = purpose;
    this.input.placeholder = PLACEHOLDERS[purpose];
    this.input.value = text;
    this.entries = [];
    this.selected = 0;
    this.draw();
    this.input.focus();
    this.actions.query(text, true, purpose);
  }

  /**
   * Close the switcher.
   */
  close(): void {
    if (this.isOpen()) {
      this.overlay.remove();
      this.actions.closed();
    }
  }

  /**
   * Show what Humbug offers, if it is for what is typed now.
   */
  receive(message: QuickSwitcherResultsMessage): void {
    if (!this.isOpen() || message.query !== this.input.value) {
      return;
    }

    const kept = this.entries[this.selected]?.id;
    this.entries = message.entries;
    // The row the user had chosen stays chosen if it is still offered.
    this.selected = Math.max(0, this.entries.findIndex((entry) => entry.id === kept));
    this.notice.textContent = message.notice;
    this.draw();
  }

  private onKey(event: KeyboardEvent): void {
    if (event.key === "ArrowDown" || event.key === "ArrowUp") {
      event.preventDefault();
      const step = event.key === "ArrowDown" ? 1 : -1;
      this.selected = Math.min(Math.max(this.selected + step, 0), Math.max(this.entries.length - 1, 0));
      this.draw();
    } else if (event.key === "Enter") {
      event.preventDefault();
      this.pick(this.selected);
    } else if (event.key === "Escape") {
      event.preventDefault();
      this.close();
    }
  }

  private pick(index: number): void {
    const entry = this.entries[index];
    if (entry !== undefined) {
      this.close();
      this.actions.pick(entry, this.purpose);
    }
  }

  private draw(): void {
    const rows = this.entries.map((entry, index) => {
      const row = document.createElement("div");
      row.className = index === this.selected ? "quick-switcher-row selected" : "quick-switcher-row";
      row.setAttribute("role", "option");
      row.setAttribute("aria-selected", String(index === this.selected));
      const mark = document.createElement("span");
      mark.className = "quick-switcher-mark";
      const kind = KIND_ICONS[entry.kind];
      if (kind !== undefined) {
        mark.append(icon(kind, 14));
      }

      const title = document.createElement("span");
      title.className = "quick-switcher-title";
      title.textContent = entry.title;
      const subtitle = document.createElement("span");
      subtitle.className = "quick-switcher-subtitle";
      subtitle.textContent = entry.subtitle;
      row.append(mark, title, subtitle);
      row.addEventListener("pointerdown", (event) => event.preventDefault());
      row.addEventListener("click", () => this.pick(index));
      return row;
    });
    this.list.replaceChildren(...rows);
    rows[this.selected]?.scrollIntoView({ block: "nearest" });
  }
}
