import { showMenu } from "./menu.ts";
import { groupByFolder, nameOf } from "./panels.ts";
import type { VCSFile, VCSMessage } from "./protocol.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { fileIconFor } from "./file-icons.ts";
import { t } from "./i18n.ts";

/**
 * What the Version Control panel asks of Humbug.
 */
export interface VCSPanelActions {
  openDiff(path: string, ephemeral: boolean): void;
  openFile(path: string, contextType: "editor" | "preview" | "conversation"): void;
  /** Delete a changed file, which Humbug confirms first. */
  act(action: "delete", path: string): void;
}

const STATUS_NAMES: Record<string, string> = {
  M: "modified",
  A: "added",
  D: "deleted",
  R: "renamed",
  C: "copied",
  "?": "untracked",
  "!": "unknown",
};

/** The status names as the user reads them. */
const STATUS_LABELS: Record<string, string> = {
  M: t("modified"),
  A: t("added"),
  D: t("deleted"),
  R: t("renamed"),
  C: t("copied"),
  "?": t("untracked"),
  "!": t("unknown"),
};

/**
 * The Version Control panel: the mindspace's uncommitted changes, by folder, as git reports them.
 *
 * A click opens the file's diff in a tab the next one opened replaces, and a
 * double click opens it to stay.
 */
export class VCSPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly actions: VCSPanelActions;

  constructor(actions: VCSPanelActions) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "panel";
    this.list = document.createElement("div");
    this.list.className = "panel-list";
    this.element.append(this.list);
  }

  receive(message: VCSMessage): void {
    if (!message.available) {
      this.list.replaceChildren(this.note(t("This mindspace is not in a git repository.")));
      return;
    }

    if (message.files.length === 0) {
      this.list.replaceChildren(this.note(t("No uncommitted changes.")));
      return;
    }

    const rows: HTMLElement[] = [];
    for (const group of groupByFolder(message.files)) {
      const heading = document.createElement("div");
      heading.className = "panel-heading";
      heading.textContent = group.folder === "" ? t("Mindspace root") : group.folder;
      rows.push(heading, ...group.files.map((file) => this.drawRow(file)));
    }

    this.list.replaceChildren(...rows);
  }

  /** Forget what the panel showed of the mindspace that was open. */
  reset(): void {
    this.list.replaceChildren();
  }

  private note(text: string): HTMLElement {
    const note = document.createElement("div");
    note.className = "panel-empty";
    note.textContent = text;
    return note;
  }

  private drawRow(file: VCSFile): HTMLElement {
    const item = document.createElement("div");
    item.className = `file-row vcs-${STATUS_NAMES[file.status] ?? "unknown"}`;
    item.style.paddingLeft = "16px";
    item.title = file.original_path === null ? file.path : `${file.original_path} → ${file.path}`;
    const badge = document.createElement("span");
    badge.className = "vcs-badge";
    badge.textContent = file.status;
    badge.title = STATUS_LABELS[file.status] ?? t("unknown");
    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = file.original_path === null ? nameOf(file.path) : `${nameOf(file.original_path)} → ${nameOf(file.path)}`;
    const kind = fileIcon(fileIconFor(nameOf(file.path)));
    kind.classList.add("file-icon");
    item.append(badge, kind, name);
    item.addEventListener("click", () => this.actions.openDiff(file.path, true));
    item.addEventListener("dblclick", () => this.actions.openDiff(file.path, false));
    const exists = file.status !== "D";
    item.addEventListener("contextmenu", (event) => {
      showMenu(event, [
        {
          label: t("Open in Conversation"),
          action: exists && file.path.endsWith(".conv") ? () => this.actions.openFile(file.path, "conversation") : null,
        },
        { label: t("Open in Diff"), action: () => this.actions.openDiff(file.path, false) },
        { label: t("Open in Editor"), action: exists ? () => this.actions.openFile(file.path, "editor") : null },
        { label: t("Open in Preview"), action: exists ? () => this.actions.openFile(file.path, "preview") : null },
        { label: t("Delete…"), action: exists ? () => this.actions.act("delete", file.path) : null },
      ]);
    });
    return item;
  }
}
