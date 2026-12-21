import { t } from "./i18n.ts";
import { makeButton } from "./ui/button.ts";
import { openModal } from "./ui/modal.ts";
import type { Modal } from "./ui/modal.ts";
import { button } from "./dom.ts";
import type { FoldersBrowsedMessage, MindspacesMessage } from "./protocol.ts";

/**
 * What the mindspace picker asks of Humbug.
 */
export interface PickerActions {
  listMindspaces(): void;
  browse(path: string): void;
  open(path: string): void;
  settings(): void;
  /** Ask the system to choose a folder, giving its path, or null if the user cancelled; null when the window cannot ask. */
  chooseFolder: (() => Promise<string | null>) | null;
}

/**
 * Return the last name in a folder's path.
 */
export function folderName(path: string): string {
  const parts = path.split(/[\\/]/).filter((part) => part !== "");
  return parts[parts.length - 1] ?? path;
}

function joinPath(folder: string, name: string): string {
  const separator = folder.includes("\\") && !folder.includes("/") ? "\\" : "/";
  return folder.endsWith(separator) ? `${folder}${name}` : `${folder}${separator}${name}`;
}

/**
 * Where the user chooses a mindspace, in a modal: one opened recently, a folder chosen with the system's chooser, one found by browsing folders, or a folder typed in.
 *
 * A folder that is not a mindspace can be chosen too: Humbug asks whether to make it one.
 */
export class MindspacePicker {
  private readonly body: HTMLElement;
  private readonly actions: PickerActions;
  private readonly onCancel: () => void;
  private readonly recent: HTMLElement;
  private readonly location: HTMLElement;
  private readonly folders: HTMLElement;
  private readonly openHere: HTMLButtonElement;
  private readonly up: HTMLButtonElement;
  private readonly input: HTMLInputElement;
  private browsed: FoldersBrowsedMessage | null = null;
  private modal: Modal | null = null;
  /** Whether the modal is being closed because a mindspace was chosen, rather than by the user. */
  private closingQuietly = false;

  constructor(actions: PickerActions, onCancel: () => void) {
    this.actions = actions;
    this.onCancel = onCancel;
    const intro = document.createElement("p");
    intro.className = "picker-intro";
    intro.textContent = t(
      "A mindspace is a folder Humbug works in. Choose one you have used, find one below, or type a folder's path. A folder that is not a mindspace yet can be made one.",
    );

    const form = document.createElement("form");
    form.className = "picker-path";
    this.input = document.createElement("input");
    this.input.type = "text";
    this.input.className = "hb-input";
    this.input.placeholder = t("Folder path, such as ~/projects/notes");
    this.input.setAttribute("aria-label", t("Folder path"));
    const go = makeButton({ label: t("Open"), kind: "primary", onClick: () => undefined });
    go.type = "submit";
    form.append(this.input);
    const choose = actions.chooseFolder;
    if (choose !== null) {
      form.append(makeButton({
        label: t("Browse…"),
        icon: "folder",
        kind: "secondary",
        onClick: () => {
          void choose().then((path) => {
            if (path !== null) {
              this.input.value = path;
              this.actions.open(path);
            }
          });
        },
      }));
    }

    form.append(go);
    form.addEventListener("submit", (event) => {
      event.preventDefault();
      const path = this.input.value.trim();
      if (path !== "") {
        this.actions.open(path);
      }
    });

    const recentHeading = document.createElement("h3");
    recentHeading.textContent = t("Recent");
    this.recent = document.createElement("div");
    this.recent.className = "picker-list";

    const browseHeading = document.createElement("h3");
    browseHeading.textContent = t("Browse");
    const bar = document.createElement("div");
    bar.className = "picker-browse-bar";
    this.up = makeButton({ label: t("↑ Up"), kind: "secondary", size: "sm", onClick: () => {
      if (this.browsed?.parent) {
        this.actions.browse(this.browsed.parent);
      }
    } });
    this.location = document.createElement("span");
    this.location.className = "picker-location";
    this.openHere = makeButton({ label: t("Open This Folder"), kind: "secondary", size: "sm", onClick: () => {
      if (this.browsed !== null) {
        this.actions.open(this.browsed.path);
      }
    } });
    bar.append(this.up, this.location, this.openHere);
    this.folders = document.createElement("div");
    this.folders.className = "picker-list picker-folders";
    this.body = document.createElement("div");
    this.body.className = "picker";
    this.body.append(intro, form, recentHeading, this.recent, browseHeading, bar, this.folders);
  }

  /** Whether the picker is open. */
  isOpen(): boolean {
    return this.modal !== null;
  }

  /**
   * Open the picker afresh, asking Humbug for the recent mindspaces and the home folder.
   *
   * @param canCancel Whether a mindspace is open to go back to; with none, the picker cannot be closed until one is chosen.
   * @param newWindow Whether the mindspace chosen opens in a new window rather than this one.
   */
  start(canCancel: boolean, newWindow = false): void {
    this.close();
    this.input.value = "";
    const cancel = makeButton({ label: t("Cancel"), kind: "secondary", onClick: () => this.modal?.close() });
    cancel.hidden = !canCancel;
    const settings = makeButton({ label: t("Settings"), kind: "ghost", onClick: () => this.actions.settings() });
    settings.classList.add("picker-settings");
    this.modal = openModal({
      title: newWindow ? t("Open in a New Window") : t("Open a Mindspace"),
      icon: "folder",
      body: this.body,
      footer: [settings, cancel],
      size: "large",
      dismissable: canCancel,
      onClose: () => {
        this.modal = null;
        if (!this.closingQuietly) {
          this.onCancel();
        }

        this.closingQuietly = false;
      },
    });
    this.input.focus();
    this.actions.listMindspaces();
    this.actions.browse(this.browsed?.path ?? "");
  }

  /** Close the picker, as when a mindspace has been opened, without counting it as cancelled. */
  close(): void {
    if (this.modal !== null) {
      this.closingQuietly = true;
      this.modal.close();
    }
  }

  showRecent(message: MindspacesMessage): void {
    if (message.recent.length === 0) {
      const empty = document.createElement("div");
      empty.className = "picker-empty";
      empty.textContent = t("No mindspaces opened recently.");
      this.recent.replaceChildren(empty);
      return;
    }

    this.recent.replaceChildren(
      ...message.recent.map((path) => {
        const row = button("", "picker-row", () => this.actions.open(path));
        const name = document.createElement("span");
        name.className = "picker-name";
        name.textContent = folderName(path);
        const where = document.createElement("span");
        where.className = "picker-path-text";
        where.textContent = path;
        row.append(name, where);
        return row;
      }),
    );
  }

  showFolders(message: FoldersBrowsedMessage): void {
    this.browsed = message;
    this.location.textContent = message.path;
    this.location.title = message.path;
    this.up.disabled = message.parent === null;
    this.openHere.textContent = message.is_mindspace ? t("Open This Mindspace") : t("Open This Folder");
    this.folders.replaceChildren(
      ...message.entries.map((entry) => {
        const path = joinPath(message.path, entry.name);
        const row = button("", entry.is_mindspace ? "picker-row mindspace" : "picker-row", () =>
          entry.is_mindspace ? this.actions.open(path) : this.actions.browse(path),
        );
        row.title = entry.is_mindspace ? t("Open {path}", { path }) : t("Look inside {path}", { path });
        const name = document.createElement("span");
        name.className = "picker-name";
        name.textContent = entry.name;
        row.append(name);
        if (entry.is_mindspace) {
          const badge = document.createElement("span");
          badge.className = "picker-badge";
          badge.textContent = t("mindspace");
          row.append(badge);
        }

        return row;
      }),
    );
  }
}
