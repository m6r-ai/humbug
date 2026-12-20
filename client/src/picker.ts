import { t } from "./i18n.ts";
import { humbugLogo } from "./ui/logo.ts";
import { makeButton } from "./ui/button.ts";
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
 * Where the user chooses a mindspace: one opened recently, one found by browsing folders, or a folder typed in.
 *
 * A folder that is not a mindspace can be chosen too: Humbug asks whether to make it one.
 */
export class MindspacePicker {
  private readonly heading: HTMLElement;
  readonly element: HTMLElement;
  private readonly actions: PickerActions;
  private readonly recent: HTMLElement;
  private readonly location: HTMLElement;
  private readonly folders: HTMLElement;
  private readonly openHere: HTMLButtonElement;
  private readonly up: HTMLButtonElement;
  private readonly input: HTMLInputElement;
  private readonly cancel: HTMLButtonElement;
  private browsed: FoldersBrowsedMessage | null = null;

  constructor(actions: PickerActions, onCancel: () => void) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "picker";
    const panel = document.createElement("div");
    panel.className = "picker-panel";

    const heading = document.createElement("h1");
    heading.textContent = t("Open a Mindspace");
    this.heading = heading;
    const intro = document.createElement("p");
    intro.className = "picker-intro";
    intro.textContent = t(
      "A mindspace is a folder Humbug works in. Choose one you have used, find one below, or type a folder's path. A folder that is not a mindspace yet can be made one.",
    );

    const form = document.createElement("form");
    form.className = "picker-path";
    this.input = document.createElement("input");
    this.input.type = "text";
    this.input.placeholder = t("Folder path, such as ~/projects/notes");
    this.input.setAttribute("aria-label", t("Folder path"));
    const go = makeButton({ label: t("Open"), kind: "primary", onClick: () => undefined });
    go.type = "submit";
    form.append(this.input, go);
    form.addEventListener("submit", (event) => {
      event.preventDefault();
      const path = this.input.value.trim();
      if (path !== "") {
        this.actions.open(path);
      }
    });

    const recentHeading = document.createElement("h2");
    recentHeading.textContent = t("Recent");
    this.recent = document.createElement("div");
    this.recent.className = "picker-list";

    const browseHeading = document.createElement("h2");
    browseHeading.textContent = t("Browse");
    const bar = document.createElement("div");
    bar.className = "picker-browse-bar";
    this.up = makeButton({ label: t("↑ Up"), kind: "secondary", onClick: () => {
      if (this.browsed?.parent) {
        this.actions.browse(this.browsed.parent);
      }
    } });
    this.location = document.createElement("span");
    this.location.className = "picker-location";
    this.openHere = makeButton({ label: t("Open This Folder"), kind: "secondary", onClick: () => {
      if (this.browsed !== null) {
        this.actions.open(this.browsed.path);
      }
    } });
    bar.append(this.up, this.location, this.openHere);
    this.folders = document.createElement("div");
    this.folders.className = "picker-list picker-folders";

    this.cancel = makeButton({ label: t("Cancel"), kind: "ghost", onClick: onCancel });
    const footer = document.createElement("div");
    footer.className = "picker-footer";
    footer.append(this.cancel, makeButton({ label: t("Settings"), kind: "ghost", onClick: () => this.actions.settings() }));
    const brand = humbugLogo(56);
    brand.classList.add("picker-logo");
    panel.append(brand, heading, intro, form, recentHeading, this.recent, browseHeading, bar, this.folders, footer);
    this.element.append(panel);
  }

  /**
   * Show the picker afresh, asking Humbug for the recent mindspaces and the home folder.
   *
   * @param canCancel Whether a mindspace is open to go back to.
   * @param newWindow Whether the mindspace chosen opens in a new window rather than this one.
   */
  start(canCancel: boolean, newWindow = false): void {
    this.heading.textContent = newWindow ? t("Open in a New Window") : t("Open a Mindspace");
    this.cancel.hidden = !canCancel;
    this.input.value = "";
    this.actions.listMindspaces();
    this.actions.browse(this.browsed?.path ?? "");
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
