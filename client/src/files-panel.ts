import { FolderTree } from "./files.ts";
import type { FileRow } from "./files.ts";
import { showMenu } from "./menu.ts";
import type { FolderMessage } from "./protocol.ts";

/**
 * What the Files panel asks of Humbug.
 */
export interface FilesPanelActions {
  /** Ask for the folders the panel shows, each time the set changes. */
  listFolders(paths: string[]): void;
  /** Open a path: in the tab the Files panel uses for it, or in an editor or a preview. */
  open(path: string, contextType: "editor" | "preview" | null, ephemeral: boolean): void;
}

/**
 * The Files panel: the mindspace's files and folders, opened as the Qt desktop's Files panel opens them.
 *
 * A click opens a file in a tab that is replaced by the next one opened, and
 * a double click opens it to stay.  A click on a folder opens or closes it.
 */
export class FilesPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly tree = new FolderTree();
  private readonly actions: FilesPanelActions;
  private asked = "";

  constructor(actions: FilesPanelActions) {
    this.actions = actions;
    this.element = document.createElement("aside");
    this.element.className = "files";
    const heading = document.createElement("div");
    heading.className = "files-heading";
    heading.textContent = "Files";
    this.list = document.createElement("div");
    this.list.className = "files-list";
    this.list.setAttribute("role", "tree");
    this.element.append(heading, this.list);
  }

  /**
   * Ask Humbug for the folders the panel shows, as when the window has just connected.
   */
  start(): void {
    this.asked = "";
    this.askForFolders();
  }

  /**
   * Show a folder's entries Humbug sent.
   */
  receive(message: FolderMessage): void {
    this.tree.receive(message);
    this.askForFolders();
    this.draw();
  }

  private askForFolders(): void {
    const folders = this.tree.openFolders();
    if (folders.join("\n") !== this.asked) {
      this.asked = folders.join("\n");
      this.actions.listFolders(folders);
    }
  }

  private draw(): void {
    this.list.replaceChildren(...this.tree.rows().map((row) => this.drawRow(row)));
  }

  private drawRow(row: FileRow): HTMLElement {
    const item = document.createElement("div");
    item.className = row.isDir ? "file-row folder" : "file-row";
    item.setAttribute("role", "treeitem");
    item.title = row.path;
    item.style.paddingLeft = `${8 + row.depth * 14}px`;
    if (row.isDir) {
      item.setAttribute("aria-expanded", String(row.expanded));
    }

    const marker = document.createElement("span");
    marker.className = "file-marker";
    marker.textContent = row.isDir ? (row.expanded ? "▾" : "▸") : "";
    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = row.name;
    item.append(marker, name);

    item.addEventListener("click", () => {
      if (row.isDir) {
        this.tree.toggle(row.path);
        this.askForFolders();
        this.draw();
      } else {
        this.actions.open(row.path, null, true);
      }
    });
    item.addEventListener("dblclick", () => {
      if (!row.isDir) {
        this.actions.open(row.path, null, false);
      }
    });
    item.addEventListener("contextmenu", (event) => {
      showMenu(event, [
        { label: "Open in Editor", action: row.isDir ? null : () => this.actions.open(row.path, "editor", false) },
        { label: "Open in Preview", action: () => this.actions.open(row.path, "preview", false) },
      ]);
    });
    return item;
  }
}
