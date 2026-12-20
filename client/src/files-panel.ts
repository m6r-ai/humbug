import { FolderTree } from "./files.ts";
import type { FileRow } from "./files.ts";
import { askText } from "./confirm.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";
import type { FolderMessage } from "./protocol.ts";

/**
 * What the Files panel asks of Humbug.
 */
export interface FilesPanelActions {
  /** Ask for the folders the panel shows, each time the set changes. */
  listFolders(paths: string[]): void;
  /** Open a path: in the tab the Files panel uses for it, or in an editor or a preview. */
  open(path: string, contextType: "editor" | "preview" | null, ephemeral: boolean): void;
  /** Make a file or folder in a folder, or rename, duplicate or delete a file or folder. */
  act(action: "new_file" | "new_folder" | "rename" | "duplicate" | "delete", path: string, name?: string): void;
}

/**
 * The Files panel: the mindspace's files and folders, opened as the Qt desktop's Files panel opens them.
 *
 * A click opens a file in a tab that is replaced by the next one opened, and
 * a double click opens it to stay.  A click on a folder opens or closes it.
 * The menu makes files and folders, and renames, duplicates and deletes them;
 * Humbug records each change in the change journal, so it can be undone.
 */
export class FilesPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private tree = new FolderTree();
  private readonly actions: FilesPanelActions;
  /** The folders last asked for, joined; null until any have been, since the top folder alone joins to "". */
  private asked: string | null = null;

  constructor(actions: FilesPanelActions) {
    this.actions = actions;
    this.element = document.createElement("aside");
    this.element.className = "panel";
    this.list = document.createElement("div");
    this.list.className = "panel-list";
    this.list.setAttribute("role", "tree");
    this.list.addEventListener("contextmenu", (event) => {
      if (event.target === this.list) {
        showMenu(event, this.folderItems(""));
      }
    });
    this.element.append(this.list);
  }

  /**
   * Show a mindspace's files from the top, asking Humbug for its folders.
   */
  start(): void {
    this.tree = new FolderTree();
    this.list.replaceChildren();
    this.asked = null;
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
    item.addEventListener("contextmenu", (event) => showMenu(event, this.rowItems(row)));
    return item;
  }

  private rowItems(row: FileRow): MenuItem[] {
    const open: MenuItem[] = row.isDir
      ? [{ label: "Open in Preview", action: () => this.actions.open(row.path, "preview", false) }]
      : [
          { label: "Open in Editor", action: () => this.actions.open(row.path, "editor", false) },
          { label: "Open in Preview", action: () => this.actions.open(row.path, "preview", false) },
          { label: "Duplicate", action: () => this.actions.act("duplicate", row.path) },
        ];
    return [
      ...open,
      ...(row.isDir ? this.folderItems(row.path) : []),
      {
        label: "Rename…",
        action: () =>
          askText(`Rename ${row.name} to:`, row.name, "Rename", (name) => {
            if (name !== null) {
              this.actions.act("rename", row.path, name);
            }
          }),
      },
      { label: "Delete…", action: () => this.actions.act("delete", row.path) },
    ];
  }

  private folderItems(path: string): MenuItem[] {
    const make = (action: "new_file" | "new_folder", question: string, initial: string, button: string): MenuItem => ({
      label: action === "new_file" ? "New File…" : "New Folder…",
      action: () =>
        askText(question, initial, button, (name) => {
          if (name !== null) {
            this.actions.act(action, path, name);
          }
        }),
    });
    return [
      make("new_folder", "Name the new folder:", "New Folder", "Make Folder"),
      make("new_file", "Name the new file:", "New File.txt", "Make File"),
    ];
  }
}
