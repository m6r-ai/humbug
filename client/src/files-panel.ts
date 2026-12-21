import { icon } from "./ui/icons.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { fileIconFor } from "./file-icons.ts";
import { FOLDER_DRAG_TYPE, FolderTree, PATH_DRAG_TYPE, canMove, dropFolder } from "./files.ts";
import type { FileRow } from "./files.ts";
import { askText } from "./confirm.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";
import type { FolderMessage } from "./protocol.ts";
import { isRightToLeft, t } from "./i18n.ts";

/**
 * What the Files panel asks of Humbug.
 */
export interface FilesPanelActions {
  /** Ask for the folders the panel shows, each time the set changes. */
  listFolders(paths: string[]): void;
  /** Open a path: in the tab the Files panel uses for it, in an editor or a preview, or a .conv file as a conversation. */
  open(path: string, contextType: "editor" | "preview" | "conversation" | null, ephemeral: boolean): void;
  /** Open a diff of a file's uncommitted changes. */
  openDiff(path: string): void;
  /** Make a file or folder in a folder, or rename, duplicate or delete a file or folder. */
  act(action: "new_file" | "new_folder" | "rename" | "duplicate" | "delete", path: string, name?: string): void;
  /** Move a file or folder into another folder, which Humbug confirms with the user first. */
  move(path: string, folder: string): void;
  /** Copy files and folders from anywhere on the machine, by their full paths, into a folder. */
  copyIn(paths: string[], folder: string): void;
  /** Return where a file dragged in from the system is, or null if the window cannot tell. */
  pathOfFile(file: File): string | null;
}

/**
 * The Files panel: the mindspace's files and folders, opened as the Qt desktop's Files panel opens them.
 *
 * A click opens a file in a tab that is replaced by the next one opened, and
 * a double click opens it to stay.  A click on a folder opens or closes it.
 * The menu makes files and folders, and renames, duplicates and deletes them;
 * Humbug records each change in the change journal, so it can be undone.
 *
 * The file of the focused tab is marked, and its folders opened so it can be
 * seen.  The arrow keys move through the rows, open and close folders, and
 * Enter opens a file to stay.
 *
 * A file or folder dragged onto a folder, or onto a file in it, is moved there
 * once the user confirms, and a closed folder held under a drag opens.  A file
 * dragged onto a conversation's prompt is attached to it.  Files and folders
 * dragged in from the system are copied into the folder they are dropped on,
 * or into the mindspace when dropped below the rows.
 *
 * The same tree is the Preview panel, as in the Qt desktop, when files open in
 * previews rather than in the tab the Files panel chooses.
 */
export class FilesPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private tree = new FolderTree();
  private readonly actions: FilesPanelActions;
  /** The folders last asked for, joined; null until any have been, since the top folder alone joins to "". */
  private asked: string | null = null;
  /** The row the keyboard is on, and the file of the focused tab. */
  private selected: string | null = null;
  private active: string | null = null;
  private rows: FileRow[] = [];
  /** The path being dragged from this panel, and the timer that opens a folder held under it. */
  private dragged: string | null = null;
  private opening: number | null = null;

  /** The tab a file opens in, or null for the one the Files panel chooses for it. */
  private readonly opens: "preview" | null;

  constructor(actions: FilesPanelActions, opens: "preview" | null = null) {
    this.actions = actions;
    this.opens = opens;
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
    this.list.addEventListener("keydown", (event) => this.onKey(event));
    // Below the rows is the mindspace itself, for files dragged in from the system.
    this.list.addEventListener("dragover", (event) => {
      if (event.target === this.list && this.isExternal(event)) {
        event.preventDefault();
        event.dataTransfer!.dropEffect = "copy";
        this.list.classList.add("drop-target");
      }
    });
    this.list.addEventListener("dragleave", (event) => {
      if (event.target === this.list) {
        this.list.classList.remove("drop-target");
      }
    });
    this.list.addEventListener("drop", (event) => {
      this.list.classList.remove("drop-target");
      if (event.target === this.list && this.isExternal(event)) {
        event.preventDefault();
        this.copyIn(event, "");
      }
    });
    this.element.append(this.list);
  }

  /**
   * Show a mindspace's files from the top, asking Humbug for its folders.
   */
  start(name: string): void {
    this.tree = new FolderTree(name);
    this.list.replaceChildren();
    this.asked = null;
    this.selected = null;
    this.active = null;
    this.askForFolders();
  }

  /**
   * Mark the file of the focused tab, given relative to the mindspace, or none; its folders are opened so it shows.
   */
  setActive(path: string | null): void {
    if (path === this.active) {
      return;
    }

    this.active = path;
    if (path !== null) {
      this.selected = path;
      if (this.tree.reveal(path)) {
        this.askForFolders();
      }
    }

    this.draw();
    this.list.querySelector(".file-row.active")?.scrollIntoView({ block: "nearest", behavior: "smooth" });
  }

  /**
   * Show a file or folder, given relative to the mindspace, opening the folders it is in and moving the keyboard to it.
   */
  reveal(path: string): void {
    this.selected = path;
    if (this.tree.reveal(path)) {
      this.askForFolders();
    }

    this.draw();
    // The row may be far down a long tree, so the list glides to it rather than jumping.
    const index = Math.max(0, this.rows.findIndex((row) => row.path === path));
    const row = this.list.children[index] as HTMLElement | undefined;
    row?.focus({ preventScroll: true });
    row?.scrollIntoView({ block: "nearest", behavior: "smooth" });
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
    const hadFocus = this.list.contains(document.activeElement);
    this.rows = this.tree.rows();
    if (this.selected !== null && !this.rows.some((row) => row.path === this.selected)) {
      this.selected = null;
    }

    this.list.replaceChildren(...this.rows.map((row) => this.drawRow(row)));
    if (hadFocus) {
      this.focusSelected();
    }
  }

  private focusSelected(): void {
    const index = Math.max(0, this.rows.findIndex((row) => row.path === (this.selected ?? "")));
    (this.list.children[index] as HTMLElement | undefined)?.focus({ preventScroll: false });
  }

  private select(path: string): void {
    this.mark(path);
    this.focusSelected();
  }

  /** Make a row the one the keyboard is on, without moving the focus to it. */
  private mark(path: string): void {
    this.selected = path;
    for (const [index, row] of this.rows.entries()) {
      const item = this.list.children[index] as HTMLElement | undefined;
      item?.classList.toggle("selected", row.path === path);
      item?.setAttribute("aria-selected", String(row.path === path));
      item?.setAttribute("tabindex", row.path === path ? "0" : "-1");
    }
  }

  private onKey(event: KeyboardEvent): void {
    // The keys act on the row with the focus, however it came to have it.
    const index = [...this.list.children].indexOf(event.target as Element);
    const row = this.rows[index];
    if (row === undefined || event.altKey || event.ctrlKey || event.metaKey) {
      return;
    }

    const parent = row.path.includes("/") ? row.path.slice(0, row.path.lastIndexOf("/")) : "";
    const moves: Record<string, () => void> = {
      ArrowDown: () => this.select(this.rows[Math.min(index + 1, this.rows.length - 1)].path),
      ArrowUp: () => this.select(this.rows[Math.max(index - 1, 0)].path),
      Home: () => this.select(this.rows[0].path),
      End: () => this.select(this.rows[this.rows.length - 1].path),
      ArrowRight: () => {
        if (row.isDir && !row.expanded) {
          this.toggle(row.path);
        } else if (row.isDir && this.rows[index + 1] !== undefined && this.rows[index + 1].depth > row.depth) {
          this.select(this.rows[index + 1].path);
        }
      },
      ArrowLeft: () => {
        if (row.isDir && row.expanded) {
          this.toggle(row.path);
        } else if (row.path !== "") {
          this.select(parent);
        }
      },
      Enter: () => (row.isDir ? this.toggle(row.path) : this.actions.open(row.path, this.opens, false)),
      " ": () => (row.isDir ? this.toggle(row.path) : this.actions.open(row.path, this.opens, true)),
    };
    // In Arabic the tree's indent runs leftwards, so the arrows that open and close a folder swap.
    const key = isRightToLeft() && event.key === "ArrowLeft" ? "ArrowRight" : isRightToLeft() && event.key === "ArrowRight" ? "ArrowLeft" : event.key;
    const move = moves[key];
    if (move !== undefined) {
      event.preventDefault();
      move();
    }
  }

  private toggle(path: string): void {
    this.selected = path;
    this.tree.toggle(path);
    this.askForFolders();
    this.draw();
    this.focusSelected();
  }

  private drawRow(row: FileRow): HTMLElement {
    const item = document.createElement("div");
    const root = row.path === "";
    item.className = ["file-row", row.isDir ? "folder" : "", root ? "root" : "", row.path === this.selected ? "selected" : "", row.path === this.active ? "active" : ""]
      .filter((name) => name !== "")
      .join(" ");
    item.setAttribute("role", "treeitem");
    item.setAttribute("aria-level", String(row.depth + 1));
    item.setAttribute("aria-selected", String(row.path === this.selected));
    item.tabIndex = row.path === (this.selected ?? "") ? 0 : -1;
    item.title = root ? row.name : row.path;
    item.style.paddingLeft = `${8 + row.depth * 12}px`;
    if (row.isDir) {
      item.setAttribute("aria-expanded", String(row.expanded));
    }

    const marker = document.createElement("span");
    marker.className = "file-marker";
    if (row.isDir) {
      marker.append(icon(row.expanded ? "chevronDown" : "chevronRight", 12));
    }

    const kind = root
      ? fileIcon({ icon: "folder_root", accent: null }, 16, "var(--hb-file-folder-root)")
      : fileIcon(row.isDir ? { icon: row.expanded ? "folder_open" : "folder", accent: null } : fileIconFor(row.name));
    kind.classList.add("file-icon");
    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = row.name;
    item.append(marker, kind, name);

    item.addEventListener("click", () => {
      if (row.isDir) {
        this.toggle(row.path);
      } else {
        this.select(row.path);
        this.actions.open(row.path, this.opens, true);
      }
    });
    item.addEventListener("dblclick", () => {
      if (!row.isDir) {
        this.actions.open(row.path, this.opens, false);
      }
    });
    item.addEventListener("focus", () => {
      if (this.selected !== row.path) {
        this.mark(row.path);
      }
    });
    item.addEventListener("contextmenu", (event) => {
      this.select(row.path);
      showMenu(event, root ? this.rootItems() : this.rowItems(row));
    });
    this.dragRow(item, row);
    return item;
  }

  /** Let a row be dragged, onto a folder to move it or onto a prompt to attach it, and take drops onto its folder. */
  private dragRow(item: HTMLElement, row: FileRow): void {
    if (row.path !== "") {
      item.draggable = true;
      item.addEventListener("dragstart", (event) => {
        this.dragged = row.path;
        // Only a file can be attached to a prompt, so a folder is carried as a different kind of thing.
        event.dataTransfer?.setData(row.isDir ? FOLDER_DRAG_TYPE : PATH_DRAG_TYPE, row.path);
        event.dataTransfer?.setData("text/plain", row.path);
        if (event.dataTransfer !== null) {
          event.dataTransfer.effectAllowed = "copyMove";
        }

        item.classList.add("dragging");
      });
      item.addEventListener("dragend", () => {
        this.dragged = null;
        item.classList.remove("dragging");
        this.endHover();
      });
    }

    const folder = dropFolder(row);
    item.addEventListener("dragover", (event) => {
      const external = this.isExternal(event);
      if (!external && (this.dragged === null || !canMove(this.dragged, folder))) {
        return;
      }

      event.preventDefault();
      if (event.dataTransfer !== null) {
        event.dataTransfer.dropEffect = external ? "copy" : "move";
      }

      if (!item.classList.contains("drop-target")) {
        this.endHover();
        item.classList.add("drop-target");
        // A closed folder held under a drag opens, so the drag can go further in.
        if (row.isDir && !row.expanded) {
          this.opening = window.setTimeout(() => this.toggle(row.path), 700);
        }
      }
    });
    item.addEventListener("dragleave", (event) => {
      if (!(event.relatedTarget instanceof Node) || !item.contains(event.relatedTarget)) {
        item.classList.remove("drop-target");
        this.endHover();
      }
    });
    item.addEventListener("drop", (event) => {
      const dragged = this.dragged;
      item.classList.remove("drop-target");
      this.endHover();
      if (this.isExternal(event)) {
        event.preventDefault();
        this.copyIn(event, folder);
      } else if (dragged !== null && canMove(dragged, folder)) {
        event.preventDefault();
        this.actions.move(dragged, folder);
      }
    });
  }

  /** Return whether a drag holds files from the system rather than a row of this panel. */
  private isExternal(event: DragEvent): boolean {
    return this.dragged === null && event.dataTransfer !== null && event.dataTransfer.types.includes("Files");
  }

  /** Copy the files dropped from the system into a folder. */
  private copyIn(event: DragEvent, folder: string): void {
    const paths = [...(event.dataTransfer?.files ?? [])]
      .map((file) => this.actions.pathOfFile(file))
      .filter((path): path is string => path !== null);
    if (paths.length > 0) {
      this.actions.copyIn(paths, folder);
    }
  }

  /** Stop waiting to open the folder a drag was held over. */
  private endHover(): void {
    if (this.opening !== null) {
      window.clearTimeout(this.opening);
      this.opening = null;
    }

    for (const target of this.list.querySelectorAll(".drop-target")) {
      target.classList.remove("drop-target");
    }
  }

  private rowItems(row: FileRow): MenuItem[] {
    const open: MenuItem[] = row.isDir
      ? [{ label: t("Open in Preview"), action: () => this.actions.open(row.path, "preview", false) }]
      : [
          {
            label: t("Open in Conversation"),
            action: row.name.endsWith(".conv") ? () => this.actions.open(row.path, "conversation", false) : null,
          },
          { label: t("Open in Diff"), action: () => this.actions.openDiff(row.path) },
          { label: t("Open in Editor"), action: () => this.actions.open(row.path, "editor", false) },
          { label: t("Open in Preview"), action: () => this.actions.open(row.path, "preview", false) },
          { label: t("Duplicate"), action: () => this.actions.act("duplicate", row.path) },
        ];
    return [
      ...open,
      ...(row.isDir ? this.folderItems(row.path) : []),
      {
        label: t("Rename…"),
        action: () =>
          askText(t("Rename {name} to:", { name: row.name }), row.name, t("Rename"), (name) => {
            if (name !== null) {
              this.actions.act("rename", row.path, name);
            }
          }),
      },
      { label: t("Delete…"), action: () => this.actions.act("delete", row.path) },
    ];
  }

  private rootItems(): MenuItem[] {
    return [{ label: t("Open in Preview"), action: () => this.actions.open("", "preview", false) }, ...this.folderItems("")];
  }

  /**
   * Ask for a name and make a file or folder in the folder new items go in: the selected folder, or the one holding the selected file.
   */
  makeNew(action: "new_file" | "new_folder"): void {
    const row = this.rows.find((each) => each.path === this.selected);
    const folder = row === undefined ? "" : row.isDir ? row.path : row.path.slice(0, Math.max(0, row.path.lastIndexOf("/")));
    this.askNew(action, folder);
  }

  private askNew(action: "new_file" | "new_folder", path: string): void {
    const [question, initial, button] =
      action === "new_file"
        ? [t("Name the new file:"), t("New File.txt"), t("Make File")]
        : [t("Name the new folder:"), t("New Folder"), t("Make Folder")];
    askText(question, initial, button, (name) => {
      if (name !== null) {
        this.actions.act(action, path, name);
      }
    });
  }

  private folderItems(path: string): MenuItem[] {
    return [
      { label: t("New Folder…"), action: () => this.askNew("new_folder", path) },
      { label: t("New File…"), action: () => this.askNew("new_file", path) },
    ];
  }
}
