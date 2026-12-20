import type { FolderEntry, FolderMessage } from "./protocol.ts";

/**
 * A row of the Files panel: a file or folder, how deep it is, and whether it is open.
 */
export interface FileRow {
  path: string;
  name: string;
  depth: number;
  isDir: boolean;
  expanded: boolean;
}

/**
 * Return the mindspace-relative path of an entry in a folder.
 */
export function childPath(folder: string, name: string): string {
  return folder === "" ? name : `${folder}/${name}`;
}

/**
 * The mindspace's folders as the Files panel shows them: which are open, and what each holds.
 *
 * Humbug sends each open folder's entries, and again whenever they change.
 * The tree asks only for the folders the user has opened, and for the
 * mindspace itself, which is always asked for.  The mindspace is the tree's
 * first row, named as its folder is; closing it hides the rest, and keeps
 * which folders were open for when it opens again.
 */
export class FolderTree {
  private readonly contents = new Map<string, FolderEntry[]>();
  private readonly expanded = new Set<string>([""]);
  private rootOpen = true;
  private readonly rootName: string;

  constructor(rootName = "") {
    this.rootName = rootName;
  }

  /**
   * Take a folder's entries.  A folder that has gone is closed, with every folder inside it.
   */
  receive(message: FolderMessage): void {
    if (message.missing && message.path !== "") {
      this.collapse(message.path);
      return;
    }

    this.contents.set(message.path, message.entries);
  }

  /**
   * Open a closed folder, or close an open one with every folder inside it.
   */
  toggle(path: string): void {
    if (path === "") {
      this.rootOpen = !this.rootOpen;
    } else if (this.expanded.has(path)) {
      this.collapse(path);
    } else {
      this.expanded.add(path);
    }
  }

  /**
   * Open the folders a file is in, so its row is shown; return whether any was closed.
   */
  reveal(path: string): boolean {
    const parts = path.split("/").slice(0, -1);
    let changed = !this.rootOpen;
    this.rootOpen = true;
    for (let index = 1; index <= parts.length; index += 1) {
      const folder = parts.slice(0, index).join("/");
      if (!this.expanded.has(folder)) {
        this.expanded.add(folder);
        changed = true;
      }
    }

    return changed;
  }

  /**
   * Return the folders to ask Humbug for: the open ones, outermost first.
   */
  openFolders(): string[] {
    return [...this.expanded].sort();
  }

  /**
   * Return the rows to show, in order: each open folder's entries below it.
   */
  rows(): FileRow[] {
    const rows: FileRow[] = [];
    const add = (folder: string, depth: number): void => {
      for (const entry of this.contents.get(folder) ?? []) {
        const path = childPath(folder, entry.name);
        const expanded = entry.is_dir && this.expanded.has(path);
        rows.push({ path, name: entry.name, depth, isDir: entry.is_dir, expanded });
        if (expanded) {
          add(path, depth + 1);
        }
      }
    };
    rows.push({ path: "", name: this.rootName, depth: 0, isDir: true, expanded: this.rootOpen });
    if (this.rootOpen) {
      add("", 1);
    }

    return rows;
  }

  private collapse(path: string): void {
    for (const folder of [...this.expanded]) {
      if (folder === path || folder.startsWith(`${path}/`)) {
        this.expanded.delete(folder);
        this.contents.delete(folder);
      }
    }
  }
}
