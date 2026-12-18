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
 * mindspace itself, which is always open.
 */
export class FolderTree {
  private readonly contents = new Map<string, FolderEntry[]>();
  private readonly expanded = new Set<string>([""]);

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
    if (this.expanded.has(path)) {
      this.collapse(path);
    } else {
      this.expanded.add(path);
    }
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
    add("", 0);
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
