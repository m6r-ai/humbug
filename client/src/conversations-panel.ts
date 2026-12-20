import { icon } from "./ui/icons.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { askText } from "./confirm.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";
import type { ConversationNode, ConversationsMessage } from "./protocol.ts";
import { t } from "./i18n.ts";

/**
 * What the Conversations panel asks of Humbug.
 */
export interface ConversationsPanelActions {
  /** Open a conversation, or its file in an editor or a preview. */
  open(path: string, ephemeral: boolean, contextType?: "editor" | "preview"): void;
  /** Pin, rename, duplicate, delete, or make a folder or conversation in, a conversation or folder. */
  act(action: string, path: string, fields?: Record<string, string>): void;
}

/**
 * The Conversations panel: the mindspace's conversations in their folders, each with those delegated from it beneath it.
 *
 * Pinned conversations and folders are listed first, under Pinned, and then
 * the conversations folder itself, holding the rest.  A click opens a
 * conversation in a tab the next one opened replaces, and a double click opens
 * it to stay.  A folder or a conversation with others beneath it can be closed
 * and opened again.  The menu pins, renames, duplicates and deletes, and makes
 * folders and conversations; Humbug asks before it deletes.  The conversation
 * of the focused tab is marked, and the row last clicked is where a new
 * conversation or folder goes.
 */
export class ConversationsPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly actions: ConversationsPanelActions;
  private readonly collapsed = new Set<string>();
  private message: ConversationsMessage = { type: "conversations", pinned: [], tree: [] };
  private selected: { path: string; isDir: boolean } | null = null;
  private active: string | null = null;

  constructor(actions: ConversationsPanelActions) {
    this.actions = actions;
    this.element = document.createElement("div");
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

  receive(message: ConversationsMessage): void {
    this.message = message;
    this.draw();
  }

  /** Forget what the panel showed of the mindspace that was open. */
  reset(): void {
    this.message = { type: "conversations", pinned: [], tree: [] };
    this.collapsed.clear();
    this.selected = null;
    this.active = null;
    this.draw();
  }

  /**
   * Mark the conversation of the focused tab, named relative to the conversations folder, or none.
   */
  setActive(path: string | null): void {
    if (path !== this.active) {
      this.active = path;
      this.draw();
    }
  }

  /**
   * Make a conversation or a folder where new ones go: in the selected folder, or beside the selected conversation.
   */
  makeNew(action: "new_conversation" | "new_folder"): void {
    const selected = this.selected;
    const folder = selected === null ? "" : selected.isDir ? selected.path : selected.path.slice(0, Math.max(0, selected.path.lastIndexOf("/")));
    if (action === "new_conversation") {
      this.actions.act("new_conversation", folder);
    } else {
      this.askFolder(folder);
    }
  }

  private draw(): void {
    const rows: HTMLElement[] = [];
    const add = (nodes: ConversationNode[], depth: number, section: string): void => {
      for (const node of nodes) {
        const key = `${section}:${node.path}`;
        rows.push(this.drawRow(node, depth, key));
        if (node.children.length > 0 && !this.collapsed.has(key)) {
          add(node.children, depth + 1, section);
        }
      }
    };
    if (this.message.pinned.length > 0) {
      rows.push(this.heading(t("Pinned")));
      add(this.message.pinned, 0, "pinned");
    }

    const root: ConversationNode = { name: t("Conversations"), path: "", is_dir: true, children: this.message.tree, pinned: false, can_pin: false };
    rows.push(this.drawRow(root, 0, "root"));
    if (!this.collapsed.has("root")) {
      add(this.message.tree, 1, "tree");
      if (this.message.tree.length === 0) {
        const empty = document.createElement("div");
        empty.className = "panel-empty";
        empty.textContent = t("No conversations yet.");
        rows.push(empty);
      }
    }

    this.list.replaceChildren(...rows);
  }

  private heading(text: string): HTMLElement {
    const heading = document.createElement("div");
    heading.className = "panel-heading";
    heading.textContent = text;
    return heading;
  }

  private drawRow(node: ConversationNode, depth: number, key: string): HTMLElement {
    const item = document.createElement("div");
    const isRoot = key === "root";
    const selected = this.selected !== null && this.selected.path === node.path && !isRoot;
    item.className = [
      "file-row",
      node.is_dir ? "folder" : "",
      isRoot ? "root" : "",
      selected ? "selected" : "",
      !node.is_dir && node.path === this.active ? "active" : "",
    ].filter((name) => name !== "").join(" ");
    item.setAttribute("role", "treeitem");
    item.setAttribute("aria-selected", String(selected));
    item.title = isRoot ? t("The conversations folder") : node.path;
    item.style.paddingLeft = `${8 + depth * 12}px`;
    const marker = document.createElement("span");
    marker.className = "file-marker";
    const expandable = node.children.length > 0 || node.is_dir;
    const open = !this.collapsed.has(key);
    if (expandable) {
      marker.append(icon(open ? "chevronDown" : "chevronRight", 12));
    }

    if (expandable) {
      item.setAttribute("aria-expanded", String(open));
    }

    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = node.name;
    const kind = isRoot
      ? fileIcon({ icon: "folder_root", accent: null }, 16, "var(--hb-file-folder-root)")
      : fileIcon({ icon: node.is_dir ? (open ? "folder_open" : "folder") : "conversation", accent: null });
    kind.classList.add("file-icon");
    item.append(marker, kind, name);
    if (node.pinned) {
      const pin = document.createElement("span");
      pin.className = "conversation-pin";
      pin.append(icon("pin", 12));
      pin.title = t("Pinned");
      item.append(pin);
    }

    const toggle = (): void => {
      if (open) {
        this.collapsed.add(key);
      } else {
        this.collapsed.delete(key);
      }

      this.draw();
    };
    marker.addEventListener("click", (event) => {
      if (expandable && !node.is_dir) {
        event.stopPropagation();
        toggle();
      }
    });
    item.addEventListener("click", () => {
      this.selected = isRoot ? null : { path: node.path, isDir: node.is_dir };
      if (node.is_dir) {
        toggle();
      } else {
        this.draw();
        this.actions.open(node.path, true);
      }
    });
    item.addEventListener("dblclick", () => {
      if (!node.is_dir) {
        this.actions.open(node.path, false);
      }
    });
    item.addEventListener("contextmenu", (event) => showMenu(event, isRoot ? this.folderItems("") : this.nodeItems(node)));
    return item;
  }

  private nodeItems(node: ConversationNode): MenuItem[] {
    const items: MenuItem[] = node.is_dir
      ? this.folderItems(node.path)
      : [
          { label: t("Open in Conversation"), action: () => this.actions.open(node.path, false) },
          { label: t("Open in Editor"), action: () => this.actions.open(node.path, false, "editor") },
          { label: t("Open in Preview"), action: () => this.actions.open(node.path, false, "preview") },
          { label: t("Duplicate"), action: () => this.actions.act("duplicate", node.path) },
        ];
    items.push(
      {
        label: node.pinned ? t("Unpin") : t("Pin"),
        action: node.pinned || node.can_pin ? () => this.actions.act(node.pinned ? "unpin" : "pin", node.path) : null,
      },
      {
        label: t("Rename…"),
        action: () =>
          askText(t("Rename {name} to:", { name: node.name }), node.name, t("Rename"), (name) => {
            if (name !== null) {
              this.actions.act("rename", node.path, { name });
            }
          }),
      },
      { label: t("Delete…"), action: () => this.actions.act("delete", node.path) },
    );
    return items;
  }

  private folderItems(path: string): MenuItem[] {
    return [
      { label: t("New Conversation"), action: () => this.actions.act("new_conversation", path) },
      { label: t("New Folder…"), action: () => this.askFolder(path) },
    ];
  }

  private askFolder(path: string): void {
    askText(t("Name the new folder:"), "", t("Make Folder"), (name) => {
      if (name !== null) {
        this.actions.act("new_folder", path, { name });
      }
    });
  }
}
