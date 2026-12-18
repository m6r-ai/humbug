import { askText } from "./confirm.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";
import type { ConversationNode, ConversationsMessage } from "./protocol.ts";

/**
 * What the Conversations panel asks of Humbug.
 */
export interface ConversationsPanelActions {
  open(path: string, ephemeral: boolean): void;
  /** Pin, rename, duplicate, delete, or make a folder or conversation in, a conversation or folder. */
  act(action: string, path: string, fields?: Record<string, string>): void;
}

/**
 * The Conversations panel: the mindspace's conversations in their folders, each with those delegated from it beneath it.
 *
 * Pinned conversations and folders are listed first, under Pinned.  A click
 * opens a conversation in a tab the next one opened replaces, and a double
 * click opens it to stay.  A folder or a conversation with others beneath it
 * can be closed and opened again.  The menu pins, renames, duplicates and
 * deletes, and makes folders and conversations; Humbug asks before it deletes.
 */
export class ConversationsPanel {
  readonly element: HTMLElement;
  private readonly list: HTMLElement;
  private readonly actions: ConversationsPanelActions;
  private readonly collapsed = new Set<string>();
  private message: ConversationsMessage = { type: "conversations", pinned: [], tree: [] };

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
    this.draw();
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
      rows.push(this.heading("Pinned"));
      add(this.message.pinned, 0, "pinned");
      rows.push(this.heading("All Conversations"));
    }

    add(this.message.tree, 0, "tree");
    if (this.message.tree.length === 0) {
      const empty = document.createElement("div");
      empty.className = "panel-empty";
      empty.textContent = "No conversations yet.";
      rows.push(empty);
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
    item.className = node.is_dir ? "file-row folder" : "file-row";
    item.setAttribute("role", "treeitem");
    item.title = node.path;
    item.style.paddingLeft = `${8 + depth * 14}px`;
    const marker = document.createElement("span");
    marker.className = "file-marker";
    const expandable = node.children.length > 0 || node.is_dir;
    const open = !this.collapsed.has(key);
    marker.textContent = expandable ? (open ? "▾" : "▸") : "";
    if (expandable) {
      item.setAttribute("aria-expanded", String(open));
    }

    const name = document.createElement("span");
    name.className = "file-name";
    name.textContent = node.name;
    item.append(marker, name);
    if (node.pinned) {
      const pin = document.createElement("span");
      pin.className = "conversation-pin";
      pin.textContent = "📌";
      pin.title = "Pinned";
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
    item.addEventListener("click", () => (node.is_dir ? toggle() : this.actions.open(node.path, true)));
    item.addEventListener("dblclick", () => {
      if (!node.is_dir) {
        this.actions.open(node.path, false);
      }
    });
    item.addEventListener("contextmenu", (event) => showMenu(event, this.nodeItems(node)));
    return item;
  }

  private nodeItems(node: ConversationNode): MenuItem[] {
    const items: MenuItem[] = node.is_dir
      ? this.folderItems(node.path)
      : [
          { label: "Open", action: () => this.actions.open(node.path, false) },
          { label: "Duplicate", action: () => this.actions.act("duplicate", node.path) },
        ];
    items.push(
      {
        label: node.pinned ? "Unpin" : "Pin",
        action: node.pinned || node.can_pin ? () => this.actions.act(node.pinned ? "unpin" : "pin", node.path) : null,
      },
      {
        label: "Rename…",
        action: () =>
          askText(`Rename ${node.name} to:`, node.name, "Rename", (name) => {
            if (name !== null) {
              this.actions.act("rename", node.path, { name });
            }
          }),
      },
      { label: "Delete…", action: () => this.actions.act("delete", node.path) },
    );
    return items;
  }

  private folderItems(path: string): MenuItem[] {
    return [
      { label: "New Conversation", action: () => this.actions.act("new_conversation", path) },
      {
        label: "New Folder…",
        action: () =>
          askText("Name the new folder:", "", "Make Folder", (name) => {
            if (name !== null) {
              this.actions.act("new_folder", path, { name });
            }
          }),
      },
    ];
  }
}
