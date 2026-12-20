import path from "node:path";

import type { MenuItemConstructorOptions } from "electron";

/**
 * A key combination as `src/menu.json` writes it: a key named as KeyboardEvent.code names it, with what is held.
 */
export interface MenuShortcut {
  code: string;
  shift?: boolean;
  alt?: boolean;
  control?: boolean;
}

/**
 * A command as `src/menu.json` writes it, with its shortcut, and its Mac shortcut where that differs.
 */
export interface MenuCommand {
  id: string;
  label: string;
  shortcut?: MenuShortcut;
  macShortcut?: MenuShortcut;
}

/**
 * An entry in a menu: a command, a submenu, or a name standing for the items a platform expects.
 */
export type MenuDefinition = MenuCommand | MenuGroup | string;

/**
 * A menu of the menu bar, or a submenu.
 */
export interface MenuGroup {
  title: string;
  items: MenuDefinition[];
}

/** The id of the menu bar's Quit command, which the shell asks the page about itself. */
export const QUIT_ID = "quit";

const KEY_NAMES: Record<string, string> = {
  Comma: ",",
  Period: ".",
  Enter: "Enter",
  ArrowLeft: "Left",
  ArrowRight: "Right",
  ArrowUp: "Up",
  ArrowDown: "Down",
};

/**
 * Return true if the backend's address is what `python -m ui` passes: a loopback WebSocket URL with a URL-safe token.
 *
 * Anything else means the window was not started by Humbug.
 */
export function isPlainUrl(url: string): boolean {
  return url.startsWith("ws://127.0.0.1:") && /^[A-Za-z0-9:/?=._~-]+$/.test(url);
}

/**
 * Return a command's accelerator on a platform: its Mac shortcut on a Mac, where it has one.
 *
 * The modifier is Command on a Mac and Control elsewhere, or the Mac's
 * Control key where the shortcut asks for it, with Alt and Shift as it has them.
 */
export function accelerator(command: MenuCommand, mac: boolean): string | undefined {
  const shortcut = mac ? (command.macShortcut ?? command.shortcut) : command.shortcut;
  if (shortcut === undefined) {
    return undefined;
  }

  const key = KEY_NAMES[shortcut.code] ?? shortcut.code.replace(/^(Key|Digit)/, "");
  const modifier = mac && shortcut.control === true ? "Ctrl" : "CmdOrCtrl";
  const alt = shortcut.alt === true ? "+Alt" : "";
  const shift = shortcut.shift === true ? "+Shift" : "";
  return `${modifier}${alt}${shift}+${key}`;
}

/**
 * Return the items a name in the menu definition stands for.
 *
 * The names stand for the items macOS expects every app to have, and for the
 * clipboard commands the page relies on there.  Elsewhere they stand for
 * nothing, since the page copies and pastes without a menu.
 */
function namedItems(name: string, mac: boolean): (MenuItemConstructorOptions | "separator")[] {
  if (name === "separator") {
    return ["separator"];
  }

  if (!mac) {
    return [];
  }

  switch (name) {
    case "app":
      return [{ role: "services" }, "separator", { role: "hide" }, { role: "hideOthers" }, { role: "unhide" }, "separator"];
    case "edit":
      return [
        "separator",
        { role: "undo" },
        { role: "redo" },
        "separator",
        { role: "cut" },
        { role: "copy" },
        { role: "paste" },
        { role: "selectAll" },
      ];
    case "fullscreen":
      return [{ role: "togglefullscreen" }];
    case "window":
      return [{ role: "minimize" }, { role: "zoom" }];
    default:
      return [];
  }
}

/**
 * Make a menu's items, leaving out separators with nothing to separate and submenus with nothing in them.
 */
function menuItems(definitions: MenuDefinition[], mac: boolean, choose: (id: string) => void): MenuItemConstructorOptions[] {
  const entries: (MenuItemConstructorOptions | "separator")[] = [];
  for (const definition of definitions) {
    if (typeof definition === "string") {
      entries.push(...namedItems(definition, mac));
    } else if ("items" in definition) {
      const submenu = menuItems(definition.items, mac, choose);
      if (submenu.length > 0) {
        entries.push({ label: definition.title, submenu });
      }
    } else {
      const { id, label } = definition;
      entries.push({ id, label, accelerator: accelerator(definition, mac), click: () => choose(id) });
    }
  }

  const items: MenuItemConstructorOptions[] = [];
  let separate = false;
  for (const entry of entries) {
    if (entry === "separator") {
      separate = items.length > 0;
    } else {
      if (separate) {
        items.push({ type: "separator" });
        separate = false;
      }

      items.push(entry);
    }
  }

  return items;
}

/**
 * Return the menu bar's template, from its definition.
 *
 * It has the Qt desktop's menus, with the commands the window has.  It has no
 * Close Window, whose Command-W would take the page's Close Tab, and no Reload,
 * which would drop the page's connection to Humbug.
 */
export function menuTemplate(menus: MenuGroup[], mac: boolean, choose: (id: string) => void): MenuItemConstructorOptions[] {
  return menus.flatMap((menu) => {
    const submenu = menuItems(menu.items, mac, choose);
    return submenu.length > 0 ? [{ label: menu.title, submenu }] : [];
  });
}

/**
 * Return the file of the page's build a request for a path asks for, or null if it names nothing inside the build.
 */
export function pageFile(root: string, requestPath: string): string | null {
  let decoded: string;
  try {
    decoded = decodeURIComponent(requestPath);
  } catch {
    return null;
  }

  const relative = decoded === "/" || decoded === "" ? "index.html" : decoded.replace(/^\/+/, "");
  const file = path.resolve(root, relative);
  return file.startsWith(path.resolve(root) + path.sep) ? file : null;
}
