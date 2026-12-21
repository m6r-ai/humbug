import path from "node:path";

import type { BrowserWindowConstructorOptions, MenuItemConstructorOptions } from "electron";

/**
 * A key combination as `src/menu.json` writes it: a key named as KeyboardEvent.code names it, with what is held.
 */
export interface MenuShortcut {
  code: string;
  shift?: boolean;
  alt?: boolean;
  control?: boolean;
  /** Held without Command or Control, as Qt's Alt+Down is. */
  bare?: boolean;
}

/**
 * A command as `src/menu.json` writes it, with its shortcut, and its Mac shortcut where that differs.
 */
export interface MenuCommand extends Translated {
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
export interface MenuGroup extends Translated {
  title: string;
  items: MenuDefinition[];
}

/**
 * A menu's or a command's name in French and in Arabic, beside its English.
 */
export interface Translated {
  fr?: string;
  ar?: string;
}

/** The languages the menu bar is written in, as the user's settings name them. */
export const MENU_LANGUAGES = ["EN", "FR", "AR"] as const;

export type MenuLanguage = (typeof MENU_LANGUAGES)[number];

/**
 * Return a menu's or a command's name in a language, or its English if it has none in that language.
 */
export function nameIn(english: string, translated: Translated, language: MenuLanguage): string {
  return (language === "FR" ? translated.fr : language === "AR" ? translated.ar : undefined) ?? english;
}

/** The id of the menu bar's Quit command, which the shell asks the page about itself. */
export const QUIT_ID = "quit";

/** The id of the menu bar's Recent Mindspaces command, which the shell shows as a submenu of the mindspaces themselves. */
export const RECENT_ID = "recentMindspaces";

/** What the shell reports when the user chooses a recent mindspace, followed by its path.  The page matches it. */
export const RECENT_PREFIX = "openRecentMindspace:";

/** The most recent mindspaces the menu bar lists, and the longest path it takes for one. */
const MAX_RECENT = 20;
const MAX_RECENT_PATH = 4096;

/**
 * Return the recent mindspaces the page sent, most recent first, or null if what it sent is not a list of them.
 */
export function recentPaths(value: unknown): string[] | null {
  if (!Array.isArray(value)) {
    return null;
  }

  const paths = value.slice(0, MAX_RECENT);
  return paths.every((entry) => typeof entry === "string" && entry !== "" && entry.length <= MAX_RECENT_PATH)
    ? (paths as string[])
    : null;
}

/**
 * Return the last name in a folder's path.
 */
function folderName(folder: string): string {
  const parts = folder.split(/[\\/]/).filter((part) => part !== "");
  return parts[parts.length - 1] ?? folder;
}

/**
 * Return the Recent Mindspaces submenu: each mindspace by its folder's name, or by its whole path where two share a name.
 *
 * It is disabled when there are none, as the Qt desktop's is.  Elsewhere than
 * a Mac an ampersand marks a menu's access key, so one in a path is doubled to
 * be shown as itself.
 */
function recentMenu(
  command: MenuCommand,
  recent: string[],
  mac: boolean,
  choose: (id: string) => void,
  language: MenuLanguage,
): MenuItemConstructorOptions {
  const names = recent.map(folderName);
  const submenu = recent.map((folder, index): MenuItemConstructorOptions => {
    const shared = names.filter((name) => name === names[index]).length > 1;
    const label = shared ? folder : names[index];
    return { label: mac ? label : label.replace(/&/g, "&&"), click: () => choose(`${RECENT_PREFIX}${folder}`) };
  });
  // The command opens the picker, so its name ends in an ellipsis; a submenu's does not.
  const label = nameIn(command.label, command, language).replace(/…$/, "");
  return { id: RECENT_ID, label, submenu, enabled: submenu.length > 0 };
}

const KEY_NAMES: Record<string, string> = {
  Comma: ",",
  Period: ".",
  BracketLeft: "[",
  BracketRight: "]",
  Backslash: "\\",
  Equal: "=",
  Minus: "-",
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
  const modifier = shortcut.bare === true ? "" : mac && shortcut.control === true ? "Ctrl" : "CmdOrCtrl";
  const parts = [modifier, shortcut.alt === true ? "Alt" : "", shortcut.shift === true ? "Shift" : "", key];
  return parts.filter((part) => part !== "").join("+");
}

/**
 * Return the items a name in the menu definition stands for.
 *
 * "edit" stands for the clipboard and undo commands and "zoom" for the page's
 * zoom, on every platform, as the Qt desktop has them.  Elsewhere than a Mac
 * the clipboard's shortcuts are shown but left to the page, so a terminal still
 * has Control-C.  The other names stand for the items macOS expects every app
 * to have, and for nothing elsewhere.
 */
function namedItems(name: string, mac: boolean): (MenuItemConstructorOptions | "separator")[] {
  if (name === "separator") {
    return ["separator"];
  }

  if (name === "edit") {
    const page = mac ? {} : { registerAccelerator: false };
    return [
      "separator",
      { role: "undo", ...page },
      { role: "redo", ...page },
      "separator",
      { role: "cut", ...page },
      { role: "copy", ...page },
      { role: "paste", ...page },
      { role: "selectAll", ...page },
    ];
  }

  if (name === "zoom") {
    return [{ role: "zoomIn", accelerator: "CmdOrCtrl+=" }, { role: "zoomOut" }, { role: "resetZoom" }];
  }

  if (!mac) {
    return [];
  }

  switch (name) {
    case "app":
      return [{ role: "services" }, "separator", { role: "hide" }, { role: "hideOthers" }, { role: "unhide" }, "separator"];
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
function menuItems(
  definitions: MenuDefinition[],
  mac: boolean,
  choose: (id: string) => void,
  language: MenuLanguage,
  recent: string[],
): MenuItemConstructorOptions[] {
  const entries: (MenuItemConstructorOptions | "separator")[] = [];
  for (const definition of definitions) {
    if (typeof definition === "string") {
      entries.push(...namedItems(definition, mac));
    } else if ("items" in definition) {
      const submenu = menuItems(definition.items, mac, choose, language, recent);
      if (submenu.length > 0) {
        entries.push({ label: nameIn(definition.title, definition, language), submenu });
      }
    } else if (definition.id === RECENT_ID) {
      entries.push(recentMenu(definition, recent, mac, choose, language));
    } else {
      const { id } = definition;
      const label = nameIn(definition.label, definition, language);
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
 * Return the menu bar's template, from its definition, in a language.
 *
 * It has the Qt desktop's menus, with the commands the window has.  It has no
 * Close Window, whose Command-W would take the page's Close Tab, and no Reload,
 * which would drop the page's connection to Humbug.  Recent Mindspaces lists
 * the mindspaces the page last said were recent.
 */
export function menuTemplate(
  menus: MenuGroup[],
  mac: boolean,
  choose: (id: string) => void,
  language: MenuLanguage = "EN",
  recent: string[] = [],
): MenuItemConstructorOptions[] {
  return menus.flatMap((menu) => {
    const submenu = menuItems(menu.items, mac, choose, language, recent);
    return submenu.length > 0 ? [{ label: nameIn(menu.title, menu, language), submenu }] : [];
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

/**
 * Return how the window's frame is drawn on a platform.
 *
 * On a Mac the page's title bar is the window's: the frame's title is hidden,
 * and its close, minimise and zoom buttons sit in the page's bar, centred in
 * its height.  Elsewhere the system draws the frame, above the page.
 */
export function windowFrame(mac: boolean): BrowserWindowConstructorOptions {
  return mac ? { titleBarStyle: "hidden", trafficLightPosition: { x: 14, y: 12 } } : {};
}

/**
 * An area of the window, in the page's own pixels.
 */
export interface CaptureArea {
  x: number;
  y: number;
  width: number;
  height: number;
}

/** The largest area the page may ask to be photographed, on each side. */
const MAX_CAPTURE_SIDE = 16384;

/**
 * Return the area of the window the page asked to be photographed, or null if what it sent is not one.
 */
export function captureArea(value: unknown): CaptureArea | null {
  if (typeof value !== "object" || value === null) {
    return null;
  }

  const { x, y, width, height } = value as Record<string, unknown>;
  const sides = [x, y, width, height];
  if (!sides.every((side) => typeof side === "number" && Number.isFinite(side) && side >= 0 && side <= MAX_CAPTURE_SIDE)) {
    return null;
  }

  const area = { x: Math.round(x as number), y: Math.round(y as number), width: Math.round(width as number), height: Math.round(height as number) };
  return area.width > 0 && area.height > 0 ? area : null;
}

/** The most text the page may ask the shell to save or share: more than any message holds. */
const MAX_TEXT = 16 * 1024 * 1024;

/** Text the page asks the shell to save in a file the user chooses, with the name the file is offered with. */
export interface SavedText {
  name: string;
  text: string;
}

/**
 * Return the text and suggested file name the page sent to be saved, or null if what it sent is not that.
 *
 * The name is only offered in the system's save dialog, which decides where the
 * file goes, so a name holding a folder or a hidden file's dot is refused.
 */
export function savedText(value: unknown): SavedText | null {
  if (typeof value !== "object" || value === null) {
    return null;
  }

  const { name, text } = value as Record<string, unknown>;
  if (typeof name !== "string" || typeof text !== "string" || text.length > MAX_TEXT) {
    return null;
  }

  const plain = name.length > 0 && name.length <= 255 && !/[/\\:\0]/.test(name) && !name.startsWith(".");
  return plain ? { name, text } : null;
}

/** Return the text the page sent to be shared, or null if it is not text a share can take. */
export function sharedText(value: unknown): string | null {
  return typeof value === "string" && value.length > 0 && value.length <= MAX_TEXT ? value : null;
}

/** Where and how big the window was, and how it was shown, when it last closed. */
export interface WindowState {
  x: number;
  y: number;
  width: number;
  height: number;
  maximized: boolean;
  fullScreen: boolean;
  zoom: number;
}

/** A part of the screen a window can be put in. */
export interface ScreenArea {
  x: number;
  y: number;
  width: number;
  height: number;
}

/** The least of the window that must be on a screen for it to be put back where it was. */
const ON_SCREEN = 100;

/**
 * Return the window's saved state, if it is one and the window would still be seen where it was.
 *
 * A window left on a screen no longer connected would open out of sight, so
 * one whose title bar would not be on any screen is not put back.  A size
 * bigger than the screen it is on is brought within it.
 */
export function restoredState(saved: unknown, screens: ScreenArea[]): WindowState | null {
  if (typeof saved !== "object" || saved === null) {
    return null;
  }

  const { x, y, width, height, maximized, fullScreen, zoom } = saved as Record<string, unknown>;
  const numbers = [x, y, width, height, zoom];
  if (!numbers.every((value) => typeof value === "number" && Number.isFinite(value)) || typeof maximized !== "boolean" || typeof fullScreen !== "boolean") {
    return null;
  }

  const state = { x: x as number, y: y as number, width: width as number, height: height as number, maximized, fullScreen, zoom: zoom as number };
  const screen = screens.find((area) => overlap(state.x, state.width, area.x, area.width) >= ON_SCREEN && state.y >= area.y && state.y < area.y + area.height - 32);
  if (screen === undefined || state.width < 320 || state.height < 240 || state.zoom < 0.25 || state.zoom > 5) {
    return null;
  }

  return { ...state, width: Math.min(state.width, screen.width), height: Math.min(state.height, screen.height) };
}

function overlap(start: number, length: number, otherStart: number, otherLength: number): number {
  return Math.min(start + length, otherStart + otherLength) - Math.max(start, otherStart);
}

/** A desktop notification the page asks for, about one of its tabs. */
export interface Notice {
  title: string;
  body: string;
  contextId: string;
}

/** Return the notification the page sent, or null if what it sent is not one. */
export function notice(value: unknown): Notice | null {
  if (typeof value !== "object" || value === null) {
    return null;
  }

  const { title, body, contextId } = value as Record<string, unknown>;
  const fits = (text: unknown, most: number): text is string => typeof text === "string" && text.length > 0 && text.length <= most;
  return fits(title, 200) && fits(body, 500) && fits(contextId, 200) ? { title, body, contextId } : null;
}
