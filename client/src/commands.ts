import { language } from "./i18n.ts";
import menu from "./menu.json" with { type: "json" };

/**
 * A key combination: a key, named as KeyboardEvent.code names it, with Shift and Alt as held.
 *
 * Every shortcut also holds Command on a Mac and Control elsewhere, as Qt's
 * "Ctrl" does, so the window's shortcuts are the Qt desktop's.  A Mac
 * shortcut with `control` holds the Control key instead, as Qt's "Meta" does.
 */
export interface Shortcut {
  code: string;
  shift?: boolean;
  alt?: boolean;
  control?: boolean;
  /** Held without Command or Control, as Qt's Alt+Down is. */
  bare?: boolean;
}

/**
 * Something the window can be asked to do from its menu bar or the keyboard.
 */
export interface Command {
  id: string;
  label: string;
  /** The label in French and in Arabic. */
  fr?: string;
  ar?: string;
  shortcut?: Shortcut;
  /** The shortcut on a Mac, where it differs. */
  macShortcut?: Shortcut;
}

/**
 * Return a command's shortcut on a platform.
 */
export function shortcutOf(command: Command, mac: boolean): Shortcut | undefined {
  return mac ? (command.macShortcut ?? command.shortcut) : command.shortcut;
}

/**
 * An entry in a menu: a command, a submenu, or a name the window's shell fills in (a separator, or a platform's own items).
 */
const KEY_NAMES: Record<string, string> = {
  Comma: ",",
  BracketLeft: "[",
  BracketRight: "]",
  Backslash: "\\",
  PageUp: "PgUp",
  PageDown: "PgDn",
  Enter: "Enter",
  ArrowLeft: "←",
  ArrowRight: "→",
  ArrowUp: "↑",
  ArrowDown: "↓",
};

/**
 * Return how a command's shortcut is written on a platform: with the Mac's symbols, or as "Ctrl+Shift+F" elsewhere.
 */
export function shortcutLabel(command: Command, mac: boolean): string {
  const shortcut = shortcutOf(command, mac);
  if (shortcut === undefined) {
    return "";
  }

  const key = KEY_NAMES[shortcut.code] ?? shortcut.code.replace(/^(Key|Digit)/, "");
  if (mac) {
    const modifier = shortcut.bare === true ? "" : shortcut.control === true ? "⌃" : "⌘";
    return `${shortcut.alt === true ? "⌥" : ""}${shortcut.shift === true ? "⇧" : ""}${modifier}${key}`;
  }

  return [shortcut.bare === true ? "" : "Ctrl", shortcut.alt === true ? "Alt" : "", shortcut.shift === true ? "Shift" : "", key]
    .filter((part) => part !== "")
    .join("+");
}

export type MenuEntry = Command | { title: string; items: MenuEntry[] } | string;

/**
 * A menu in the menu bar.
 */
export interface Menu {
  title: string;
  /** The title in French and in Arabic. */
  fr?: string;
  ar?: string;
  items: MenuEntry[];
}

/** The menu bar, which the window's shell builds from the same file. */
export const MENU_BAR: Menu[] = menu;

function commandsIn(entries: MenuEntry[]): Command[] {
  return entries.flatMap((entry) => {
    if (typeof entry === "string") {
      return [];
    }

    return "items" in entry ? commandsIn(entry.items) : [entry];
  });
}

/** Every command in the menu bar. */
export const COMMANDS: Command[] = MENU_BAR.flatMap((each) => commandsIn(each.items));

/**
 * The parts of a key press a shortcut is matched against.
 */
export interface KeyPress {
  code: string;
  ctrlKey: boolean;
  metaKey: boolean;
  shiftKey: boolean;
  altKey: boolean;
}

/**
 * Return the command a key press is the shortcut for, if any.
 *
 * Every modifier must be as the shortcut has it, so a shortcut never takes a
 * key press that also holds a modifier it does not name.
 */
export function commandFor(press: KeyPress, mac: boolean): Command | undefined {
  return COMMANDS.find((command) => {
    const shortcut = shortcutOf(command, mac);
    if (shortcut === undefined) {
      return false;
    }

    const control = mac && shortcut.control === true;
    const mod =
      shortcut.bare === true
        ? !press.metaKey && !press.ctrlKey
        : mac && !control
          ? press.metaKey && !press.ctrlKey
          : press.ctrlKey && !press.metaKey;
    return (
      mod &&
      shortcut.code === press.code &&
      (shortcut.shift ?? false) === press.shiftKey &&
      (shortcut.alt ?? false) === press.altKey
    );
  });
}

/** How long after a shortcut runs a command that the menu bar's report of the same command is taken to be that key press. */
export const SAME_PRESS_MS = 500;

/**
 * Runs each command once, whether a shortcut reaches the page, the menu bar, or both.
 *
 * Which of the two sees a shortcut differs between platforms, so the page
 * runs a shortcut it sees and the menu bar's report of the same command,
 * arriving straight after, is taken to be that same key press.
 */
export class CommandRunner {
  private lastShortcut: { id: string; at: number } | null = null;

  /** Note that a shortcut ran a command at a time, in milliseconds. */
  ranShortcut(id: string, at: number): void {
    this.lastShortcut = { id, at };
  }

  /** Return true if the menu bar's report of a command, at a time, is a choice of its own rather than a shortcut already run. */
  isNewChoice(id: string, at: number): boolean {
    const last = this.lastShortcut;
    if (last !== null && last.id === id && at - last.at <= SAME_PRESS_MS) {
      this.lastShortcut = null;
      return false;
    }

    return true;
  }
}

/**
 * Return a command's label in the window's language, as the menu bar shows it.
 */
export function commandLabel(command: Command): string {
  const chosen = language();
  return (chosen === "FR" ? command.fr : chosen === "AR" ? command.ar : undefined) ?? command.label;
}

/**
 * Return a menu's title in the window's language, as the menu bar shows it.
 */
export function menuTitle(menu: Menu): string {
  const chosen = language();
  return (chosen === "FR" ? menu.fr : chosen === "AR" ? menu.ar : undefined) ?? menu.title;
}

/**
 * A menu's commands that have a shortcut, as the keyboard shortcuts sheet lists them.
 */
export interface ShortcutGroup {
  title: string;
  shortcuts: { id: string; label: string; keys: string }[];
}

/**
 * Return the shortcuts of each menu whose label or keys hold a query, ignoring case; every shortcut for an empty query.
 */
export function shortcutGroups(mac: boolean, query = ""): ShortcutGroup[] {
  const wanted = query.trim().toLowerCase();
  return MENU_BAR.map((menu) => ({
    title: menuTitle(menu),
    shortcuts: commandsIn(menu.items)
      .filter((command) => shortcutOf(command, mac) !== undefined)
      .map((command) => ({ id: command.id, label: commandLabel(command).replace(/…$/, ""), keys: shortcutLabel(command, mac) }))
      .filter((shortcut) => wanted === "" || shortcut.label.toLowerCase().includes(wanted) || shortcut.keys.toLowerCase().includes(wanted)),
  })).filter((group) => group.shortcuts.length > 0);
}
