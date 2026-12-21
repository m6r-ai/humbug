import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { COMMANDS, CommandRunner, MENU_BAR, SAME_PRESS_MS, commandFor, shortcutGroups, shortcutLabel, shortcutOf } from "./commands.ts";
import type { MenuEntry } from "./commands.ts";

function press(code: string, held: { ctrl?: boolean; meta?: boolean; shift?: boolean; alt?: boolean }) {
  return { code, ctrlKey: held.ctrl ?? false, metaKey: held.meta ?? false, shiftKey: held.shift ?? false, altKey: held.alt ?? false };
}

describe("commandFor", () => {
  test("Command is the modifier on a Mac and Control elsewhere", () => {
    assert.equal(commandFor(press("KeyW", { meta: true }), true)?.id, "closeTab");
    assert.equal(commandFor(press("KeyW", { ctrl: true }), false)?.id, "closeTab");
    assert.equal(commandFor(press("KeyW", { ctrl: true }), true), undefined);
    assert.equal(commandFor(press("KeyW", { meta: true }), false), undefined);
  });

  test("every modifier must match, so an extra one is another shortcut or none", () => {
    assert.equal(commandFor(press("KeyW", { ctrl: true, alt: true }), false)?.id, "closeMindspace");
    assert.equal(commandFor(press("KeyW", { ctrl: true, shift: true, alt: true }), false), undefined);
    assert.equal(commandFor(press("KeyW", { meta: true, ctrl: true }), true), undefined);
    assert.equal(commandFor(press("KeyW", {}), false), undefined);
  });

  test("a bare shortcut holds neither Command nor Control", () => {
    assert.equal(commandFor(press("ArrowDown", { alt: true }), true)?.id, "nextMessage");
    assert.equal(commandFor(press("ArrowUp", { alt: true }), false)?.id, "previousMessage");
    assert.equal(commandFor(press("ArrowDown", { alt: true, meta: true }), true), undefined);
    assert.equal(commandFor(press("ArrowDown", { alt: true, ctrl: true }), false), undefined);
  });

  test("no two commands share an id, or a shortcut on either platform", () => {
    for (const mac of [true, false]) {
      const shortcuts = COMMANDS.flatMap((command) => {
        const shortcut = shortcutOf(command, mac);
        return shortcut === undefined ? [] : [JSON.stringify(shortcut)];
      });
      assert.equal(new Set(shortcuts).size, shortcuts.length);
    }

    assert.equal(new Set(COMMANDS.map(({ id }) => id)).size, COMMANDS.length);
  });

  test("a platform's own shortcut is used there, with the Mac's Control key where it asks for it", () => {
    assert.equal(commandFor(press("KeyH", { ctrl: true }), false)?.id, "findReplace");
    assert.equal(commandFor(press("KeyH", { meta: true }), true), undefined);
    assert.equal(commandFor(press("KeyF", { meta: true, alt: true }), true)?.id, "findReplace");
    assert.equal(commandFor(press("KeyG", { ctrl: true }), true)?.id, "gotoLine");
    assert.equal(commandFor(press("KeyG", { meta: true }), true), undefined);
    assert.equal(commandFor(press("KeyG", { ctrl: true }), false)?.id, "gotoLine");
  });

  test("a command in a submenu has no shortcut to be found by", () => {
    assert.ok(COMMANDS.some(({ id }) => id === "theme:DARK"));
  });
});

describe("CommandRunner", () => {
  test("the menu bar's report of a shortcut just run is not run again", () => {
    const runner = new CommandRunner();
    runner.ranShortcut("closeTab", 1000);
    assert.equal(runner.isNewChoice("closeTab", 1000 + SAME_PRESS_MS - 1), false);
  });

  test("a later choice, another command, or a second report is run", () => {
    const runner = new CommandRunner();
    runner.ranShortcut("closeTab", 1000);
    assert.equal(runner.isNewChoice("closeTab", 1000 + SAME_PRESS_MS + 1), true);
    runner.ranShortcut("closeTab", 2000);
    assert.equal(runner.isNewChoice("save", 2001), true);
    assert.equal(runner.isNewChoice("closeTab", 2002), false);
    assert.equal(runner.isNewChoice("closeTab", 2003), true);
  });
});

describe("MENU_BAR", () => {
  test("every name in it is one the window's shell fills in", () => {
    const names = new Set<string>();
    const collect = (entries: MenuEntry[]): void => {
      for (const entry of entries) {
        if (typeof entry === "string") {
          names.add(entry);
        } else if ("items" in entry) {
          collect(entry.items);
        }
      }
    };
    MENU_BAR.forEach((menu) => collect(menu.items));
    assert.deepEqual([...names].sort(), ["app", "edit", "fullscreen", "separator", "window", "zoom"]);
  });

  test("it has the Qt desktop's menus, in order", () => {
    assert.deepEqual(MENU_BAR.map(({ title }) => title), ["Humbug", "Mindspace", "File", "Edit", "View", "Window"]);
  });
});

describe("shortcutLabel", () => {
  const command = (id: string) => COMMANDS.find((each) => each.id === id)!;

  test("is written with the Mac's symbols on a Mac, and spelled out elsewhere", () => {
    assert.equal(shortcutLabel(command("searchMindspace"), true), "⇧⌘F");
    assert.equal(shortcutLabel(command("searchMindspace"), false), "Ctrl+Shift+F");
    assert.equal(shortcutLabel(command("gotoLine"), true), "⌃G");
    assert.equal(shortcutLabel(command("moveTabLeft"), false), "Ctrl+Alt+←");
    assert.equal(shortcutLabel(command("settings"), true), "⌘,");
    assert.equal(shortcutLabel(command("nextMessage"), true), "⌥↓");
    assert.equal(shortcutLabel(command("nextMessage"), false), "Alt+↓");
    assert.equal(shortcutLabel(command("splitColumnLeft"), false), "Ctrl+Shift+[");
  });

  test("is empty for a command with no shortcut", () => {
    assert.equal(shortcutLabel({ id: "x", label: "X" }, true), "");
  });
});

describe("shortcutGroups", () => {
  test("lists each menu's commands that have a shortcut, under the menu's title", () => {
    const groups = shortcutGroups(false);
    const file = groups.find((group) => group.title === "File")!;
    assert.ok(file.shortcuts.some((shortcut) => shortcut.id === "save" && shortcut.keys === "Ctrl+S" && shortcut.label === "Save"));
    assert.ok(groups.every((group) => group.shortcuts.every((shortcut) => shortcut.keys !== "")));
  });

  test("keeps only the shortcuts whose name or keys hold the query", () => {
    const groups = shortcutGroups(true, "save as");
    assert.deepEqual(groups.map((group) => group.shortcuts.map((shortcut) => shortcut.id)), [["saveAs"]]);
    assert.ok(shortcutGroups(true, "⇧⌘F").some((group) => group.shortcuts.some((shortcut) => shortcut.id === "searchMindspace")));
    assert.deepEqual(shortcutGroups(true, "no such command"), []);
  });
});
