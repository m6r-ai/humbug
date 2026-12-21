import assert from "node:assert/strict";
import path from "node:path";
import { readFileSync } from "node:fs";
import { describe, test } from "node:test";

import type { MenuItemConstructorOptions } from "electron";

import {
  RECENT_PREFIX, accelerator, captureArea, isPlainUrl, menuTemplate, nameIn, notice, pageFile, recentPaths, restoredState, savedText, sharedText,
  windowFrame,
} from "./shell.ts";
import type { MenuDefinition, MenuGroup } from "./shell.ts";

const MENUS = JSON.parse(readFileSync(new URL("../src/menu.json", import.meta.url), "utf-8")) as MenuGroup[];

function labels(items: MenuItemConstructorOptions[]): string[] {
  return items.map((item) => item.label ?? item.role ?? item.type ?? "");
}

describe("isPlainUrl", () => {
  test("accepts only a loopback WebSocket address with a URL-safe token", () => {
    assert.equal(isPlainUrl("ws://127.0.0.1:8123/ws?token=abc_DEF-1.2~3"), true);
    assert.equal(isPlainUrl("ws://example.com:80/ws?token=a"), false);
    assert.equal(isPlainUrl('ws://127.0.0.1:1/ws?token=a"; alert(1)'), false);
    assert.equal(isPlainUrl(""), false);
  });
});

describe("accelerator", () => {
  test("is Command on a Mac and Control elsewhere, with Alt and Shift as the shortcut has them", () => {
    const search = { id: "s", label: "S", shortcut: { code: "KeyF", shift: true } };
    assert.equal(accelerator(search, true), "CmdOrCtrl+Shift+F");
    const move = { id: "m", label: "M", shortcut: { code: "ArrowLeft", alt: true } };
    assert.equal(accelerator(move, false), "CmdOrCtrl+Alt+Left");
    assert.equal(accelerator({ id: "c", label: "C", shortcut: { code: "Comma" } }, true), "CmdOrCtrl+,");
  });

  test("a bare shortcut holds neither Command nor Control, and brackets are named as keys", () => {
    const next = { id: "n", label: "N", shortcut: { code: "ArrowDown", alt: true, bare: true } };
    assert.equal(accelerator(next, true), "Alt+Down");
    assert.equal(accelerator({ id: "m", label: "M", shortcut: { code: "BracketLeft", shift: true } }, false), "CmdOrCtrl+Shift+[");
    assert.equal(accelerator({ id: "p", label: "P", shortcut: { code: "PageUp", shift: true } }, false), "CmdOrCtrl+Shift+PageUp");
  });

  test("a Mac shortcut is used on a Mac, with the Control key where it asks for it", () => {
    const goto = { id: "g", label: "G", shortcut: { code: "KeyG" }, macShortcut: { code: "KeyG", control: true } };
    assert.equal(accelerator(goto, true), "Ctrl+G");
    assert.equal(accelerator(goto, false), "CmdOrCtrl+G");
    assert.equal(accelerator({ id: "x", label: "X" }, true), undefined);
  });
});

describe("menuTemplate", () => {
  test("has the menus of the definition, with macOS's own items only on a Mac", () => {
    const mac = menuTemplate(MENUS, true, () => undefined);
    const other = menuTemplate(MENUS, false, () => undefined);
    assert.deepEqual(labels(mac), MENUS.map((menu) => menu.title));
    // The Window menu holds only macOS's items, so elsewhere it is left out.
    assert.deepEqual(labels(other), MENUS.map((menu) => menu.title).filter((title) => title !== "Window"));
    const appMenu = labels(mac[0].submenu as MenuItemConstructorOptions[]);
    assert.deepEqual(appMenu.slice(0, 6), ["About Humbug", "Take a Tour", "separator", "Settings…", "separator", "services"]);
    assert.deepEqual(labels(other[0].submenu as MenuItemConstructorOptions[]), [
      "About Humbug", "Take a Tour", "separator", "Settings…", "separator", "Quit Humbug",
    ]);
  });

  test("a separator is left out where it would have nothing to separate", () => {
    const menus: MenuGroup[] = [{ title: "A", items: ["separator", { id: "a", label: "A" }, "separator", "window"] }];
    assert.deepEqual(labels(menuTemplate(menus, false, () => undefined)[0].submenu as MenuItemConstructorOptions[]), ["A"]);
  });

  test("the clipboard is in the menu everywhere, its shortcuts left to the page except on a Mac", () => {
    const menus: MenuGroup[] = [{ title: "Edit", items: ["edit"] }];
    const roles = (mac: boolean): MenuItemConstructorOptions[] =>
      (menuTemplate(menus, mac, () => undefined)[0].submenu as MenuItemConstructorOptions[]).filter((item) => item.role !== undefined);
    assert.deepEqual(roles(false).map((item) => item.role), ["undo", "redo", "cut", "copy", "paste", "selectAll"]);
    assert.ok(roles(false).every((item) => item.registerAccelerator === false));
    assert.ok(roles(true).every((item) => item.registerAccelerator === undefined));
  });

  test("zoom is in the menu everywhere", () => {
    const menus: MenuGroup[] = [{ title: "View", items: ["zoom"] }];
    const items = menuTemplate(menus, false, () => undefined)[0].submenu as MenuItemConstructorOptions[];
    assert.deepEqual(labels(items), ["zoomIn", "zoomOut", "resetZoom"]);
  });

  test("choosing an item reports its command", () => {
    const chosen: string[] = [];
    const menus: MenuGroup[] = [{ title: "A", items: [{ id: "save", label: "Save" }] }];
    const [item] = menuTemplate(menus, false, (id) => chosen.push(id))[0].submenu as MenuItemConstructorOptions[];
    (item.click as () => void)();
    assert.deepEqual(chosen, ["save"]);
  });
});

describe("Recent Mindspaces", () => {
  const menus: MenuGroup[] = [
    { title: "Mindspace", items: [{ id: "recentMindspaces", label: "Recent Mindspaces…", fr: "Espaces mentaux récents…" }] },
  ];

  function recentMenu(recent: string[], mac = true, chosen: string[] = []): MenuItemConstructorOptions {
    const [item] = menuTemplate(menus, mac, (id) => chosen.push(id), "EN", recent)[0].submenu as MenuItemConstructorOptions[];
    return item;
  }

  test("is a submenu of the recent mindspaces, each by its folder's name, in the order given", () => {
    const item = recentMenu(["/work/alpha", "C:\\projects\\beta\\"]);
    assert.equal(item.label, "Recent Mindspaces");
    assert.equal(item.enabled, true);
    assert.deepEqual(labels(item.submenu as MenuItemConstructorOptions[]), ["alpha", "beta"]);
  });

  test("names mindspaces whose folders share a name by their whole paths", () => {
    const item = recentMenu(["/work/app", "/home/app", "/work/site"]);
    assert.deepEqual(labels(item.submenu as MenuItemConstructorOptions[]), ["/work/app", "/home/app", "site"]);
  });

  test("choosing a mindspace reports it by its path", () => {
    const chosen: string[] = [];
    const [first] = recentMenu(["/work/alpha"], true, chosen).submenu as MenuItemConstructorOptions[];
    (first.click as () => void)();
    assert.deepEqual(chosen, [`${RECENT_PREFIX}/work/alpha`]);
  });

  test("is disabled when no mindspace was opened recently", () => {
    const item = recentMenu([]);
    assert.equal(item.enabled, false);
    assert.deepEqual(item.submenu, []);
  });

  test("shows an ampersand in a folder's name as itself on every platform", () => {
    assert.deepEqual(labels(recentMenu(["/work/R&D"], true).submenu as MenuItemConstructorOptions[]), ["R&D"]);
    assert.deepEqual(labels(recentMenu(["/work/R&D"], false).submenu as MenuItemConstructorOptions[]), ["R&&D"]);
  });

  test("is named in the menu bar's language", () => {
    const [item] = menuTemplate(menus, true, () => undefined, "FR", [])[0].submenu as MenuItemConstructorOptions[];
    assert.equal(item.label, "Espaces mentaux récents");
  });
});

describe("recentPaths", () => {
  test("takes a list of paths, at most twenty of them", () => {
    assert.deepEqual(recentPaths(["/a", "/b"]), ["/a", "/b"]);
    const many = Array.from({ length: 30 }, (_, index) => `/m${index}`);
    assert.deepEqual(recentPaths(many), many.slice(0, 20));
  });

  test("refuses anything that is not a list of paths", () => {
    for (const value of [null, "/a", [1], ["/a", ""], ["x".repeat(5000)], { 0: "/a" }]) {
      assert.equal(recentPaths(value), null);
    }
  });
});

describe("pageFile", () => {
  const root = path.resolve("/app/dist");

  test("names a file inside the build, and the page for the root", () => {
    assert.equal(pageFile(root, "/"), path.join(root, "index.html"));
    assert.equal(pageFile(root, "/assets/main.js"), path.join(root, "assets", "main.js"));
  });

  test("names nothing outside the build", () => {
    assert.equal(pageFile(root, "/../secret"), null);
    assert.equal(pageFile(root, "/%2e%2e/%2e%2e/etc/passwd"), null);
    assert.equal(pageFile(root, "/%E0%A4%A"), null);
  });
});

describe("windowFrame", () => {
  test("on a Mac hides the frame's title, so the page's bar is the title bar", () => {
    assert.equal(windowFrame(true).titleBarStyle, "hidden");
    assert.ok(windowFrame(true).trafficLightPosition !== undefined);
  });

  test("elsewhere leaves the frame to the system", () => {
    assert.deepEqual(windowFrame(false), {});
  });
});

describe("captureArea", () => {
  test("takes an area of the window, in whole pixels", () => {
    assert.deepEqual(captureArea({ x: 10.4, y: 0, width: 300.6, height: 200 }), { x: 10, y: 0, width: 301, height: 200 });
  });

  test("refuses anything that is not an area of the window", () => {
    for (const value of [null, "area", { x: 0, y: 0, width: 0, height: 10 }, { x: -1, y: 0, width: 10, height: 10 },
      { x: 0, y: 0, width: Infinity, height: 10 }, { x: 0, y: 0, width: 99999, height: 10 }, { x: "0", y: 0, width: 10, height: 10 }]) {
      assert.equal(captureArea(value), null);
    }
  });
});

describe("the menu bar's languages", () => {
  /** Every menu and command in the menu bar, however deep. */
  function named(items: MenuDefinition[]): (MenuGroup | Exclude<MenuDefinition, string>)[] {
    return items.flatMap((item) => (typeof item === "string" ? [] : "items" in item ? [item, ...named(item.items)] : [item]));
  }

  test("names every menu and command in French and in Arabic", () => {
    const untranslated = [...MENUS, ...MENUS.flatMap((menu) => named(menu.items))]
      .filter((item) => !item.fr || !item.ar)
      .map((item) => ("title" in item ? item.title : item.label));
    assert.deepEqual(untranslated, []);
  });

  test("is built in the language asked for, and in English with no translation", () => {
    const template = menuTemplate(MENUS, false, () => {}, "AR");
    assert.equal(template[0].label, "هامبج");
    assert.equal(nameIn("Save", { fr: "Enregistrer" }, "FR"), "Enregistrer");
    assert.equal(nameIn("Save", { fr: "Enregistrer" }, "AR"), "Save");
  });
});

describe("savedText", () => {
  test("takes a file name and text to save", () => {
    assert.deepEqual(savedText({ name: "reply.md", text: "# Hi" }), { name: "reply.md", text: "# Hi" });
  });

  test("refuses a name holding a folder, a hidden file's name, or something that is not text", () => {
    for (const value of [
      { name: "../reply.md", text: "x" },
      { name: "a\\b.md", text: "x" },
      { name: ".profile", text: "x" },
      { name: "", text: "x" },
      { name: "reply.md", text: 3 },
      "reply.md",
      null,
    ]) {
      assert.equal(savedText(value), null, JSON.stringify(value));
    }
  });
});

describe("sharedText", () => {
  test("takes text to share and refuses anything else", () => {
    assert.equal(sharedText("hello"), "hello");
    assert.equal(sharedText(""), null);
    assert.equal(sharedText({ text: "hello" }), null);
  });
});

describe("restoredState", () => {
  const screen = { x: 0, y: 25, width: 1440, height: 875 };
  const saved = { x: 100, y: 60, width: 1200, height: 760, maximized: false, fullScreen: false, zoom: 1.1 };

  test("puts the window back where it was, at its size and zoom", () => {
    assert.deepEqual(restoredState(saved, [screen]), saved);
  });

  test("keeps the window within the screen it is on", () => {
    assert.deepEqual(restoredState({ ...saved, width: 3000, height: 2000 }, [screen]), { ...saved, width: 1440, height: 875 });
  });

  test("does not put the window on a screen that is no longer there", () => {
    assert.equal(restoredState({ ...saved, x: 2600 }, [screen]), null);
    assert.equal(restoredState({ ...saved, y: 5000 }, [screen]), null);
  });

  test("finds the window on a second screen", () => {
    const second = { x: 1440, y: 0, width: 1920, height: 1080 };
    assert.deepEqual(restoredState({ ...saved, x: 1600 }, [screen, second]), { ...saved, x: 1600 });
  });

  test("ignores a saved state that is not one", () => {
    for (const value of [null, "big", { ...saved, zoom: "1" }, { ...saved, maximized: 1 }, { ...saved, width: 10 }, { ...saved, zoom: 40 }]) {
      assert.equal(restoredState(value, [screen]), null, JSON.stringify(value));
    }
  });
});

describe("notice", () => {
  test("takes a title, a body and the tab it is about", () => {
    const asked = { title: "chat", body: "The reply is ready.", contextId: "c1" };
    assert.deepEqual(notice(asked), asked);
  });

  test("refuses anything missing, empty or too long", () => {
    for (const value of [null, { title: "chat", body: "" , contextId: "c1" }, { title: "x".repeat(201), body: "b", contextId: "c1" }, { title: "t", body: "b" }]) {
      assert.equal(notice(value), null, JSON.stringify(value));
    }
  });
});
