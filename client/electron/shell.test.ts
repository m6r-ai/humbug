import assert from "node:assert/strict";
import path from "node:path";
import { readFileSync } from "node:fs";
import { describe, test } from "node:test";

import type { MenuItemConstructorOptions } from "electron";

import { accelerator, isPlainUrl, menuTemplate, pageFile } from "./shell.ts";
import type { MenuGroup } from "./shell.ts";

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
    const appMenu = mac[0].submenu as MenuItemConstructorOptions[];
    assert.equal(appMenu[0].role, "services");
    assert.equal(labels(other[0].submenu as MenuItemConstructorOptions[])[0], "Settings…");
  });

  test("a separator is left out where it would have nothing to separate", () => {
    const menus: MenuGroup[] = [{ title: "A", items: ["separator", { id: "a", label: "A" }, "separator", "edit"] }];
    assert.deepEqual(labels(menuTemplate(menus, false, () => undefined)[0].submenu as MenuItemConstructorOptions[]), ["A"]);
  });

  test("choosing an item reports its command", () => {
    const chosen: string[] = [];
    const menus: MenuGroup[] = [{ title: "A", items: [{ id: "save", label: "Save" }] }];
    const [item] = menuTemplate(menus, false, (id) => chosen.push(id))[0].submenu as MenuItemConstructorOptions[];
    (item.click as () => void)();
    assert.deepEqual(chosen, ["save"]);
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
