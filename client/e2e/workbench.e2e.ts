import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

describe("the workbench", () => {
  let session: Session;

  before(async () => {
    session = await openSession({ "notes.md": "# Notes\n\nHello from the mindspace.\n", "src/app.py": "print('hi')\n" });
  });

  after(async () => {
    await session.close();
  });

  test("shows the panels on a rail, the Files panel first, and the mindspace in the status bar", async () => {
    const { page } = session;
    const labels = await page.locator(".hb-rail-tab").evaluateAll((tabs) => tabs.map((tab) => tab.getAttribute("aria-label")));
    assert.deepEqual(labels, ["Files", "Conversations", "Version Control", "Journal", "Trash", "Search"]);
    assert.equal(await page.locator(".hb-rail-tab.active").getAttribute("aria-label"), "Files");
    assert.equal(await page.locator(".hb-sidebar-title").textContent(), "Files");
    assert.equal(await page.locator(".hb-status-mindspace").textContent(), "mindspace");
  });

  test("lists the mindspace's files and opens one in an editor", async () => {
    const { page } = session;
    await page.locator(".panel-list").getByText("notes.md", { exact: true }).dblclick();
    await page.locator(".editor textarea").waitFor();
    assert.match(await page.locator(".editor textarea").inputValue(), /Hello from the mindspace/);
    assert.equal(await page.locator(".hb-status-focused").textContent(), "notes.md");
  });

  test("moves between the panels from the keyboard, and hides the sidebar when its panel is chosen again", async () => {
    const { page } = session;
    await page.locator(".hb-rail-tab.active").focus();
    await page.keyboard.press("ArrowDown");
    assert.equal(await page.evaluate(() => document.activeElement?.getAttribute("aria-label")), "Conversations");
    await page.keyboard.press("Enter");
    assert.equal(await page.locator(".hb-sidebar-title").textContent(), "Conversations");
    await page.keyboard.press("Enter");
    assert.equal(await page.locator(".hb-sidebar").isHidden(), true);
    await page.locator(".hb-rail-tab").first().click();
    assert.equal(await page.locator(".hb-sidebar").isVisible(), true);
    assert.equal(await page.locator(".hb-sidebar-title").textContent(), "Files");
  });

  test("resizes the sidebar by dragging its edge, within its limits", async () => {
    const { page } = session;
    const sash = page.locator(".hb-sash").first();
    const box = await sash.boundingBox();
    assert.ok(box !== null);
    const before = await page.locator(".hb-sidebar").evaluate((node) => node.getBoundingClientRect().width);
    await page.mouse.move(box.x + box.width / 2, box.y + 100);
    await page.mouse.down();
    await page.mouse.move(box.x + box.width / 2 + 80, box.y + 100, { steps: 4 });
    await page.mouse.up();
    const after = await page.locator(".hb-sidebar").evaluate((node) => node.getBoundingClientRect().width);
    assert.equal(Math.round(after - before), 80);
    await sash.dblclick();
  });

  test("shows a menu on a right click, moves through it from the keyboard, and closes it with Escape", async () => {
    const { page } = session;
    await page.locator(".panel-list").getByText("notes.md", { exact: true }).click({ button: "right" });
    const menu = page.locator(".hb-menu");
    await menu.waitFor();
    assert.equal(await page.evaluate(() => document.activeElement?.classList.contains("hb-menu-item")), true);
    await page.keyboard.press("ArrowDown");
    await page.keyboard.press("Escape");
    assert.equal(await menu.count(), 0);
  });

  test("asks before deleting a file, in a modal dialog that Escape cancels", async () => {
    const { page } = session;
    await page.locator(".panel-list").getByText("notes.md", { exact: true }).click({ button: "right" });
    await page.locator(".hb-menu-item", { hasText: "Delete" }).click();
    const dialog = page.locator("dialog.hb-dialog");
    await dialog.waitFor();
    assert.match((await dialog.locator(".hb-dialog-message").textContent()) ?? "", /notes\.md/);
    assert.equal(await dialog.locator(".hb-button-danger").count(), 1);
    await page.keyboard.press("Escape");
    await dialog.waitFor({ state: "detached" });
    assert.equal(await page.locator(".panel-list").getByText("notes.md", { exact: true }).count(), 1);
  });

  test("draws the light and dark themes from the design tokens", async () => {
    const { page } = session;
    const canvas = (): Promise<string> => page.evaluate(() => getComputedStyle(document.body).backgroundColor);
    await page.evaluate(() => (document.documentElement.dataset.theme = "dark"));
    assert.equal(await canvas(), "rgb(8, 8, 8)");
    await page.evaluate(() => (document.documentElement.dataset.theme = "light"));
    assert.equal(await canvas(), "rgb(251, 252, 254)");
  });

  test("gives the page no access to Node and no way to leave the window's own content", async () => {
    const { page } = session;
    const reach = await page.evaluate(() => ({
      require: typeof (globalThis as { require?: unknown }).require,
      process: typeof (globalThis as { process?: unknown }).process,
      origin: location.origin,
    }));
    assert.deepEqual(reach, { require: "undefined", process: "undefined", origin: "humbug://app" });
    const opened = await page.evaluate(() => window.open("https://example.com") === null);
    assert.equal(opened, true);
  });
});
