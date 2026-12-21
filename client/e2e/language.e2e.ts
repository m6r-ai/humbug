import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

describe("the window's language", () => {
  let session: Session;

  before(async () => {
    session = await openSession({ "notes.md": "# Notes\n" }, { language: "AR" });
  });

  after(async () => {
    await session.close();
  });

  test("is the user's, with Arabic drawn from right to left", async () => {
    const { page } = session;
    await page.locator("html[lang='ar'][dir='rtl']").waitFor({ state: "attached", timeout: 15000 });
    await page.locator(".hb-workbench-body").waitFor();
    assert.equal(await page.locator(".hb-rail-tab.active").getAttribute("aria-label"), "الملفات");

    // The sidebar is at the right of the window, where the line starts.
    const sidebar = await page.locator(".hb-rail").boundingBox();
    const width = await page.evaluate(() => window.innerWidth);
    assert.ok(sidebar !== null && sidebar.x > width / 2);

    // A file's name is still written from left to right.
    await page.locator("#hb-panel-host .file-row", { hasText: "notes.md" }).dblclick();
    const editor = page.locator(".editor-host");
    await editor.waitFor();
    assert.equal(await editor.evaluate((element) => getComputedStyle(element).direction), "ltr");
  });

  test("changes when the user chooses another in the settings", async () => {
    const { page } = session;
    await page.locator(".hb-rail-action[aria-label='الإعدادات']").click();
    const dialog = page.locator("dialog.hb-modal");
    await dialog.locator(".settings-nav-item", { hasText: "العرض" }).click();
    await dialog.getByLabel("اللغة").selectOption("FR");
    await dialog.locator("button", { hasText: "موافق" }).click();

    await page.locator("html[lang='fr'][dir='ltr']").waitFor({ state: "attached", timeout: 15000 });
    await page.locator(".hb-rail-tab[aria-label='Fichiers']").waitFor();
  });
});
