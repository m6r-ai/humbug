import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

describe("the settings dialog", () => {
  let session: Session;

  before(async () => {
    session = await openSession({ "notes.md": "# Notes\n" });
  });

  after(async () => {
    await session.close();
  });

  test("opens from the rail with the settings for all mindspaces and for this one", async () => {
    const { page } = session;
    await page.locator(".hb-rail-action[aria-label='Settings']").click();
    const dialog = page.locator("dialog.hb-modal");
    await dialog.waitFor();
    const groups = await dialog.locator(".settings-nav-group").allTextContents();
    assert.deepEqual(groups, ["All Mindspaces", "This Mindspace"]);
    const pages = await dialog.locator(".settings-nav-item").allTextContents();
    assert.deepEqual(pages, [
      "Display", "AI Backends", "File Access", "Network Access",
      "AI Model", "AI Tools", "Editor", "Conversation", "Diff", "Terminal", "Journal",
    ]);
    await page.keyboard.press("Escape");
    await dialog.waitFor({ state: "detached" });
  });

  test("saves a mindspace's setting with OK, and shows it when opened again", async () => {
    const { page } = session;
    await page.locator(".hb-rail-action[aria-label='Settings']").click();
    const dialog = page.locator("dialog.hb-modal");
    const apply = dialog.locator("button", { hasText: "Apply" });
    assert.equal(await apply.isDisabled(), true);

    await dialog.locator(".settings-nav-item", { hasText: "Editor" }).click();
    const tabSize = dialog.getByLabel("Tab size");
    await tabSize.waitFor();
    await tabSize.fill("2");
    assert.equal(await apply.isDisabled(), false);
    await dialog.locator("button", { hasText: "OK" }).click();
    await dialog.waitFor({ state: "detached" });
    await page.locator(".hb-toast", { hasText: "Settings saved." }).waitFor();

    const saved = JSON.parse(readFileSync(join(session.mindspace, ".humbug", "settings.json"), "utf-8"));
    assert.equal(saved.editor.tabSize, 2);

    await page.locator(".hb-rail-action[aria-label='Settings']").click();
    await dialog.locator(".settings-nav-item", { hasText: "Editor" }).click();
    assert.equal(await dialog.getByLabel("Tab size").inputValue(), "2");
    await page.keyboard.press("Escape");
  });

  test("refuses a number outside its range, and keeps the dialog open on its page", async () => {
    const { page } = session;
    await page.locator(".hb-rail-action[aria-label='Settings']").click();
    const dialog = page.locator("dialog.hb-modal");
    await dialog.locator(".settings-nav-item", { hasText: "Terminal" }).click();
    await dialog.locator(".settings-nav-item", { hasText: "Editor" }).click();
    await dialog.getByLabel("Tab size").fill("99");
    await dialog.locator(".settings-nav-item", { hasText: "Terminal" }).click();
    await dialog.locator("button", { hasText: "OK" }).click();

    assert.equal(await dialog.isVisible(), true);
    assert.equal(await dialog.locator(".settings-nav-item[aria-current='page']").textContent(), "Editor");
    await page.keyboard.press("Escape");
    await dialog.waitFor({ state: "detached" });
  });
});
