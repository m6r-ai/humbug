import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";

import { openSession } from "./harness.ts";

describe("the tour", () => {
  test("is shown to a user who has not seen it, steps through the window, and is not shown again once skipped", async () => {
    const session = await openSession({ "notes.md": "# Notes\n" }, { onboardingTourVersion: 0 });
    const { page } = session;
    try {
      const card = page.locator(".hb-tour-card");
      await card.locator(".hb-tour-title", { hasText: "Welcome to Humbug" }).waitFor();
      assert.equal(await page.locator(".hb-tour-spotlight.hb-tour-spotlight-none").count(), 1);

      await card.locator("button", { hasText: "Next" }).click();
      await card.locator(".hb-tour-title", { hasText: "Start Here" }).waitFor();
      // The spotlight is over the status bar's mindspace button, which opens the mindspace picker.
      await page.waitForTimeout(400);
      const over = await page.evaluate(() => {
        const spot = document.querySelector(".hb-tour-spotlight")!.getBoundingClientRect();
        const target = document.querySelector(".hb-status-mindspace")!.getBoundingClientRect();
        return spot.left <= target.left && spot.right >= target.right && spot.top <= target.top && spot.bottom >= target.bottom;
      });
      assert.equal(over, true);

      await page.keyboard.press("ArrowRight");
      await card.locator(".hb-tour-title", { hasText: "Open a Conversation" }).waitFor();
      await page.locator(".hb-sidebar-title", { hasText: "Conversations" }).waitFor();
      await page.keyboard.press("ArrowLeft");
      await card.locator(".hb-tour-title", { hasText: "Start Here" }).waitFor();

      await page.keyboard.press("Escape");
      await page.locator(".hb-tour").waitFor({ state: "detached" });
      // Leaving the tour puts the sidebar back as it was.
      await page.locator(".hb-sidebar-title", { hasText: "Files" }).waitFor();
      const settings = JSON.parse(readFileSync(join(session.mindspace, "..", "home", ".humbug", "user-settings.json"), "utf8"));
      assert.deepEqual([settings.onboardingTourStatus, settings.onboardingTourVersion], ["SKIPPED", 1]);

      // It can be taken again from the Humbug menu, to the end.
      await page.evaluate(() => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand("takeTour"));
      for (let step = 0; step < 7; step++) {
        await card.locator("button", { hasText: "Next" }).click();
      }

      await card.locator(".hb-tour-title", { hasText: "Settings & Help" }).waitFor();
      await card.locator("button", { hasText: "Start Using Humbug" }).click();
      await page.locator(".hb-tour").waitFor({ state: "detached" });
    } finally {
      await session.close();
    }
  });

  test("is not shown to a user who has seen it", async () => {
    const session = await openSession({ "notes.md": "# Notes\n" });
    try {
      await session.page.locator("#hb-panel-host .file-row", { hasText: "notes.md" }).waitFor();
      await session.page.waitForTimeout(1200);
      assert.equal(await session.page.locator(".hb-tour").count(), 0);
    } finally {
      await session.close();
    }
  });
});

describe("the window's size and place", () => {
  test("are put back as they were when the window last closed", async () => {
    const saved = { x: 60, y: 80, width: 1000, height: 700, maximized: false, fullScreen: false, zoom: 1.2 };
    const session = await openSession({}, undefined, saved);
    try {
      await session.page.locator(".hb-status-mindspace").waitFor();
      const shown = await session.app.evaluate(({ BrowserWindow }) => {
        const [window] = BrowserWindow.getAllWindows();
        return { ...window.getBounds(), zoom: window.webContents.getZoomFactor() };
      });
      assert.deepEqual([shown.width, shown.height, shown.zoom], [1000, 700, 1.2]);
    } finally {
      await session.close();
    }
  });

  test("are kept when the window is resized", async () => {
    const session = await openSession();
    let folder = "";
    try {
      await session.page.locator(".hb-status-mindspace").waitFor();
      folder = await session.app.evaluate(({ app, BrowserWindow }) => {
        BrowserWindow.getAllWindows()[0].setBounds({ x: 40, y: 50, width: 900, height: 640 });
        return app.getPath("userData");
      });
      await session.page.waitForTimeout(900);
      const kept = JSON.parse(readFileSync(join(folder, "window-state.json"), "utf8"));
      assert.deepEqual([kept.width, kept.height, kept.maximized], [900, 640, false]);
    } finally {
      await session.close();
    }
  });
});
