import assert from "node:assert/strict";
import { existsSync } from "node:fs";
import { join } from "node:path";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

/** Run a command as the menu bar would. */
async function command(session: Session, id: string): Promise<void> {
  await session.page.evaluate((name) => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand(name), id);
}

describe("dragging files, attachments, prompt markers and the workbench's helpers", () => {
  let session: Session;

  before(async () => {
    session = await openSession(
      { "notes.md": "# Notes\n", "plan.md": "# Plan\n", "docs/guide.md": "# Guide\n", "src/app.py": "print('hi')\n" },
      { ai_backends: { ollama: { enabled: true, api_key: "", url: "http://127.0.0.1:9" } } },
    );
  });

  after(async () => {
    await session.close();
  });

  test("moves a file dragged onto a folder in the Files panel, once the user confirms", async () => {
    const { page } = session;
    const files = page.locator("#hb-panel-host .panel-list");
    await files.getByText("plan.md", { exact: true }).dragTo(files.getByText("docs", { exact: true }));
    const dialog = page.locator("dialog.hb-dialog");
    await dialog.waitFor();
    assert.match((await dialog.locator(".hb-dialog-message").textContent()) ?? "", /move the file 'plan\.md'.*To: docs/s);
    await dialog.locator("button", { hasText: "Move" }).click();
    await dialog.waitFor({ state: "detached" });
    for (let tries = 0; tries < 50 && !existsSync(join(session.mindspace, "docs", "plan.md")); tries++) {
      await page.waitForTimeout(100);
    }

    assert.equal(existsSync(join(session.mindspace, "docs", "plan.md")), true);
    assert.equal(existsSync(join(session.mindspace, "plan.md")), false);
  });

  test("takes files dragged in from the system onto a folder, to copy them in", async () => {
    const { page } = session;
    const accepted = await page.evaluate(() => {
      const row = [...document.querySelectorAll("#hb-panel-host .file-row")].find((node) => node.textContent === "docs") as HTMLElement;
      const transfer = new DataTransfer();
      transfer.items.add(new File(["x"], "dropped.txt"));
      const over = new DragEvent("dragover", { dataTransfer: transfer, bubbles: true, cancelable: true });
      row.dispatchEvent(over);
      const marked = row.classList.contains("drop-target");
      row.dispatchEvent(new DragEvent("dragleave", { dataTransfer: transfer, bubbles: true }));
      return { taken: over.defaultPrevented, marked };
    });
    assert.deepEqual(accepted, { taken: true, marked: true });
  });

  test("attaches a file dragged from the Files panel onto a conversation's prompt, and sends it with the prompt", async () => {
    const { page } = session;
    await command(session, "newConversation");
    const composer = page.locator(".conversation-composer");
    await composer.waitFor();
    await page.locator("#hb-panel-host .panel-list").getByText("notes.md", { exact: true }).dragTo(composer);
    const chip = page.locator(".conversation-attachments .conversation-attachment", { hasText: "notes.md" });
    await chip.waitFor();
    await page.locator(".conversation-input").fill("What is in this file?");
    await page.locator(".conversation-buttons button", { hasText: "Send" }).click();
    await page.locator(".message-user .message-attachments", { hasText: "notes.md" }).waitFor();
    await chip.waitFor({ state: "detached" });
    assert.equal(await page.locator(".conversation-attachments").isHidden(), true);
  });

  test("offers a paperclip in the prompt to attach a file", async () => {
    const { page } = session;
    assert.equal(await page.locator(".conversation-composer button[aria-label='Attach a file']").count(), 1);
  });

  test("shows a marker for each prompt beside the conversation when prompt markers are turned on", async () => {
    const { page } = session;
    await command(session, "promptMarkers");
    const marker = page.locator(".prompt-markers .prompt-marker");
    await marker.first().waitFor();
    assert.equal(await marker.count(), 1);
    assert.equal(await marker.first().getAttribute("title"), "What is in this file?");
    await command(session, "promptMarkers");
    await page.locator(".prompt-markers").waitFor({ state: "hidden" });
  });

  test("shows the path to a file's tab above it, whose folders show themselves in the Files panel", async () => {
    const { page } = session;
    await page.locator("#hb-panel-host .panel-list").getByText("src", { exact: true }).click();
    await page.locator("#hb-panel-host .panel-list").getByText("app.py", { exact: true }).dblclick();
    const crumbs = page.locator(".breadcrumbs .breadcrumb");
    await crumbs.last().waitFor();
    assert.deepEqual((await crumbs.allTextContents()).slice(1), ["src", "app.py"]);
    await crumbs.nth(1).click();
    await page.locator("#hb-panel-host .file-row.selected", { hasText: "src" }).waitFor();
  });

  test("fades in a tab when it is switched to, and a sidebar panel when it is chosen, but not what stays shown", async () => {
    const { page } = session;
    // The class is taken off when the entrance ends, so it is recorded as it is put on.
    await page.evaluate(() => {
      const seen: string[] = [];
      (window as unknown as { entrances: string[] }).entrances = seen;
      // A tab's content is given the class before it is put in the page, so what is added is looked at too.
      new MutationObserver((records) => {
        for (const record of records) {
          const nodes = record.type === "attributes" ? [record.target] : [...record.addedNodes];
          for (const node of nodes) {
            const all = node instanceof HTMLElement ? [node, ...node.querySelectorAll<HTMLElement>(".hb-enter")] : [];
            for (const each of all.filter((item) => item.classList.contains("hb-enter"))) {
              seen.push(each.id === "hb-panel-host" ? "panel" : "tab");
            }
          }
        }
      }).observe(document.body, { attributes: true, attributeFilter: ["class"], childList: true, subtree: true });
    });
    const entrances = () => page.evaluate(() => [...(window as unknown as { entrances: string[] }).entrances]);
    const tabs = page.locator(".column").last().locator(".tab-item:not(.active) .tab");
    await tabs.first().click();
    await page.waitForFunction(() => (window as unknown as { entrances: string[] }).entrances.includes("tab"));
    await page.locator(".hb-rail-tab").nth(1).click();
    await page.waitForFunction(() => (window as unknown as { entrances: string[] }).entrances.includes("panel"));
    const before = (await entrances()).length;
    // Choosing the panel already shown, or a redraw of the same tabs, plays nothing.
    await page.locator(".hb-rail-tab").nth(1).click();
    await page.evaluate(() => window.dispatchEvent(new Event("resize")));
    await page.waitForTimeout(300);
    assert.equal((await entrances()).length, before);
    await page.locator(".hb-rail-tab").first().click();
  });

  test("moves a tab dragged along its row, and offers to close the others", async () => {
    const { page } = session;
    const titles = () => page.locator(".column").last().locator(".tab-title").allTextContents();
    const before = await titles();
    assert.ok(before.length >= 2, `${before.length} tabs are open`);
    const tabs = page.locator(".column").last().locator(".tab-item");
    await tabs.last().dragTo(tabs.first(), { targetPosition: { x: 4, y: 10 } });
    await page.waitForFunction(
      (first) => document.querySelectorAll(".column:last-of-type .tab-title")[0]?.textContent !== first,
      before[0],
    );
    assert.equal((await titles())[0], before[before.length - 1]);
    await tabs.first().click({ button: "right" });
    await page.locator(".hb-menu-item", { hasText: "Close Others" }).waitFor();
    await page.keyboard.press("Escape");
  });

  test("lists every keyboard shortcut, narrowed by what is typed", async () => {
    const { page } = session;
    await command(session, "keyboardShortcuts");
    const sheet = page.locator("dialog.hb-modal", { hasText: "Keyboard Shortcuts" });
    await sheet.waitFor();
    assert.ok((await sheet.locator(".shortcut-group dt").count()) > 20);
    await sheet.locator(".shortcut-search").fill("save as");
    assert.deepEqual(await sheet.locator(".shortcut-group dt").allTextContents(), ["Save As"]);
    // Escape first clears the search, as in any search box, then closes the sheet.
    await page.keyboard.press("Escape");
    assert.equal(await sheet.locator(".shortcut-search").inputValue(), "");
    await page.keyboard.press("Escape");
    await sheet.waitFor({ state: "detached" });
  });

  test("hides everything but the tabs in focus mode, and shows it again", async () => {
    const { page } = session;
    await command(session, "focusMode");
    await page.locator(".hb-rail").waitFor({ state: "hidden" });
    assert.equal(await page.locator(".hb-status-bar").isHidden(), true);
    await command(session, "focusMode");
    await page.locator(".hb-rail").waitFor();
  });

  test("finds settings on every page from the settings dialog's search box", async () => {
    const { page } = session;
    await command(session, "settings");
    const dialog = page.locator("dialog.hb-modal", { hasText: "Settings" });
    await dialog.locator(".settings-row").first().waitFor();
    await dialog.locator(".settings-search").fill("ligatures");
    const shown = dialog.locator(".settings-page:not([hidden])");
    await shown.first().waitFor();
    const rows = await shown.locator(".settings-row:not([hidden])").allTextContents();
    assert.ok(rows.length > 0);
    for (const row of rows) {
      assert.match(row, /ligatures/i);
    }

    await page.keyboard.press("Escape");
  });
});
