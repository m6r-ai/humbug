import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";
import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

interface Commands {
  __humbugCommand(id: string): void;
}

/** Run a command as the menu bar would. */
async function command(session: Session, id: string): Promise<void> {
  await session.page.evaluate((name) => (window as unknown as Commands).__humbugCommand(name), id);
}

describe("what the Qt desktop offers", () => {
  let session: Session;

  before(async () => {
    session = await openSession(
      { "notes.md": "# Notes\n", "src/app.py": "print('hi')\n", "src/main.ts": "export {};\n" },
      { ai_backends: { ollama: { enabled: true, api_key: "", url: "http://127.0.0.1:9" } } },
    );
  });

  after(async () => {
    await session.close();
  });

  test("draws each file with the icon its name calls for", async () => {
    const { page } = session;
    await page.locator("#hb-panel-host .file-row", { hasText: "src" }).click();
    const python = page.locator("#hb-panel-host .file-row", { hasText: "app.py" }).locator("svg");
    const typescript = page.locator("#hb-panel-host .file-row", { hasText: "main.ts" }).locator("svg");
    await python.waitFor();
    assert.notEqual(await python.innerHTML(), await typescript.innerHTML());
  });

  test("makes files and folders, and conversations, from the panels' own buttons", async () => {
    const { page } = session;
    const actions = () => page.locator(".hb-sidebar-actions button").evaluateAll((buttons) => buttons.map((button) => button.getAttribute("aria-label")));
    assert.deepEqual(await actions(), ["New Folder", "New File"]);
    await page.locator(".hb-rail-tab[aria-label='Conversations']").click();
    assert.deepEqual(await actions(), ["New Folder", "New Conversation"]);
    await page.locator("#hb-panel-host .file-row.root", { hasText: "Conversations" }).waitFor();
    await page.locator(".hb-rail-tab[aria-label='Files']").click();
  });

  test("previews a custom theme's colours as they are chosen, and puts them back on Cancel", async () => {
    const { page } = session;
    const canvas = () => page.evaluate(() => getComputedStyle(document.documentElement).getPropertyValue("--hb-bg-canvas").trim());
    const before = await canvas();
    await command(session, "customiseColours");
    const dialog = page.locator("dialog.hb-modal", { hasText: "Customise Colours" });
    await dialog.waitFor();
    await dialog.locator(".colour-preset", { hasText: "Enterprise Dark" }).click();
    assert.equal(await canvas(), "#07111c");
    await dialog.locator(".colour-swatch").first().waitFor();
    await dialog.locator("button", { hasText: "Cancel" }).click();
    await dialog.waitFor({ state: "detached" });
    assert.equal(await canvas(), before);
  });

  test("tests a backend's connection and says why it failed", async () => {
    const { page } = session;
    await page.locator(".hb-rail-action[aria-label='Settings']").click();
    const dialog = page.locator("dialog.hb-modal");
    await dialog.locator(".settings-nav-item", { hasText: "AI Backends" }).click();
    const card = dialog.locator(".settings-card", { has: page.locator(".settings-card-title", { hasText: /^Ollama$/ }) });
    await card.locator("button", { hasText: "Test Connection" }).click();
    await card.locator(".settings-action-status[data-state='error']").waitFor();
    assert.match((await card.locator(".settings-action-status[data-state='error']").textContent()) ?? "", /Ollama/);
    assert.equal(await card.locator("button", { hasText: "Pull" }).count(), 1);
    await page.keyboard.press("Escape");
    await dialog.waitFor({ state: "detached" });
  });

  test("shows the mindspace's log and its token usage", async () => {
    const { page } = session;
    await command(session, "mindspaceLog");
    const log = page.locator("dialog.hb-modal", { hasText: "Mindspace Log" });
    await log.locator(".report-log > li").first().waitFor();
    await page.keyboard.press("Escape");
    await log.waitFor({ state: "detached" });
    await command(session, "tokenUsage");
    const usage = page.locator("dialog.hb-modal", { hasText: "Token Usage" });
    await usage.locator(".report-empty", { hasText: "No usage yet" }).waitFor();
    await page.keyboard.press("Escape");
    await usage.waitFor({ state: "detached" });
  });

  test("goes back and forward through the tabs focused, from the title bar", async () => {
    const { page } = session;
    const bar = page.locator(".hb-titlebar");
    assert.equal(await bar.locator(".hb-titlebar-search").textContent(), `Search mindspace${await bar.locator("kbd").textContent()}`);
    const focused = () => page.locator(".hb-status-focused").textContent();
    await page.locator("#hb-panel-host .file-row", { hasText: "notes.md" }).dblclick();
    await page.waitForFunction(() => document.querySelector(".hb-status-focused")?.textContent === "notes.md");
    await page.locator("#hb-panel-host .file-row", { hasText: "app.py" }).dblclick();
    await page.waitForFunction(() => document.querySelector(".hb-status-focused")?.textContent?.endsWith("app.py"));
    await bar.locator("button[aria-label='Go Back']").click();
    await page.waitForFunction(() => document.querySelector(".hb-status-focused")?.textContent === "notes.md");
    await bar.locator("button[aria-label='Go Forward']").click();
    await page.waitForFunction(() => document.querySelector(".hb-status-focused")?.textContent?.endsWith("app.py"));
    assert.match((await focused()) ?? "", /app\.py$/);
    await bar.locator(".hb-titlebar-search").click();
    await page.locator(".quick-switcher").waitFor();
    await page.keyboard.press("Escape");
  });

  test("opens the mindspace picker in a modal over the open mindspace, which Escape closes", async () => {
    const { page } = session;
    await command(session, "openMindspace");
    const modal = page.locator("dialog.hb-modal", { has: page.locator(".picker") });
    await modal.waitFor();
    assert.equal(await modal.locator(".hb-modal-title").textContent(), "Open a Mindspace");
    assert.equal(await modal.locator("button", { hasText: "Browse…" }).isVisible(), true);
    assert.equal(await page.locator(".hb-workbench-body").isVisible(), true);
    await page.keyboard.press("Escape");
    await modal.waitFor({ state: "detached" });
  });

  test("shows the title bar's controls only over the open mindspace, not over the mindspace picker", async () => {
    const { page } = session;
    const search = page.locator(".hb-titlebar-search");
    assert.equal(await search.isVisible(), true);
    await command(session, "openMindspace");
    await page.locator(".picker").waitFor();
    assert.equal(await search.isVisible(), false);
    assert.equal(await page.locator(".hb-titlebar button:visible").count(), 0);
    assert.equal(await page.locator(".hb-titlebar-centre").isVisible(), false);
    await page.locator("dialog.hb-modal button", { hasText: "Cancel" }).click();
    await page.locator(".picker").waitFor({ state: "detached" });
    assert.equal(await search.isVisible(), true);
  });

  test("shows the open tabs as an overview and a carousel, to choose one or close one", async () => {
    const { page } = session;
    const views = page.locator(".tab-views");
    const cards = views.locator(".tab-card");
    const titles = () => cards.locator(".tab-card-title").allTextContents();
    await command(session, "tabOverview");
    await views.locator(".tab-views-grid").waitFor();
    assert.deepEqual(await titles(), ["notes.md", "app.py"]);
    assert.equal(await views.locator(".tab-card.selected .tab-card-title").textContent(), "app.py");

    await page.keyboard.press("ArrowRight");
    await page.keyboard.press("Enter");
    await views.waitFor({ state: "detached" });
    await page.waitForFunction(() => document.querySelector(".hb-status-focused")?.textContent === "notes.md");

    await page.locator(".hb-rail-action[aria-label='Tab Carousel']").click();
    await views.locator(".tab-views-stage").waitFor();
    assert.equal(await views.locator(".tab-card.selected .tab-card-title").textContent(), "notes.md");
    await page.keyboard.press("Delete");
    await page.waitForFunction(() => document.querySelectorAll(".tab-views .tab-card").length === 1);
    assert.deepEqual(await titles(), ["app.py"]);
    await page.keyboard.press("Escape");
    await views.waitFor({ state: "detached" });
  });

  test("lays the conversation settings out as the Qt desktop does, with Apply", async () => {
    const { page } = session;
    await command(session, "newConversation");
    await page.locator(".conversation-input").waitFor();
    await command(session, "conversationSettings");
    const dialog = page.locator("dialog.hb-modal", { hasText: "Conversation Settings" });
    await dialog.waitFor();
    assert.deepEqual(await dialog.locator(".settings-section").allTextContents(), ["Model Settings", "Model Information"]);
    assert.deepEqual(
      await dialog.locator(".hb-modal-buttons button").allTextContents(),
      ["Cancel", "Apply", "OK"],
    );
    await dialog.locator("button", { hasText: "Cancel" }).click();
    await dialog.waitFor({ state: "detached" });
  });
});
