import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";

import { startFakeModel } from "./fake-model.ts";
import type { FakeModel } from "./fake-model.ts";
import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

const MOD = process.platform === "darwin" ? "Meta" : "Control";

describe("acting on a conversation's messages", () => {
  let model: FakeModel;
  let session: Session;

  before(async () => {
    model = await startFakeModel();
    session = await openSession({}, { ai_backends: { vllm: { enabled: true, api_key: "", url: model.url } } });
    const { page } = session;
    await page.evaluate(() => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand("newConversation"));
    await page.locator(".conversation-input").waitFor();
    await page.locator(".conversation-model button", { hasText: "Settings" }).click();
    await page.locator(".settings-form").waitFor();
    await page.locator("dialog.hb-modal button", { hasText: "OK" }).click();
    await page.locator(".settings-form").waitFor({ state: "detached" });
    await ask("What is a **ledger**?", "A ledger is a record of transactions.");
    await ask("And a block?", "A block is a batch of ledger entries.");
  });

  after(async () => {
    await session.close();
    await model.close();
  });

  async function ask(prompt: string, reply: string): Promise<void> {
    const { page } = session;
    model.reply([reply], 0);
    await page.locator(".conversation-input").fill(prompt);
    await page.locator(".conversation-input").press(`${MOD}+Enter`);
    // The reply is waited for by its text, since a turn this short may end before its Stop button is ever seen.
    await message("ai", reply).waitFor();
    await idle();
  }

  async function idle(): Promise<void> {
    await session.page.locator(".conversation-buttons button", { hasText: "Stop" }).waitFor({ state: "hidden" });
  }

  function message(source: string, text: string) {
    return session.page.locator(`.conversation .message-${source}`, { hasText: text });
  }

  function texts(source: string) {
    return session.page.locator(`.conversation .message-${source} .message-body`).allTextContents();
  }

  test("a prompt's toolbar copies, edits and forks, and its menu holds the rest", async () => {
    const { page } = session;
    const prompt = message("user", "And a block?");
    await prompt.hover();
    const labels = await prompt.locator(".message-actions button").evaluateAll((buttons) => buttons.map((button) => button.getAttribute("aria-label")));
    assert.deepEqual(labels, ["Copy message", "Edit this prompt", "Fork the conversation here", "More actions"]);
    await prompt.click({ button: "right" });
    const items = await page.locator(".hb-menu .hb-menu-item").allTextContents();
    assert.deepEqual(items.filter((item) => item !== "Share…"), [
      "Copy", "Copy as Plain Text", "Edit", "Fork Conversation Here", "Save as Markdown…", "Delete From Here",
    ]);
    await page.keyboard.press("Escape");
  });

  test("copies a prompt as the Markdown it was written in, or as plain text", async () => {
    const { page } = session;
    await page.context().grantPermissions?.(["clipboard-read", "clipboard-write"]);
    const prompt = message("user", "What is a");
    await prompt.hover();
    await prompt.locator(".message-actions button[aria-label='Copy message']").click();
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "What is a **ledger**?");
    await prompt.click({ button: "right" });
    await page.locator(".hb-menu .hb-menu-item", { hasText: "Copy as Plain Text" }).click();
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "What is a ledger?");
  });

  test("asks again for the last reply, in place of it", async () => {
    const { page } = session;
    model.reply(["A block groups ledger entries under one hash."], 0);
    const reply = message("ai", "A block is a batch");
    await reply.hover();
    await reply.locator(".message-actions button[aria-label='Ask again for this reply']").click();
    await message("ai", "under one hash").waitFor();
    await idle();
    assert.equal(await page.locator(".conversation .message-ai", { hasText: "A block is a batch" }).count(), 0);
    assert.equal((await texts("user")).length, 2);
  });

  test("edits a prompt: it goes back in the input, and sending it replaces it and what followed", async () => {
    const { page } = session;
    const prompt = message("user", "And a block?");
    await prompt.hover();
    await prompt.locator(".message-actions button[aria-label='Edit this prompt']").click();
    await page.locator(".conversation-editing").waitFor();
    assert.equal(await page.locator(".conversation-input").inputValue(), "And a block?");
    await page.locator(".message-slot.being-edited").waitFor();
    await page.locator(".message-slot.pending-removal").first().waitFor();

    // Escape leaves the conversation as it was.
    await page.locator(".conversation-input").press("Escape");
    await page.locator(".conversation-editing").waitFor({ state: "hidden" });
    assert.equal(await page.locator(".message-slot.pending-removal").count(), 0);

    await prompt.hover();
    await prompt.locator(".message-actions button[aria-label='Edit this prompt']").click();
    await page.locator(".conversation-editing").waitFor();
    model.reply(["A transaction moves value."], 0);
    await page.locator(".conversation-input").fill("And a transaction?");
    await page.locator(".conversation-input").press(`${MOD}+Enter`);
    await message("ai", "moves value").waitFor();
    await idle();
    assert.deepEqual((await texts("user")).map((text) => text.trim()), ["What is a ledger?", "And a transaction?"]);
  });

  test("forks the conversation at a prompt into a new tab holding what came before it", async () => {
    const { page } = session;
    const prompt = message("user", "And a transaction?");
    await prompt.hover();
    await prompt.locator(".message-actions button[aria-label='Fork the conversation here']").click();
    await page.locator(".tab-item.active .tab-title", { hasText: " - fork" }).waitFor();
    await page.locator(".conversation .message-ai", { hasText: "record of transactions" }).waitFor();
    assert.deepEqual((await texts("user")).map((text) => text.trim()), ["What is a ledger?"]);
    await page.locator(".tab-item:not(.active) .tab", { hasText: /^(?!.*fork)/ }).first().click();
    await message("user", "And a transaction?").waitFor();
  });

  test("deletes from a prompt only once the user confirms, saying how many messages follow it", async () => {
    const { page } = session;
    const prompt = message("user", "And a transaction?");
    await prompt.click({ button: "right" });
    await page.locator(".hb-menu .hb-menu-item", { hasText: "Delete From Here" }).click();
    const dialog = page.locator("dialog", { hasText: "Delete this prompt and the 1 message after it?" });
    await dialog.waitFor();
    await dialog.locator("button", { hasText: "Cancel" }).click();
    assert.equal((await texts("user")).length, 2);

    await prompt.click({ button: "right" });
    await page.locator(".hb-menu .hb-menu-item", { hasText: "Delete From Here" }).click();
    await page.locator("dialog button", { hasText: "Delete" }).click();
    await message("user", "And a transaction?").waitFor({ state: "detached" });
    assert.deepEqual((await texts("user")).map((text) => text.trim()), ["What is a ledger?"]);
  });
});
