import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";

import { startFakeModel } from "./fake-model.ts";
import type { FakeModel } from "./fake-model.ts";
import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

const MOD = process.platform === "darwin" ? "Meta" : "Control";

/** A reply long enough to overflow the view: one short paragraph a piece, each naming its reply. */
function paragraphs(reply: string, count: number): string[] {
  return Array.from({ length: count }, (_, index) => `Paragraph ${index} of the ${reply} reply.\n\n`);
}

describe("a response being streamed", () => {
  let model: FakeModel;
  let session: Session;

  before(async () => {
    model = await startFakeModel();
    session = await openSession({}, { ai_backends: { vllm: { enabled: true, api_key: "", url: model.url } } });
    const { page } = session;
    await page.evaluate(() => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand("newConversation"));
    await page.locator(".conversation-input").waitFor();

    // The user chooses the model in the conversation's settings, where only the configured backend's are offered.
    await page.locator(".conversation-model button", { hasText: "Settings" }).click();
    const form = page.locator(".settings-form");
    await form.waitFor();
    const choice = form.locator("select").nth(1);
    assert.match((await choice.locator("option:checked").textContent()) ?? "", /gemma/i);
    await page.locator("dialog.hb-modal button", { hasText: "OK" }).click();
    await form.waitFor({ state: "detached" });
    await page.locator(".conversation-model", { hasText: /gemma/i }).waitFor();
  });

  after(async () => {
    await session.close();
    await model.close();
  });

  /** The Stop button, shown for as long as a turn is in progress, whether or not its message is drawn. */
  function stop() {
    return session.page.locator(".conversation-buttons button", { hasText: "Stop" });
  }

  async function ask(prompt: string): Promise<void> {
    const { page } = session;
    await page.locator(".conversation-input").fill(prompt);
    await page.locator(".conversation-input").press(`${MOD}+Enter`);
    await stop().waitFor();
  }

  async function scrollState(): Promise<{ top: number; atEnd: boolean }> {
    return session.page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      return { top: scroller.scrollTop, atEnd: scroller.scrollHeight - scroller.scrollTop - scroller.clientHeight < 40 };
    });
  }

  test("is counted in the title bar for as long as it goes on", async () => {
    const { page } = session;
    const activity = page.locator(".hb-titlebar-activity");
    model.reply(paragraphs("counted", 40), 15);
    await ask("Write a reply to count.");
    await activity.waitFor();
    assert.equal(await activity.textContent(), "1");
    await activity.click();
    await page.locator(".hb-menu-item", { hasText: "Responding" }).waitFor();
    await page.keyboard.press("Escape");
    await stop().waitFor({ state: "hidden" });
    await activity.waitFor({ state: "hidden" });
  });

  test("arrives a piece at a time, with the view following the end while the user is at it", async () => {
    const { page } = session;
    model.reply(paragraphs("first", 120), 15);
    await ask("Write a long reply.");
    await page.locator(".conversation .message-streaming").waitFor();
    const samples: boolean[] = [];
    while (await stop().isVisible()) {
      samples.push((await scrollState()).atEnd);
      await page.waitForTimeout(100);
    }

    await page.getByText("Paragraph 119 of the first reply.").waitFor();
    assert.ok(samples.length >= 5, `${samples.length} samples taken while streaming`);
    assert.ok(samples.every(Boolean), "the view stayed at the end while the response streamed");
    assert.equal((await scrollState()).atEnd, true);
  });

  test("leaves the view where the user scrolled to while the response goes on arriving", async () => {
    const { page } = session;
    model.reply(paragraphs("second", 120), 15);
    await ask("Write another.");
    await page.getByText("Paragraph 20 of the second reply.").waitFor();
    await page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      scroller.scrollTop = 0;
    });
    const scrolledAt = await page.getByText("Paragraph 119 of the second reply.").count();
    assert.equal(scrolledAt, 0, "the reply was still arriving when the user scrolled away");
    await stop().waitFor({ state: "hidden", timeout: 15000 });
    const after = await scrollState();
    assert.equal(after.top, 0);
    assert.equal(after.atEnd, false);
  });

  test("stops when the user presses Stop, keeping what had arrived", async () => {
    const { page } = session;
    model.reply(paragraphs("third", 400), 40);
    await ask("Write a very long reply.");
    await page.getByText("Paragraph 5 of the third reply.").waitFor();
    await stop().click();
    await stop().waitFor({ state: "hidden", timeout: 10000 });
    await page.getByText("Paragraph 5 of the third reply.").waitFor();
    assert.equal(await page.getByText("Paragraph 399 of the third reply.").count(), 0);
    assert.equal(model.requests(), 4);
  });
});
