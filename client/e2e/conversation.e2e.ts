import assert from "node:assert/strict";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

const MESSAGES = 2000;
const MOD = process.platform === "darwin" ? "Meta" : "Control";

/**
 * Return a transcript of a long conversation: prompts and responses in turn, each response a few paragraphs and a code block.
 */
function longTranscript(): string {
  const start = Date.parse("2026-01-01T00:00:00Z");
  const conversation = Array.from({ length: MESSAGES }, (_, index) => ({
    id: `message-${index}`,
    timestamp: new Date(start + index * 1000).toISOString(),
    type: index % 2 === 0 ? "user_message" : "ai_response",
    content:
      index % 2 === 0
        ? `Question ${index}: how does part ${index} work?`
        : `Answer ${index}. ${"This paragraph explains the part in some detail. ".repeat(6)}\n\n` +
          `- first point about ${index}\n- second point\n\n\`\`\`python\ndef part_${index}():\n    return ${index}\n\`\`\`\n`,
    completed: true,
  }));
  return JSON.stringify({ metadata: { version: "0.1", id: "11111111-2222-3333-4444-555555555555", parent: null }, conversation });
}

describe("a long conversation", () => {
  let session: Session;
  let openedMs = 0;

  before(async () => {
    session = await openSession();
    const folder = join(session.mindspace, ".humbug", "conversations");
    mkdirSync(folder, { recursive: true });
    writeFileSync(join(folder, "long.conv"), longTranscript());
    const { page } = session;
    await page.locator(".hb-rail-tab[aria-label='Conversations']").click();
    const item = page.locator(".panel-list").getByText("long", { exact: true });
    await item.waitFor();
    const started = Date.now();
    await item.dblclick();
    await page.locator(".conversation .message-slot").last().waitFor();
    await page.getByText(`Answer ${MESSAGES - 1}.`, { exact: false }).waitFor();
    openedMs = Date.now() - started;
  });

  after(async () => {
    await session.close();
  });

  test("opens at its end, with only the messages near the view in the page", async () => {
    const { page } = session;
    const slots = await page.locator(".conversation .message-slot").count();
    assert.ok(slots > 0 && slots < 60, `${slots} messages are in the page`);
    const atEnd = await page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      return scroller.scrollHeight - scroller.scrollTop - scroller.clientHeight < 40;
    });
    assert.equal(atEnd, true);
    console.log(`  opened ${MESSAGES} messages in ${openedMs} ms, with ${slots} in the page`);
    const coloured = await page.locator(".conversation .message pre code span[class^='syntax-']").count();
    assert.ok(coloured > 0, "the code blocks are in Humbug's colours");
  });

  test("glides to a prompt from its marker, ending with the prompt at the top of the view", async () => {
    const { page } = session;
    await page.evaluate(() => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand("promptMarkers"));
    const marker = page.locator(".prompt-marker").nth(500);
    await marker.waitFor();
    const start = await page.evaluate(() => (document.querySelector(".conversation-scroller") as HTMLElement).scrollTop);
    // A thousand prompts' markers overlap in the strip, so this one is clicked directly.
    await marker.evaluate((button) => (button as HTMLElement).click());
    // Part way through, the view is between where it was and where it is going.
    await page.waitForTimeout(80);
    const during = await page.evaluate(() => (document.querySelector(".conversation-scroller") as HTMLElement).scrollTop);
    await page.locator(".message-slot", { hasText: "Question 1000:" }).waitFor();
    await page.waitForFunction(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      const slot = [...document.querySelectorAll(".message-slot")].find((node) => node.textContent?.includes("Question 1000:"));
      return slot !== undefined && Math.abs(slot.getBoundingClientRect().top - scroller.getBoundingClientRect().top) < 2;
    });
    assert.ok(during < start, `the view had moved part of the way (${start} to ${during})`);
    await page.evaluate(() => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand("promptMarkers"));
  });

  test("offers to jump back to the latest message once scrolled away from it, and copies code", async () => {
    const { page } = session;
    const jump = page.locator(".conversation-jump");
    await page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      scroller.scrollTop = scroller.scrollHeight;
    });
    await jump.waitFor({ state: "hidden" });
    await page.evaluate(() => ((document.querySelector(".conversation-scroller") as HTMLElement).scrollTop = 0));
    await jump.waitFor();
    await jump.click();
    // Part way through, the view is between the top and the end rather than at either.
    await page.waitForTimeout(80);
    const during = await page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      return { top: scroller.scrollTop, end: scroller.scrollHeight - scroller.clientHeight };
    });
    assert.ok(during.top > 0 && during.top < during.end, `the view had moved part of the way (${during.top} of ${during.end})`);
    await jump.waitFor({ state: "hidden" });
    await page.getByText(`Answer ${MESSAGES - 1}.`, { exact: false }).waitFor();
    assert.ok((await page.locator(".conversation pre.with-copy .code-copy").count()) > 0);
  });

  test("scrolls through the whole conversation smoothly, drawing what comes into view", async () => {
    const { page } = session;
    const timing = await page.evaluate(async () => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      const frames: number[] = [];
      let last = performance.now();
      for (let step = 0; step < 120; step++) {
        scroller.scrollTop -= scroller.clientHeight * 0.8;
        await new Promise((resolve) => requestAnimationFrame(resolve));
        const now = performance.now();
        frames.push(now - last);
        last = now;
      }

      const slow = frames.map((ms, step) => [step, Math.round(ms)]).filter(([, ms]) => ms > 40);
      frames.sort((a, b) => a - b);
      return { median: frames[Math.floor(frames.length / 2)], worst: frames[frames.length - 1], slow };
    });
    assert.ok(await page.locator(".conversation .message-slot").count() < 60);
    console.log(`  scrolling: median frame ${timing.median.toFixed(1)} ms, worst ${timing.worst.toFixed(1)} ms, slow ${JSON.stringify(timing.slow)}`);
    assert.ok(timing.median < 50, `median frame ${timing.median} ms`);
  });

  test("finds text in a message far from the view, and shows it", async () => {
    const { page } = session;
    await page.evaluate(() => {
      const scroller = document.querySelector(".conversation-scroller") as HTMLElement;
      scroller.scrollTop = scroller.scrollHeight;
    });
    await page.locator(".conversation-scroller").click({ position: { x: 5, y: 5 } });
    await page.keyboard.press(`${MOD}+f`);
    await page.locator(".find-bar .find-input").fill("part_7()");
    await page.getByText("def part_7():", { exact: false }).waitFor();
    assert.equal(await page.locator(".find-count").textContent(), "1 of 1");
    const marked = await page.evaluate(() => CSS.highlights.get("find-current")?.size ?? 0);
    assert.equal(marked, 1);
    await page.keyboard.press("Escape");
  });
});
