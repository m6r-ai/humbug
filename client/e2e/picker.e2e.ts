import assert from "node:assert/strict";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

describe("the mindspace picker with no mindspace open", () => {
  let session: Session;

  before(async () => {
    session = await openSession({ "notes.md": "# Notes\n" });
  });

  after(async () => {
    await session.close();
  });

  test("is a modal over Humbug's mark, which stays until a mindspace is chosen", async () => {
    const { page } = session;
    await page.evaluate(() => (window as unknown as { __humbugCommand: (id: string) => void }).__humbugCommand("closeMindspace"));
    const modal = page.locator("dialog.hb-modal", { has: page.locator(".picker") });
    await modal.waitFor();
    assert.equal(await page.locator(".picker-backdrop").isVisible(), true);
    assert.equal(await modal.locator("button", { hasText: "Cancel" }).isVisible(), false);
    assert.equal(await modal.locator(".hb-modal-header button[aria-label='Close']").isVisible(), false);

    await page.keyboard.press("Escape");
    assert.equal(await modal.isVisible(), true);

    // Choosing the mindspace it was in closes the picker and shows it again.
    await modal.locator(".picker-row", { hasText: "mindspace" }).first().click();
    await page.locator(".hb-workbench-body").waitFor();
    await modal.waitFor({ state: "detached" });
  });
});
