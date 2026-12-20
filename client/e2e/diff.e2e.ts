import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { afterEach, describe, test } from "node:test";

import type { Page } from "playwright";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

const MOD = process.platform === "darwin" ? "Meta" : "Control";

const BEFORE = `def greet(name):
    return "Hello, " + name


def main():
    print(greet("Ada"))
`;

const AFTER = `def greet(name):
    return "Hello there, " + name


def farewell(name):
    return "Goodbye, " + name


def main():
    print(greet("Ada"))
`;

let session: Session | null = null;

afterEach(async () => {
  await session?.close();
  session = null;
});

/**
 * Run git in the test's own mindspace, a temporary folder, to make it a repository with the file committed.
 */
function commitAll(folder: string): void {
  for (const args of [["init", "-q"], ["add", "-A"], ["-c", "user.name=Test", "-c", "user.email=test@example.invalid", "commit", "-q", "-m", "start"]]) {
    const run = spawnSync("git", args, { cwd: folder, encoding: "utf8" });
    assert.equal(run.status, 0, run.stderr);
  }
}

/** Return the distinct colours the text on one side of the diff is drawn in. */
/** A mindspace's settings asking for its diffs side by side, as a file to give a session. */
const SIDE_BY_SIDE = { ".humbug/settings.json": JSON.stringify({ editor: { diffSideBySide: true } }) };

async function coloursOf(page: Page, side: "original" | "modified"): Promise<number> {
  return page.evaluate((which) => {
    const spans = document.querySelectorAll(`.diff .editor.${which} .view-line span span`);
    return new Set([...spans].map((span) => getComputedStyle(span).color)).size;
  }, side);
}

describe("a diff", () => {
  test("of a file changed since its last commit shows both versions, coloured, with the changes marked", async () => {
    session = await openSession({ "greet.py": BEFORE, ...SIDE_BY_SIDE });
    commitAll(session.mindspace);
    writeFileSync(join(session.mindspace, "greet.py"), AFTER);
    const { page } = session;

    await page.locator(".hb-rail-tab[aria-label='Version Control']").click();
    await page.locator(".panel-list").getByText("greet.py", { exact: true }).click();
    await page.locator(".diff .monaco-diff-editor").waitFor();
    await page.locator(".diff-summary", { hasText: /^\d+ changes?$/ }).waitFor();

    // Each side holds its version, and the changes are marked down to the characters within a line.
    await page.locator(".diff .editor.modified .view-line", { hasText: "def farewell(name):" }).waitFor();
    await page.locator(".diff .editor.original .view-line", { hasText: "return \"Hello, \" + name" }).waitFor();
    assert.ok((await page.locator(".diff .editor.modified .line-insert").count()) > 0);
    assert.ok((await page.locator(".diff .editor.modified .char-insert").count()) > 0);
    assert.ok((await page.locator(".diff .editor.original .char-delete").count()) > 0);

    // Both sides are in Humbug's colours for Python.
    await page.waitForFunction(() => new Set([...document.querySelectorAll(".diff .editor.modified .view-line span span")].map((span) => getComputedStyle(span).color)).size >= 3);
    assert.ok((await coloursOf(page, "original")) >= 3);
  });

  test("starts inline, as a new mindspace's settings say, and can be switched and folded", async () => {
    session = await openSession({ "greet.py": BEFORE });
    commitAll(session.mindspace);
    writeFileSync(join(session.mindspace, "greet.py"), AFTER);
    const { page } = session;

    await page.locator(".hb-rail-tab[aria-label='Version Control']").click();
    await page.locator(".panel-list").getByText("greet.py", { exact: true }).click();
    await page.locator(".diff-summary", { hasText: /^\d+ changes?$/ }).waitFor();
    const inline = page.locator(".diff-toolbar button", { hasText: "Inline" });
    assert.equal(await inline.getAttribute("aria-pressed"), "true");
    // Inline, the old version keeps only a narrow strip; the changes are shown within the new one.
    await page.waitForFunction(() => (document.querySelector(".diff .editor.original")?.getBoundingClientRect().width ?? 0) < 60);

    await inline.click();
    assert.equal(await inline.getAttribute("aria-pressed"), "false");
    await page.waitForFunction(() => (document.querySelector(".diff .editor.original")?.getBoundingClientRect().width ?? 0) > 200);

    const fold = page.locator(".diff-toolbar button", { hasText: "Hide unchanged" });
    await fold.click();
    assert.equal(await fold.getAttribute("aria-pressed"), "true");
    assert.equal(await page.evaluate(() => localStorage.getItem("humbug.diff.collapse")), "true");
  });

  test("of a change the journal recorded compares the version it replaced with the file now", async () => {
    session = await openSession({ "notes.py": "count = 1\n", ...SIDE_BY_SIDE });
    const { page } = session;

    await page.locator(".panel-list").getByText("notes.py", { exact: true }).dblclick();
    await page.locator(".editor .view-lines").click();
    await page.keyboard.press(`${MOD}+End`);
    await page.keyboard.type("\ntotal = count + 41");
    await page.keyboard.press(`${MOD}+s`);
    await page.waitForFunction(() => !document.querySelector(".tab-item.active .tab-title")?.textContent?.includes("●"));

    await page.locator(".hb-rail-tab[aria-label='Journal']").click();
    await page.locator(".panel-list .journal-row", { hasText: "notes.py" }).first().click();
    await page.locator(".diff-summary", { hasText: /^\d+ changes?$/ }).waitFor();
    await page.locator(".diff .editor.modified .view-line", { hasText: "total = count + 41" }).waitFor();
    assert.equal(await page.locator(".diff .editor.original .view-line", { hasText: "total" }).count(), 0);
  });
});
