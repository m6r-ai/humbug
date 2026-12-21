import assert from "node:assert/strict";
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { after, before, describe, test } from "node:test";

import { openSession } from "./harness.ts";
import type { Session } from "./harness.ts";

const MOD = process.platform === "darwin" ? "Meta" : "Control";
const SOURCE = 'def greet(name: str) -> str:\n    return f"Hello, {name}"\n\n\nprint(greet("Humbug"))\n';

describe("the editor", () => {
  let session: Session;

  before(async () => {
    session = await openSession({ "app.py": SOURCE, "outside.txt": "before\n" });
    await session.page.locator(".panel-list").getByText("app.py", { exact: true }).dblclick();
    await session.page.locator(".editor .monaco-editor .view-lines").waitFor();
  });

  after(async () => {
    await session.close();
  });

  /** Wait until the shown editor's text matches a pattern. */
  async function waitForText(pattern: RegExp, timeoutMs = 5000): Promise<void> {
    const end = Date.now() + timeoutMs;
    while (!pattern.test(await shownText())) {
      if (Date.now() > end) {
        assert.fail(`The editor did not show ${pattern}; it shows:\n${await shownText()}`);
      }

      await new Promise((resolve) => setTimeout(resolve, 50));
    }
  }

  /** Return the text the shown editor shows, line by line. */
  async function shownText(): Promise<string> {
    return session.page.evaluate(() =>
      [...document.querySelectorAll(".column .editor .view-line")]
        .filter((line) => (line as HTMLElement).offsetParent !== null)
        .map((line) => ({ top: parseFloat((line as HTMLElement).style.top), text: line.textContent ?? "" }))
        .sort((a, b) => a.top - b.top)
        .map((line) => line.text.replace(/ /g, " "))
        .join("\n"),
    );
  }

  test("shows the file's text in Humbug's colours", async () => {
    const { page } = session;
    assert.match(await shownText(), /def greet\(name: str\) -> str:/);
    await page.waitForFunction(() => {
      const colours = new Set([...document.querySelectorAll(".editor .view-line span span")].map((span) => getComputedStyle(span).color));
      return colours.size >= 3;
    });
  });

  test("follows the window's theme when the user changes it", async () => {
    const { page } = session;
    const background = (): Promise<string> =>
      page.evaluate(() => getComputedStyle(document.querySelector(".column .editor .monaco-editor-background") as Element).backgroundColor);
    for (const [theme, colour] of [["DARK", "rgb(8, 8, 8)"], ["LIGHT", "rgb(251, 252, 254)"]]) {
      await page.evaluate((id) => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand(id), `theme:${theme}`);
      await page.waitForFunction((name) => document.documentElement.dataset.theme === name, theme.toLowerCase());
      assert.equal(await background(), colour);
      await page.waitForFunction(() => {
        const spans = [...document.querySelectorAll(".column .editor .view-line span span")];
        return new Set(spans.map((span) => getComputedStyle(span).color)).size >= 3;
      });
    }
  });

  test("saves what the user typed to the file", async () => {
    const { page, mindspace } = session;
    await page.locator(".editor .view-lines").click();
    await page.keyboard.press(`${MOD}+End`);
    await page.keyboard.type("# typed in the window\n");
    await page.keyboard.press(`${MOD}+s`);
    const path = join(mindspace, "app.py");
    await waitUntil(() => readFileSync(path, "utf8").includes("# typed in the window"));
    assert.equal(readFileSync(path, "utf8"), `${SOURCE}# typed in the window\n`);
  });

  test("undoes typing", async () => {
    const { page } = session;
    await page.keyboard.type("undo me");
    await waitForText(/undo me/);
    await page.keyboard.press(`${MOD}+z`);
    await waitForText(/^(?![\s\S]*undo me)/);
  });

  test("shows a change made to the file outside the window", async () => {
    const { page, mindspace } = session;
    await page.locator(".panel-list").getByText("outside.txt", { exact: true }).dblclick();
    await waitForText(/^before$/m);
    writeFileSync(join(mindspace, "outside.txt"), "changed outside\n");
    await waitForText(/^changed outside$/m, 10000);
  });

  test("opens its own find, and its own go to line", async () => {
    const { page } = session;
    await page.locator(".editor .view-lines").click();
    await page.keyboard.press(`${MOD}+f`);
    await page.locator(".editor .find-widget.visible").waitFor();
    await page.keyboard.press("Escape");
    await page.locator(".editor .find-widget.visible").waitFor({ state: "detached" });
    await page.keyboard.press("Control+g");
    await page.locator(".quick-input-widget").waitFor({ state: "visible" });
    await page.keyboard.press("Escape");
  });
});

async function waitUntil(condition: () => boolean, timeoutMs = 5000): Promise<void> {
  const end = Date.now() + timeoutMs;
  while (!condition()) {
    if (Date.now() > end) {
      throw new Error("Timed out waiting");
    }

    await new Promise((resolve) => setTimeout(resolve, 50));
  }
}
