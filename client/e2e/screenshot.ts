import { mkdirSync } from "node:fs";

import { openSession } from "./harness.ts";

/**
 * Open a sample mindspace and save pictures of the window in each theme, for checking the design by eye.
 */
const out = process.argv[2] ?? "screenshots";
mkdirSync(out, { recursive: true });
const session = await openSession({
  "README.md": "# Sample\n\nA mindspace for looking at the window.\n\n- one\n- two\n",
  "src/app.py": "def greet(name: str) -> str:\n    return f\"Hello, {name}\"\n\n\nprint(greet(\"Humbug\"))\n",
  "docs/notes.md": "Notes\n",
});
try {
  const { page } = session;
  await page.setViewportSize({ width: 1280, height: 800 }).catch(() => undefined);
  await page.locator(".panel-list").getByText("src", { exact: true }).click();
  await page.locator(".panel-list").getByText("app.py", { exact: true }).dblclick();
  await page.locator(".editor textarea").waitFor();
  await page.locator(".panel-list").getByText("README.md", { exact: true }).click({ button: "right" });
  await page.waitForTimeout(600);
  for (const theme of ["dark", "light"]) {
    // Chosen as the View menu chooses it, so Humbug saves it and the whole window, the editor included, follows.
    await page.evaluate((name) => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand(`theme:${name.toUpperCase()}`), theme);
    await page.waitForFunction((name) => document.documentElement.dataset.theme === name, theme);
    await page.waitForTimeout(300);
    await page.screenshot({ path: `${out}/workbench-${theme}.png` });
  }
} finally {
  await session.close();
}
