import { spawn } from "node:child_process";
import type { ChildProcessWithoutNullStreams } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { createInterface } from "node:readline";
import { fileURLToPath } from "node:url";

import { _electron as electron } from "playwright";
import type { ElectronApplication, Page } from "playwright";

const CLIENT = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const REPOSITORY = resolve(CLIENT, "..");
const PYTHON = process.platform === "win32" ? join(REPOSITORY, "venv", "Scripts", "python.exe") : join(REPOSITORY, "venv", "bin", "python");

/**
 * A Humbug window showing a mindspace made for one test, with a home folder of its own.
 */
export interface Session {
  app: ElectronApplication;
  page: Page;
  mindspace: string;
  close: () => Promise<void>;
}

/**
 * Start Humbug's server on a new mindspace holding the given files, and open the built window on it.
 *
 * The user's settings, such as an AI backend to use, can be given too.  The tour is taken to have been
 * seen, so that it does not cover what a test is doing, unless the settings say otherwise.
 *
 * Nothing outside a temporary folder is read or written: the server and the
 * window are given a home folder of their own.  The window's own data folder can be given the size and
 * place it last closed at, as `windowState`.
 */
export async function openSession(files: Record<string, string> = {}, userSettings?: object, windowState?: object): Promise<Session> {
  const root = mkdtempSync(join(tmpdir(), "humbug-e2e-"));
  const home = join(root, "home");
  const mindspace = join(root, "mindspace");
  mkdirSync(home);
  mkdirSync(mindspace);
  mkdirSync(join(home, ".humbug"));
  writeFileSync(join(home, ".humbug", "user-settings.json"), JSON.stringify({ onboardingTourVersion: 1, ...userSettings }));

  for (const [name, text] of Object.entries(files)) {
    mkdirSync(dirname(join(mindspace, name)), { recursive: true });
    writeFileSync(join(mindspace, name), text);
  }

  const env = { ...process.env, HOME: home, USERPROFILE: home, PYTHONPATH: `${REPOSITORY}:${join(REPOSITORY, "src")}` };
  const server: ChildProcessWithoutNullStreams = spawn(PYTHON, ["-m", "tools.ui_test_server", mindspace], { cwd: REPOSITORY, env });
  const url = await new Promise<string>((found, failed) => {
    const lines = createInterface({ input: server.stdout });
    lines.on("line", (line) => {
      if (line.startsWith("HUMBUG_UI_URL=")) {
        found(line.slice("HUMBUG_UI_URL=".length));
      }
    });
    server.on("exit", (code) => failed(new Error(`Humbug's server stopped (${code})`)));
  });
  if (windowState !== undefined) {
    mkdirSync(join(root, "electron"));
    writeFileSync(join(root, "electron", "window-state.json"), JSON.stringify(windowState));
  }

  const app = await electron.launch({
    args: [CLIENT, `--user-data-dir=${join(root, "electron")}`],
    cwd: CLIENT,
    env: { ...env, HUMBUG_UI_URL: url },
  });
  const page = await app.firstWindow();
  const problems: string[] = [];
  page.on("pageerror", (error) => problems.push(error.message));
  page.on("console", (message) => {
    if (message.type() === "error") {
      problems.push(message.text());
    }
  });
  try {
    await page.waitForSelector(".hb-workbench-body", { timeout: 15000 });
  } catch (error) {
    await app.close().catch(() => undefined);
    server.kill();
    throw new Error(`The window did not show the mindspace: ${problems.join("; ") || String(error)}`);
  }
  return {
    app,
    page,
    mindspace,
    close: async () => {
      // Humbug stops first, as it does when python -m ui ends, so the window,
      // no longer able to ask it, closes at once.
      server.stdin.end();
      await new Promise((done) => {
        if (server.exitCode !== null) {
          done(null);
        } else {
          server.on("exit", done);
          setTimeout(() => server.kill(), 5000);
        }
      });
      await page.locator(".status").waitFor({ timeout: 5000 }).catch(() => undefined);
      await app.close().catch(() => undefined);
      rmSync(root, { recursive: true, force: true });
    },
  };
}
