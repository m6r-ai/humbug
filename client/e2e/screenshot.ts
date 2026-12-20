import { spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";

import type { Page } from "playwright";

import { startFakeModel } from "./fake-model.ts";
import { openSession } from "./harness.ts";

/**
 * Open a sample mindspace and save pictures of each of the window's main screens in each theme, for checking the design by eye.
 */
const out = process.argv[2] ?? "screenshots";
mkdirSync(out, { recursive: true });

const README = `# Sample project

A mindspace for looking at the window: **bold**, *emphasis*, \`inline code\` and a [link](https://example.com).

## Steps

1. Open a file from the Files panel.
2. Ask the AI about it.

> A quotation, set apart from the text around it.

| Name | Kind | Size |
| --- | --- | --: |
| app.py | Python | 1.2 KB |
| README.md | Markdown | 640 B |

\`\`\`python
def greet(name: str) -> str:
    return f"Hello, {name}"
\`\`\`
`;

const APP = `from dataclasses import dataclass


@dataclass
class Greeting:
    """A greeting for someone."""

    name: str
    excited: bool = False

    def text(self) -> str:
        mark = "!" if self.excited else "."
        return f"Hello, {self.name}{mark}"


def main() -> None:
    for name in ["Ada", "Grace", "Linus"]:
        print(Greeting(name, excited=True).text())


if __name__ == "__main__":
    main()
`;

function transcript(): string {
  const start = Date.parse("2026-06-01T09:00:00Z");
  const messages: [string, string][] = [
    ["user_message", "How do I make the greeting in `src/app.py` say goodbye as well?"],
    ["ai_reasoning", "The user wants a farewell alongside the greeting. A second method on the dataclass keeps it simple."],
    ["tool_call", "filesystem.read_file\n\npath: src/app.py"],
    ["tool_result", "from dataclasses import dataclass\n..."],
    [
      "ai_response",
      "Add a `farewell` method beside `text`, so each greeting can also say goodbye:\n\n" +
        "```python\ndef farewell(self) -> str:\n    return f\"Goodbye, {self.name}.\"  # a polite exit\n```\n\n" +
        "Then call it from `main`:\n\n- **Greet** each person first\n- **Say goodbye** once the loop ends\n\n" +
        "| Method | Returns |\n| --- | --- |\n| `text()` | the greeting |\n| `farewell()` | the goodbye |\n",
    ],
    ["user_message", "Great, thanks. Can you also add a test for it?"],
    [
      "ai_response",
      "Here is a test that checks both messages:\n\n```python\nfrom app import Greeting\n\n\ndef test_farewell():\n    assert Greeting(\"Ada\").farewell() == \"Goodbye, Ada.\"\n```\n\nRun it with `pytest`.",
    ],
  ];
  const conversation = messages.map(([type, content], index) => ({
    id: `m${index}`,
    timestamp: new Date(start + index * 30000).toISOString(),
    type,
    content,
    completed: true,
    ...(type.startsWith("ai") ? { model: "gemma3:27b", provider: "vllm" } : {}),
  }));
  return JSON.stringify({ metadata: { version: "0.1", id: "11111111-2222-3333-4444-555555555557", parent: null }, conversation });
}

async function command(page: Page, id: string): Promise<void> {
  await page.evaluate((name) => (window as unknown as { __humbugCommand(id: string): void }).__humbugCommand(name), id);
}

async function shoot(page: Page, name: string): Promise<void> {
  for (const theme of ["dark", "light"]) {
    // Chosen as the View menu chooses it, so Humbug saves it and the whole window, the editor included, follows.
    await command(page, `theme:${theme.toUpperCase()}`);
    await page.waitForFunction((wanted) => document.documentElement.dataset.theme === wanted, theme);
    await page.waitForTimeout(350);
    await page.screenshot({ path: `${out}/${name}-${theme}.png` });
  }
}

const model = await startFakeModel();
const session = await openSession(
  { "README.md": README, "src/app.py": APP, "src/util/strings.py": "def shout(text: str) -> str:\n    return text.upper()\n", "docs/notes.md": "Notes about greetings.\n" },
  { ai_backends: { vllm: { enabled: true, api_key: "", url: model.url } } },
);
try {
  const { page } = session;
  const folder = join(session.mindspace, ".humbug", "conversations");
  mkdirSync(folder, { recursive: true });
  writeFileSync(join(folder, "Greeting help.conv"), transcript());
  // A repository with the sample committed, so the diff scene has a change to show.
  for (const args of [["init", "-q"], ["add", "-A"], ["-c", "user.name=Sample", "-c", "user.email=sample@example.invalid", "commit", "-q", "-m", "Sample"]]) {
    spawnSync("git", args, { cwd: session.mindspace });
  }

  const files = page.locator(".panel-list");
  await files.getByText("src", { exact: true }).click();
  await files.getByText("util", { exact: true }).click();
  await files.getByText("app.py", { exact: true }).dblclick();
  await page.locator(".editor .view-lines").waitFor();
  await page.waitForTimeout(600);
  await shoot(page, "editor");

  await files.getByText("README.md", { exact: true }).click({ button: "right" });
  await page.locator(".hb-menu").waitFor();
  await shoot(page, "menu");
  await page.keyboard.press("Escape");

  await page.locator(".hb-rail-tab[aria-label='Conversations']").click();
  await page.locator(".panel-list").getByText("Greeting help", { exact: true }).dblclick();
  await page.locator(".conversation .message-slot").last().waitFor();
  await page.waitForTimeout(400);
  await shoot(page, "conversation");

  await page.locator(".conversation-model button", { hasText: "Settings" }).click();
  await page.locator(".settings-form").waitFor();
  await shoot(page, "conversation-settings");
  await page.locator("dialog.hb-modal button", { hasText: "Cancel" }).click();

  await page.locator(".conversation-scroller").click({ position: { x: 5, y: 5 } });
  await command(page, "find");
  await page.locator(".find-bar .find-input").fill("farewell");
  await shoot(page, "find");
  await page.keyboard.press("Escape");

  await command(page, "quickSwitcher");
  await page.locator(".quick-switcher-input").waitFor();
  await page.keyboard.type("app");
  await shoot(page, "quick-switcher");
  await page.keyboard.press("Escape");

  await page.locator(".hb-rail-tab[aria-label='Search']").click();
  await page.locator(".search input[type='search']").fill("greet");
  await page.keyboard.press("Enter");
  await page.waitForTimeout(800);
  await shoot(page, "search");

  writeFileSync(join(session.mindspace, "src", "app.py"), APP.replace("Hello", "Hello there").replace("def main", "def farewell(name: str) -> str:\n    return f\"Goodbye, {name}\"\n\n\ndef main"));
  await page.locator(".hb-rail-tab[aria-label='Version Control']").click();
  await page.locator(".panel-list").getByText("app.py", { exact: true }).dblclick();
  await page.locator(".diff-summary", { hasText: /changes?$/ }).waitFor();
  await page.waitForTimeout(600);
  await shoot(page, "diff");

  await command(page, "newTerminal");
  await page.waitForTimeout(1200);
  await shoot(page, "terminal");

  await page.waitForTimeout(900);
  await command(page, "tabOverview");
  await page.locator(".tab-views-grid .tab-card").first().waitFor();
  await page.waitForTimeout(300);
  await shoot(page, "tab-overview");
  await page.locator(".tab-views-modes button", { hasText: "Carousel" }).click();
  await page.waitForTimeout(600);
  await shoot(page, "tab-carousel");
  await page.keyboard.press("Escape");

  await command(page, "settings");
  await page.locator(".settings-dialog").waitFor();
  await page.waitForTimeout(500);
  await shoot(page, "settings");
  await page.locator(".settings-nav-item", { hasText: "AI Tools" }).click();
  await page.waitForTimeout(300);
  await shoot(page, "settings-tools");
  await page.locator(".settings-nav-item", { hasText: "AI Backends" }).click();
  await page.waitForTimeout(300);
  await shoot(page, "settings-backends");
  await page.keyboard.press("Escape");

  await command(page, "customiseColours");
  await page.locator(".colour-picker").waitFor();
  await page.locator(".colour-preset", { hasText: "Midnight Blue" }).click();
  await page.waitForTimeout(300);
  await shoot(page, "colours");
  await page.locator("dialog.hb-modal button", { hasText: "Cancel" }).click();

  await command(page, "tokenUsage");
  await page.locator(".report").waitFor();
  await page.waitForTimeout(300);
  await shoot(page, "usage");
  await page.keyboard.press("Escape");

  await command(page, "mindspaceLog");
  await page.locator(".report-log > li").first().waitFor();
  await shoot(page, "log");
  await page.keyboard.press("Escape");

  await command(page, "about");
  await page.locator(".about").waitFor();
  await page.waitForTimeout(300);
  await shoot(page, "about");
  await page.keyboard.press("Escape");

  while ((await page.locator(".tab-item").count()) > 0) {
    await page.locator(".tab-item.active .tab-close").first().click();
    await page.waitForTimeout(200);
  }

  await page.locator(".empty-column").waitFor();
  await shoot(page, "empty");

  await command(page, "closeMindspace");
  await page.locator(".picker-panel").waitFor();
  await page.waitForTimeout(400);
  await shoot(page, "picker");
} finally {
  await session.close();
  await model.close();
}
