import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { cardPlace, tourSteps } from "./tour.ts";

describe("tourSteps", () => {
  test("are the Qt desktop's eight steps, welcoming the user first and ending at Settings", () => {
    const steps = tourSteps("⌘Enter");
    assert.deepEqual(steps.map((step) => step.title), [
      "Welcome to Humbug", "Start Here", "Open a Conversation", "Your Workspace", "Send a Message", "Conversation History", "Navigation",
      "Settings & Help",
    ]);
    assert.deepEqual(steps[0].targets, []);
    assert.deepEqual(steps.at(-1)?.targets, [".hb-rail-settings"]);
  });

  test("names the shortcut that sends a prompt, and falls back to the workspace with no conversation open", () => {
    const send = tourSteps("Ctrl+Enter")[4];
    assert.match(send.text, /Ctrl\+Enter/);
    assert.equal(send.targets.at(-1), "main.columns");
  });

  test("brings the Conversations panel forward only for the step about it", () => {
    assert.deepEqual(tourSteps("⌘Enter").map((step) => step.showsConversations === true), [false, false, true, false, false, false, false, false]);
  });
});

describe("cardPlace", () => {
  const card = { width: 300, height: 160 };

  test("puts the card below what it is about when there is room, centred on it", () => {
    assert.deepEqual(cardPlace({ left: 400, top: 100, width: 200, height: 40 }, card, 1280, 800), { left: 350, top: 154 });
  });

  test("puts it above what is at the foot of the window", () => {
    assert.deepEqual(cardPlace({ left: 400, top: 770, width: 200, height: 24 }, card, 1280, 800), { left: 350, top: 596 });
  });

  test("puts it beside what is as tall as the window, and keeps it within the window", () => {
    assert.deepEqual(cardPlace({ left: 0, top: 0, width: 48, height: 800 }, card, 1280, 800), { left: 62, top: 320 });
  });
});
