import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { approvalTitle, currentPrompt, isAtEnd, markdownText, messageLabel, messageActions, promptMarkers, savedFileName, sizeLabel } from "./conversation.ts";
import type { ConversationEntry, ToolApproval } from "./protocol.ts";

function entry(fields: Partial<ConversationEntry>): ConversationEntry {
  return {
    id: "m",
    source: "ai",
    tree: { kind: "document", children: [] },
    shown: true,
    completed: true,
    model: null,
    user_name: null,
    error: false,
    attachments: [],
    text: "",
    ...fields,
  };
}

describe("messageLabel", () => {
  test("the user's prompt is theirs", () => {
    assert.equal(messageLabel(entry({ source: "user" })), "You");
  });

  test("a prompt from another AI names it", () => {
    assert.equal(messageLabel(entry({ source: "user", user_name: "Planner" })), "Prompt from Planner");
  });

  test("a response names its model", () => {
    assert.equal(messageLabel(entry({ source: "ai", model: "model-x" })), "model-x");
    assert.equal(messageLabel(entry({ source: "ai" })), "AI");
  });

  test("reasoning is labelled as reasoning", () => {
    assert.equal(messageLabel(entry({ source: "reasoning", model: "model-x" })), "model-x reasoning");
  });

  test("a system message that reports an error says so", () => {
    assert.equal(messageLabel(entry({ source: "system", error: true })), "Error");
    assert.equal(messageLabel(entry({ source: "system" })), "Humbug");
  });

  test("tool calls, results and queued prompts are labelled", () => {
    assert.equal(messageLabel(entry({ source: "tool_call" })), "Tool call");
    assert.equal(messageLabel(entry({ source: "tool_result" })), "Tool result");
    assert.equal(messageLabel(entry({ source: "user_queued" })), "You (queued)");
  });
});

describe("approvalTitle", () => {
  const approval: ToolApproval = {
    message_id: null,
    tool: "filesystem",
    operation: "write_file",
    reason: "",
    context: null,
    destructive: false,
    file_change: true,
  };

  test("a tool call is named with its operation", () => {
    assert.equal(approvalTitle(approval), "filesystem.write_file needs your approval");
  });

  test("a destructive tool call says it cannot be undone", () => {
    assert.equal(
      approvalTitle({ ...approval, operation: null, destructive: true }),
      "filesystem wants to make a change that cannot be undone",
    );
  });
});

describe("isAtEnd", () => {
  test("the end is showing when the scroll reaches it, or nearly does", () => {
    assert.equal(isAtEnd(600, 400, 1000), true);
    assert.equal(isAtEnd(570, 400, 1000), true);
  });

  test("the end is not showing when scrolled well above it", () => {
    assert.equal(isAtEnd(100, 400, 1000), false);
  });
});

function paragraph(text: string) {
  return { kind: "document", children: [{ kind: "paragraph", children: [{ kind: "text", text, children: [] }] }] };
}

describe("prompt markers", () => {
  const entries = [
    entry({ id: "p1", source: "user", tree: paragraph("First   question") }),
    entry({ id: "r1", source: "ai" }),
    entry({ id: "hidden", source: "user", shown: false }),
    entry({ id: "p2", source: "user", tree: paragraph("Second") }),
  ];
  const sizes = [100, 300, 0, 100];

  test("each shown prompt has a marker where it starts in the conversation, named by its text", () => {
    assert.deepEqual(promptMarkers(entries, sizes), [
      { id: "p1", position: 0, text: "First question" },
      { id: "p2", position: 0.8, text: "Second" },
    ]);
  });

  test("a long prompt's marker names only its start", () => {
    const [marker] = promptMarkers([entry({ id: "p", source: "user", tree: paragraph("x".repeat(400)) })], [10]);
    assert.equal(marker.text, `${"x".repeat(180)}…`);
  });

  test("the prompt being read is the last to start at or above the top of the view", () => {
    assert.equal(currentPrompt(entries, sizes, 0), "p1");
    assert.equal(currentPrompt(entries, sizes, 399), "p1");
    assert.equal(currentPrompt(entries, sizes, 400), "p2");
    assert.equal(currentPrompt([entry({ source: "ai" })], [10], 0), null);
  });
});

describe("markdownText", () => {
  test("a message's text keeps its words, its code and a line between blocks", () => {
    const tree = {
      kind: "document",
      children: [
        { kind: "paragraph", children: [{ kind: "text", text: "Run ", children: [] }, { kind: "inline_code", text: "ls", children: [] }] },
        { kind: "code_block", text: "echo hi", children: [] },
      ],
    };
    assert.equal(markdownText(tree), "Run ls\necho hi\n");
  });
});

describe("sizeLabel", () => {
  test("a size is given in the unit that reads best", () => {
    assert.equal(sizeLabel(512), "512 B");
    assert.equal(sizeLabel(2048), "2 KB");
    assert.equal(sizeLabel(3 * 1024 * 1024), "3.0 MB");
  });
});

describe("messageActions", () => {
  test("a prompt is copied, edited, forked from, saved and deleted from, with copy, edit and fork on its toolbar", () => {
    assert.deepEqual(messageActions("user", false), {
      all: ["copy", "copyText", "edit", "fork", "save", "delete"],
      shown: ["copy", "edit", "fork"],
    });
  });

  test("a reply is copied, asked for again, forked after and saved, and shared where the system can", () => {
    assert.deepEqual(messageActions("ai", true), {
      all: ["copy", "copyText", "regenerate", "fork", "save", "share"],
      shown: ["copy", "regenerate"],
    });
  });

  test("reasoning is only copied, saved and shared, and a tool call has no actions", () => {
    assert.deepEqual(messageActions("reasoning", true), { all: ["copy", "copyText", "save", "share"], shown: ["copy"] });
    assert.deepEqual(messageActions("tool_call", true), { all: [], shown: [] });
  });
});

describe("savedFileName", () => {
  test("names a message's file from its first words, without Markdown or punctuation", () => {
    assert.equal(savedFileName("# How does **part 2** work?"), "how-does-part-2-work.md");
  });

  test("keeps the name short, and names a message with no words 'message'", () => {
    assert.ok(savedFileName("word ".repeat(40)).length <= 51);
    assert.equal(savedFileName("```\n```"), "message.md");
  });
});
