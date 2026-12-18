import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { approvalTitle, isAtEnd, messageLabel } from "./conversation.ts";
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
