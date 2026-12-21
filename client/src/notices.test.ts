import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { activities, activityNotices } from "./notices.ts";
import type { ContextSummary } from "./protocol.ts";

function conversation(id: string, activity: ContextSummary["activity"], fields: Partial<ContextSummary> = {}): ContextSummary {
  return {
    context_id: id, context_type: "conversation", path: "", file: "", conversation: "", title: `chat ${id}`, is_modified: false,
    is_ephemeral: false, activity, read_only: false, column: 0, position: 0, ...fields,
  };
}

describe("activityNotices", () => {
  test("a reply that has finished, and a turn that has come to wait for an approval, are told about", () => {
    const before = activities([conversation("a", "responding"), conversation("b", "responding")]);
    assert.deepEqual(activityNotices(before, [conversation("a", ""), conversation("b", "approval")]), [
      { contextId: "a", title: "chat a", kind: "finished" },
      { contextId: "b", title: "chat b", kind: "approval" },
    ]);
  });

  test("an approval answered or stopped is not a finished reply, and nothing unchanged is told about", () => {
    const before = activities([conversation("a", "approval"), conversation("b", "responding"), conversation("c", "")]);
    assert.deepEqual(activityNotices(before, [conversation("a", ""), conversation("b", "responding"), conversation("c", "")]), []);
  });

  test("a conversation not seen before, and anything that is not a conversation, are not told about", () => {
    const terminal = conversation("t", "", { context_type: "terminal" });
    assert.deepEqual(activityNotices(new Map([["t", "responding"]]), [conversation("new", "approval"), terminal]), []);
  });
});
