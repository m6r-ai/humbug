import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { arrangeColumns, contextsToShow } from "./layout.ts";
import type { ContextSummary, LayoutMessage } from "./protocol.ts";

function context(id: string, column: number, position: number): ContextSummary {
  return {
    context_id: id,
    context_type: "editor",
    path: `/m/${id}.py`,
    file: `${id}.py`,
    conversation: "",
    title: `${id}.py`,
    is_modified: false,
    is_ephemeral: false,
    activity: "",
    read_only: false,
    column,
    position,
  };
}

function layout(contexts: ContextSummary[], overrides: Partial<LayoutMessage> = {}): LayoutMessage {
  return { type: "layout", mindspace: "/ms", theme: "system", palette: { theme: "SYSTEM", custom: {} }, font_size: null, font_ligatures: true, language: "EN", prompt_markers: false, tour_due: false, version: 60, contexts, focused_id: null, num_columns: 1, current_by_column: {}, ...overrides };
}

describe("arrangeColumns", () => {
  test("contexts are placed in their columns in position order", () => {
    const columns = arrangeColumns(
      layout([context("b", 0, 1), context("c", 1, 0), context("a", 0, 0)], { num_columns: 2 }),
      new Map(),
    );
    assert.deepEqual(
      columns.map((column) => column.tabs.map((tab) => tab.context_id)),
      [["a", "b"], ["c"]],
    );
  });

  test("an empty layout has one empty column", () => {
    assert.deepEqual(arrangeColumns(layout([], { num_columns: 0 }), new Map()), [
      { index: 0, tabs: [], visibleId: null },
    ]);
  });

  test("a column the count leaves out is still shown", () => {
    const columns = arrangeColumns(layout([context("a", 2, 0)], { num_columns: 1 }), new Map());
    assert.equal(columns.length, 3);
    assert.equal(columns[2].visibleId, "a");
  });

  test("a column shows the tab the user picked", () => {
    const columns = arrangeColumns(
      layout([context("a", 0, 0), context("b", 0, 1)], { current_by_column: { "0": "a" } }),
      new Map([[0, "b"]]),
    );
    assert.equal(columns[0].visibleId, "b");
  });

  test("a picked tab that has closed gives way to the server's current tab", () => {
    const columns = arrangeColumns(
      layout([context("a", 0, 0), context("b", 0, 1)], { current_by_column: { "0": "b" } }),
      new Map([[0, "gone"]]),
    );
    assert.equal(columns[0].visibleId, "b");
  });

  test("without a current tab a column shows the focused tab, then its first", () => {
    const contexts = [context("a", 0, 0), context("b", 0, 1), context("c", 1, 0)];
    const columns = arrangeColumns(layout(contexts, { num_columns: 2, focused_id: "b" }), new Map());
    assert.deepEqual(
      columns.map((column) => column.visibleId),
      ["b", "c"],
    );
  });
});

describe("contextsToShow", () => {
  test("the first layout brings nothing forward", () => {
    assert.deepEqual(contextsToShow(null, layout([context("a", 0, 0)], { focused_id: "a" })), []);
  });

  test("a newly opened context is brought forward", () => {
    const before = layout([context("a", 0, 0)]);
    const after = layout([context("a", 0, 0), context("b", 0, 1)]);
    assert.deepEqual(
      contextsToShow(before, after).map((tab) => tab.context_id),
      ["b"],
    );
  });

  test("a newly focused context is brought forward", () => {
    const contexts = [context("a", 0, 0), context("b", 0, 1)];
    const shown = contextsToShow(layout(contexts, { focused_id: "a" }), layout(contexts, { focused_id: "b" }));
    assert.deepEqual(
      shown.map((tab) => tab.context_id),
      ["b"],
    );
  });

  test("a context that stays focused is not brought forward again", () => {
    const contexts = [context("a", 0, 0), context("b", 0, 1)];
    assert.deepEqual(contextsToShow(layout(contexts, { focused_id: "a" }), layout(contexts, { focused_id: "a" })), []);
  });
});
