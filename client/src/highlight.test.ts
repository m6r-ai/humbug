import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { applyHighlight, colourLine } from "./highlight.ts";
import type { EditorHighlightMessage } from "./protocol.ts";

function message(fields: Partial<EditorHighlightMessage>): EditorHighlightMessage {
  return { type: "editor_highlight", context_id: "e", reset: false, start: 0, removed: 0, lines: [], ...fields };
}

describe("applyHighlight", () => {
  test("lines are replaced from the start", () => {
    const held = applyHighlight([[[1, 1]], [[2, 2]], [[3, 3]]], message({ start: 1, removed: 1, lines: [[[4, 4]], [[5, 5]]] }));
    assert.deepEqual(held, [[[1, 1]], [[4, 4]], [[5, 5]], [[3, 3]]]);
  });

  test("a reset drops every colour held", () => {
    assert.deepEqual(applyHighlight([[[1, 1]]], message({ reset: true, lines: [[[2, 2]]] })), [[[2, 2]]]);
  });

  test("many lines can be applied at once", () => {
    const lines = Array.from({ length: 200000 }, () => [[1, 1]] as [number, number][]);
    assert.equal(applyHighlight([], message({ lines })).length, 200000);
  });
});

describe("colourLine", () => {
  test("a line is split into its coloured runs", () => {
    assert.deepEqual(colourLine("def f", [[3, 13], [2, 7]]), [["def", 13], [" f", 7]]);
  });

  test("runs count characters, not UTF-16 units", () => {
    assert.deepEqual(colourLine("😀ab", [[2, 1], [1, 2]]), [["😀a", 1], ["b", 2]]);
  });

  test("colours that do not fit the line are not used", () => {
    assert.equal(colourLine("def f2", [[3, 13], [2, 7]]), null);
    assert.equal(colourLine("x", undefined), null);
  });

  test("an empty line has no runs", () => {
    assert.deepEqual(colourLine("", []), []);
  });
});
