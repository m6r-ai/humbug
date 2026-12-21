import assert from "node:assert/strict";
import { describe, test } from "node:test";

import type { TerminalMessage, TerminalSpan } from "./protocol.ts";
import { HIDDEN, INVERSE, applyFrame, spanColours, splitAtColumn } from "./terminal-model.ts";

function frame(fields: Partial<TerminalMessage>): TerminalMessage {
  return {
    type: "terminal",
    context_id: "t",
    reset: false,
    trim: 0,
    total: 0,
    rows: 2,
    cols: 10,
    cursor: [0, 0, true],
    reverse: false,
    title: "",
    lines: [],
    ...fields,
  };
}

function line(text: string): TerminalSpan[] {
  return [[text, 0, null, null]];
}

describe("applyFrame", () => {
  test("a reset replaces every line", () => {
    const lines = [line("old")];
    assert.equal(applyFrame(lines, frame({ reset: true, total: 2, lines: [[0, line("a")], [1, line("b")]] })), "all");
    assert.deepEqual(lines, [line("a"), line("b")]);
  });

  test("a trim drops lines from the front before the changes are applied", () => {
    const lines = [line("1"), line("2"), line("3")];
    const changed = applyFrame(lines, frame({ trim: 1, total: 3, lines: [[2, line("4")]] }));
    assert.deepEqual(lines, [line("2"), line("3"), line("4")]);
    assert.deepEqual(changed, new Set([2]));
  });

  test("new lines are added empty until they are given", () => {
    const lines = [line("1")];
    applyFrame(lines, frame({ total: 3, lines: [[2, line("3")]] }));
    assert.deepEqual(lines, [line("1"), [], line("3")]);
  });
});

describe("splitAtColumn", () => {
  test("the character at the column becomes a run of its own", () => {
    const result = splitAtColumn([["abc", 1, null, null], ["de", 0, 5, null]], 3);
    assert.deepEqual(result.spans, [["abc", 1, null, null], ["d", 0, 5, null], ["e", 0, 5, null]]);
    assert.equal(result.index, 1);
  });

  test("a column inside a run splits it in three", () => {
    const result = splitAtColumn(line("abcd"), 1);
    assert.deepEqual(result.spans, [["a", 0, null, null], ["b", 0, null, null], ["cd", 0, null, null]]);
    assert.equal(result.index, 1);
  });

  test("a column past the text is padded with spaces", () => {
    const result = splitAtColumn(line("ab"), 4);
    assert.deepEqual(result.spans, [["ab", 0, null, null], ["  ", 0, null, null], [" ", 0, null, null]]);
    assert.equal(result.index, 2);
  });

  test("columns count characters, not UTF-16 units", () => {
    const result = splitAtColumn(line("😀x"), 1);
    assert.deepEqual(result.spans[result.index], ["x", 0, null, null]);
  });
});

describe("spanColours", () => {
  test("default colours are left to the terminal", () => {
    assert.deepEqual(spanColours(["a", 0, null, null], false), { color: null, background: null });
    assert.deepEqual(spanColours(["a", 0, 0xff0000, 0x00ff00], false), { color: "#ff0000", background: "#00ff00" });
  });

  test("inverse video swaps the colours, using the defaults where there are none", () => {
    assert.deepEqual(spanColours(["a", INVERSE, 0xff0000, null], false), {
      color: "var(--terminal-background)",
      background: "#ff0000",
    });
  });

  test("a reversed screen swaps the colours, and undoes inverse video", () => {
    assert.deepEqual(spanColours(["a", 0, null, null], true), {
      color: "var(--terminal-background)",
      background: "var(--terminal-text)",
    });
    assert.deepEqual(spanColours(["a", INVERSE, null, null], true), { color: null, background: null });
  });

  test("hidden text is drawn in its background colour", () => {
    assert.equal(spanColours(["a", HIDDEN, 0xff0000, 0x000001], false).color, "#000001");
  });
});
