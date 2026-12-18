import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { firstChangeRow, rowForLine } from "./diff.ts";
import type { DiffRow } from "./protocol.ts";

const ROWS: DiffRow[] = [
  ["context", "a", "a", 1, 1],
  ["removed", "b", "", 2, null],
  ["added", "", "c", null, 2],
  ["context", "d", "d", 3, 3],
  ["context", "e", "e", 6, 6],
];

describe("rowForLine", () => {
  test("a line a row carries on its right side selects that row", () => {
    assert.equal(rowForLine(ROWS, 3), 3);
  });

  test("a line no row carries selects the nearest row before it", () => {
    assert.equal(rowForLine(ROWS, 5), 3);
  });

  test("a line past every row selects the last row with a right-side line", () => {
    assert.equal(rowForLine(ROWS, 100), 4);
  });

  test("a line before every row selects the first row", () => {
    assert.equal(rowForLine([["added", "", "x", null, 4]], 1), 0);
  });
});

describe("firstChangeRow", () => {
  test("the first row that is not unchanged is found", () => {
    assert.equal(firstChangeRow(ROWS), 1);
  });

  test("a diff with no changes starts at the top", () => {
    assert.equal(firstChangeRow([["context", "a", "a", 1, 1]]), 0);
  });
});
