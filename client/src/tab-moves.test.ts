import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { tabMoves } from "./tab-moves.ts";

describe("tabMoves", () => {
  test("a tab can move to either neighbour and to a new column", () => {
    assert.deepEqual(tabMoves(1, 3, 2), { left: 0, right: 2, newColumn: 3 });
  });

  test("the first and last columns have one neighbour", () => {
    assert.deepEqual(tabMoves(0, 2, 1), { left: null, right: 1, newColumn: 2 });
    assert.deepEqual(tabMoves(1, 2, 2), { left: 0, right: null, newColumn: 2 });
  });

  test("a tab alone in the last column cannot make a new column", () => {
    assert.equal(tabMoves(1, 2, 1).newColumn, null);
    assert.equal(tabMoves(0, 1, 1).newColumn, null);
  });

  test("no new column is made when every column is in use", () => {
    assert.equal(tabMoves(2, 6, 3).newColumn, null);
  });
});
