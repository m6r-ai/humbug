import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { MAX_COLUMNS, arrangements, tabDropPosition, tabMoves } from "./tab-moves.ts";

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

describe("arrangements", () => {
  test("a tab alone in the only column can be arranged no way", () => {
    assert.deepEqual([...arrangements(0, 1, 0, 1)], []);
  });

  test("a column of several tabs can be split, and a tab moved within it", () => {
    assert.deepEqual([...arrangements(0, 1, 1, 3)].sort(), ["move_end", "move_left", "move_right", "move_start", "split_left", "split_right"]);
  });

  test("a column merges and swaps only with the neighbours it has", () => {
    assert.deepEqual([...arrangements(0, 2, 0, 1)].sort(), ["merge_right", "swap_right"]);
    assert.deepEqual([...arrangements(1, 2, 0, 1)].sort(), ["merge_left", "swap_left"]);
  });

  test("no column is split past the most there can be", () => {
    assert.equal(arrangements(0, MAX_COLUMNS, 0, 2).has("split_left"), false);
  });
});

describe("tabDropPosition", () => {
  test("a tab dropped on another's first half goes before it, and on its second half after it", () => {
    assert.equal(tabDropPosition(2, 10, 100), 2);
    assert.equal(tabDropPosition(2, 49, 100), 2);
    assert.equal(tabDropPosition(2, 50, 100), 3);
    assert.equal(tabDropPosition(0, 90, 100), 1);
  });
});
