import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { offsetOf, stepTo, visibleRange } from "./virtual-list.ts";

describe("visibleRange", () => {
  const heights = Array.from({ length: 100 }, () => 100);

  test("draws the view and as much again above and below, standing in for the rest with space", () => {
    const range = visibleRange(heights, 5000, 500);
    assert.deepEqual(range, { first: 45, end: 60, before: 4500, after: 4000 });
  });

  test("draws from the top at the start of the list", () => {
    assert.deepEqual(visibleRange(heights, 0, 500), { first: 0, end: 10, before: 0, after: 9000 });
  });

  test("draws to the end at the end of the list", () => {
    assert.deepEqual(visibleRange(heights, 9500, 500), { first: 90, end: 100, before: 9000, after: 0 });
  });

  test("never draws a hidden item at the edge of the range, and counts no space for it", () => {
    const withHidden = [100, 0, 0, 100, 100];
    const range = visibleRange(withHidden, 150, 10);
    assert.equal(range.first, 3);
    assert.equal(range.before, 100);
  });

  test("draws the last item when the view is past the end of a list that has shrunk", () => {
    assert.deepEqual(visibleRange([100, 100, 0], 5000, 500), { first: 1, end: 3, before: 100, after: 0 });
  });

  test("draws nothing for an empty list", () => {
    assert.deepEqual(visibleRange([], 0, 500), { first: 0, end: 0, before: 0, after: 0 });
  });
});

describe("offsetOf", () => {
  test("gives where an item starts", () => {
    assert.equal(offsetOf([10, 20, 30], 2), 30);
    assert.equal(offsetOf([10, 20, 30], 0), 0);
  });
});

describe("stepTo", () => {
  const heights = [100, 0, 50, 200, 80];

  test("the next item is the first shown one starting below the top", () => {
    assert.equal(stepTo(heights, 0, 1), 2);
    assert.equal(stepTo(heights, 100, 1), 3);
    assert.equal(stepTo(heights, 120, 1), 3);
  });

  test("the previous item is the last shown one starting above the top", () => {
    assert.equal(stepTo(heights, 150, -1), 2);
    assert.equal(stepTo(heights, 120, -1), 2);
    assert.equal(stepTo(heights, 100, -1), 0);
  });

  test("there is nothing to step to past either end", () => {
    assert.equal(stepTo(heights, 0, -1), null);
    assert.equal(stepTo(heights, 350, 1), null);
  });
});
