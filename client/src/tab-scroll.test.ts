import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { tabScroll } from "./tab-scroll.ts";

describe("tabScroll", () => {
  test("tabs that fit need no arrows", () => {
    assert.deepEqual(tabScroll(0, 500, 400), { overflowing: false, back: false, forward: false });
    assert.deepEqual(tabScroll(0, 500, 501), { overflowing: false, back: false, forward: false });
  });

  test("at the start, the tabs can only go forward", () => {
    assert.deepEqual(tabScroll(0, 500, 900), { overflowing: true, back: false, forward: true });
  });

  test("in the middle, the tabs can go either way", () => {
    assert.deepEqual(tabScroll(200, 500, 900), { overflowing: true, back: true, forward: true });
  });

  test("at the end, the tabs can only go back, allowing for a pixel's rounding", () => {
    assert.deepEqual(tabScroll(400, 500, 900), { overflowing: true, back: true, forward: false });
    assert.deepEqual(tabScroll(399.5, 500, 900), { overflowing: true, back: true, forward: false });
  });
});
