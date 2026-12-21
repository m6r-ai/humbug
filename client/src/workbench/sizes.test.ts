import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { COLUMN_MIN, SIDEBAR_MAX, SIDEBAR_MIN, clampSidebar, dragBoundary, sharesFor } from "./sizes.ts";

describe("clampSidebar", () => {
  test("keeps the sidebar within its limits", () => {
    assert.equal(clampSidebar(10, 1600), SIDEBAR_MIN);
    assert.equal(clampSidebar(5000, 1600), SIDEBAR_MAX);
    assert.equal(clampSidebar(300.4, 1600), 300);
  });

  test("leaves the columns room in a narrow window", () => {
    assert.equal(clampSidebar(600, 700), 700 - COLUMN_MIN - 48);
  });
});

describe("dragBoundary", () => {
  test("moves width between the two columns beside the boundary only", () => {
    const shares = dragBoundary([1, 1, 1], 0, 100, 1500);
    assert.deepEqual(
      shares.map((share) => Math.round(share * 500)),
      [600, 400, 500],
    );
  });

  test("never makes a column narrower than the narrowest a column can be", () => {
    const shares = dragBoundary([1, 1], 0, -1000, 1000);
    assert.equal(Math.round(shares[0] * 500), COLUMN_MIN);
    assert.equal(Math.round(shares[1] * 500), 1000 - COLUMN_MIN);
  });

  test("leaves the shares alone for a boundary that is not between two columns", () => {
    assert.deepEqual(dragBoundary([1, 2], 1, 50, 900), [1, 2]);
  });
});

describe("sharesFor", () => {
  test("keeps the shares for the same columns and shares equally when their number changes", () => {
    assert.deepEqual(sharesFor([2, 1], 2), [2, 1]);
    assert.deepEqual(sharesFor([2, 1], 3), [1, 1, 1]);
  });
});
