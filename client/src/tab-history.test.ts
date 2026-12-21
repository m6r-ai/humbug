import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { TabHistory } from "./tab-history.ts";

const OPEN = new Set(["a", "b", "c"]);

/** Focus each tab in turn, as layouts would report. */
function visited(...ids: string[]): TabHistory {
  const history = new TabHistory();
  for (const id of ids) {
    history.update(id, OPEN);
  }

  return history;
}

describe("TabHistory", () => {
  test("goes back and forward through the tabs focused", () => {
    const history = visited("a", "b", "c");
    assert.equal(history.canGoForward(), false);
    assert.equal(history.back(), "b");
    history.update("b", OPEN);
    assert.equal(history.back(), "a");
    history.update("a", OPEN);
    assert.equal(history.canGoBack(), false);
    assert.equal(history.forward(), "b");
    history.update("b", OPEN);
    assert.equal(history.canGoForward(), true);
  });

  test("a new focus after going back drops what was ahead", () => {
    const history = visited("a", "b", "c");
    history.back();
    history.update("b", OPEN);
    history.update("a", OPEN);
    assert.equal(history.canGoForward(), false);
    assert.equal(history.back(), "b");
  });

  test("the same tab focused again is not a new step", () => {
    const history = visited("a", "a", "b", "b");
    assert.equal(history.back(), "a");
    history.update("a", OPEN);
    assert.equal(history.canGoBack(), false);
  });

  test("a tab that closes leaves the history", () => {
    const history = visited("a", "b", "c");
    history.update("c", new Set(["a", "c"]));
    assert.equal(history.back(), "a");
  });

  test("a closed tab between two visits of another does not leave it twice in a row", () => {
    const history = visited("a", "b", "a", "c");
    history.update("c", new Set(["a", "c"]));
    assert.equal(history.back(), "a");
    history.update("a", new Set(["a", "c"]));
    assert.equal(history.canGoBack(), false);
  });

  test("keeps only as many steps as its limit", () => {
    const history = new TabHistory(2);
    for (const id of ["a", "b", "c"]) {
      history.update(id, OPEN);
    }

    assert.equal(history.back(), "b");
    history.update("b", OPEN);
    assert.equal(history.canGoBack(), false);
  });

  test("a focus other than the one asked for is a new step", () => {
    const history = visited("a", "b", "c");
    history.back();
    history.update("a", OPEN);
    assert.equal(history.canGoForward(), false);
    assert.equal(history.back(), "c");
  });
});
