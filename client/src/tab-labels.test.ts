import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { tabHints } from "./tab-labels.ts";

const tab = (context_id: string, path: string, title = path.split("/").pop() ?? path) => ({ context_id, title, path });

describe("tabHints", () => {
  test("gives no hint to a tab whose title is its own", () => {
    assert.deepEqual(tabHints([tab("a", "/m/src/a.ts"), tab("b", "/m/src/b.ts")]), new Map());
  });

  test("tells tabs with the same title apart by their folders", () => {
    const hints = tabHints([tab("a", "/m/src/ui/index.ts"), tab("b", "/m/src/workbench/index.ts")]);
    assert.deepEqual(hints, new Map([["a", "ui"], ["b", "workbench"]]));
  });

  test("uses as many folders as it takes", () => {
    const hints = tabHints([tab("a", "/m/one/src/index.ts"), tab("b", "/m/two/src/index.ts")]);
    assert.deepEqual(hints, new Map([["a", "one/src"], ["b", "two/src"]]));
  });

  test("gives no hint to tabs of the same file, or without a path", () => {
    assert.deepEqual(tabHints([tab("a", "/m/a.ts"), tab("b", "/m/a.ts"), tab("c", "", "a.ts")]), new Map());
  });
});
