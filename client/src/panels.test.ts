import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { SearchRequests, actorLabel, deletedAgo, folderOf, groupByFolder, journalBuckets, nameOf } from "./panels.ts";
import type { JournalRow } from "./protocol.ts";

function row(sequence: number, timestamp: string): JournalRow {
  return {
    sequence, path: "a", operation: "write", actor: "ai", timestamp, conversation: "", revertable: true, replaced: true, is_directory: false,
  };
}

describe("paths", () => {
  test("a path's folder and name are split at its last slash", () => {
    assert.deepEqual([folderOf("a/b/c.py"), nameOf("a/b/c.py")], ["a/b", "c.py"]);
    assert.deepEqual([folderOf("c.py"), nameOf("c.py")], ["", "c.py"]);
  });
});

describe("groupByFolder", () => {
  test("files are grouped by folder in the order each folder first appears", () => {
    const files = ["src/a.py", "b.md", "src/c.py"].map((path) => ({ status: "M", path, original_path: null }));
    assert.deepEqual(
      groupByFolder(files).map((group) => [group.folder, group.files.map((file) => file.path)]),
      [["src", ["src/a.py", "src/c.py"]], ["", ["b.md"]]],
    );
  });
});

describe("journalBuckets", () => {
  test("entries made today come under Today and older ones under Earlier, empty headings left out", () => {
    const now = new Date(2026, 5, 10, 15, 0);
    const today = row(2, new Date(2026, 5, 10, 9, 0).toISOString());
    const before = row(1, new Date(2026, 5, 9, 23, 0).toISOString());

    assert.deepEqual(
      journalBuckets([today, before], now).map((bucket) => [bucket.heading, bucket.entries.map((entry) => entry.sequence)]),
      [["Today", [2]], ["Earlier", [1]]],
    );
    assert.deepEqual(journalBuckets([before], now).map((bucket) => bucket.heading), ["Earlier"]);
  });
});

describe("actorLabel", () => {
  test("each actor is named as the user knows them", () => {
    assert.deepEqual(["human", "ai", "unattributed"].map(actorLabel), ["You", "AI", "Detected"]);
  });
});

describe("SearchRequests", () => {
  test("only the latest search is current", () => {
    const requests = new SearchRequests();
    const first = requests.next();
    const second = requests.next();

    assert.equal(requests.isCurrent(first), false);
    assert.equal(requests.isCurrent(second), true);
  });
});

describe("deletedAgo", () => {
  const now = new Date("2026-12-20T12:00:00Z");

  test("says how long ago in minutes, hours or days", () => {
    assert.equal(deletedAgo("2026-12-20T11:59:30+00:00", now), "Just now");
    assert.equal(deletedAgo("2026-12-20T11:15:00+00:00", now), "45m ago");
    assert.equal(deletedAgo("2026-12-20T07:00:00+00:00", now), "5h ago");
    assert.equal(deletedAgo("2026-12-17T12:00:00+00:00", now), "3d ago");
  });

  test("a time that cannot be read is shown as sent", () => {
    assert.equal(deletedAgo("yesterday", now), "yesterday");
  });
});
