import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { FolderTree, childPath } from "./files.ts";
import type { FolderMessage } from "./protocol.ts";

function folder(path: string, entries: [string, boolean][], missing = false): FolderMessage {
  return { type: "folder", path, entries: entries.map(([name, is_dir]) => ({ name, is_dir })), missing };
}

describe("childPath", () => {
  test("an entry's path joins its folder's with a slash", () => {
    assert.equal(childPath("", "a.md"), "a.md");
    assert.equal(childPath("docs/x", "a.md"), "docs/x/a.md");
  });
});

describe("FolderTree", () => {
  test("the mindspace itself is always asked for", () => {
    assert.deepEqual(new FolderTree().openFolders(), [""]);
  });

  test("an open folder's entries are shown beneath it", () => {
    const tree = new FolderTree();
    tree.receive(folder("", [["docs", true], ["a.md", false]]));
    tree.toggle("docs");
    tree.receive(folder("docs", [["b.md", false]]));

    assert.deepEqual(tree.openFolders(), ["", "docs"]);
    assert.deepEqual(
      tree.rows().map((row) => [row.path, row.depth, row.expanded]),
      [["docs", 0, true], ["docs/b.md", 1, false], ["a.md", 0, false]],
    );
  });

  test("closing a folder closes the folders inside it", () => {
    const tree = new FolderTree();
    tree.toggle("docs");
    tree.toggle("docs/inner");
    tree.toggle("docs");

    assert.deepEqual(tree.openFolders(), [""]);
  });

  test("a folder that has gone is closed", () => {
    const tree = new FolderTree();
    tree.receive(folder("", [["docs", true]]));
    tree.toggle("docs");
    tree.receive(folder("docs", [], true));

    assert.deepEqual(tree.openFolders(), [""]);
    assert.deepEqual(tree.rows().map((row) => row.expanded), [false]);
  });
});
