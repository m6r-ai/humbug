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
      [["", 0, true], ["docs", 1, true], ["docs/b.md", 2, false], ["a.md", 1, false]],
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
    assert.deepEqual(tree.rows().map((row) => row.expanded), [true, false]);
  });

  test("the mindspace is the first row, named as its folder is", () => {
    const tree = new FolderTree("project");
    tree.receive(folder("", [["a.md", false]]));

    assert.deepEqual(tree.rows()[0], { path: "", name: "project", depth: 0, isDir: true, expanded: true });
  });

  test("closing the mindspace hides its contents and keeps which folders were open", () => {
    const tree = new FolderTree("project");
    tree.receive(folder("", [["docs", true]]));
    tree.toggle("docs");
    tree.toggle("");

    assert.deepEqual(tree.rows().map((row) => row.path), [""]);
    assert.deepEqual(tree.openFolders(), ["", "docs"]);
    tree.toggle("");
    assert.deepEqual(tree.rows().map((row) => row.path), ["", "docs"]);
  });

  test("revealing a file opens the folders it is in", () => {
    const tree = new FolderTree();
    tree.toggle("");

    assert.equal(tree.reveal("src/util/strings.py"), true);
    assert.deepEqual(tree.openFolders(), ["", "src", "src/util"]);
    assert.equal(tree.rows()[0].expanded, true);
    assert.equal(tree.reveal("src/util/other.py"), false);
  });
});
