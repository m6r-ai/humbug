import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { FolderTree, breadcrumbs, canMove, childPath, dropFolder } from "./files.ts";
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

describe("breadcrumbs", () => {
  test("run from the mindspace, by its name, through each folder to the file", () => {
    assert.deepEqual(breadcrumbs("src/ui/app.ts", "humbug"), [
      { name: "humbug", path: "" },
      { name: "src", path: "src" },
      { name: "ui", path: "src/ui" },
      { name: "app.ts", path: "src/ui/app.ts" },
    ]);
    assert.deepEqual(breadcrumbs("README.md", "m"), [{ name: "m", path: "" }, { name: "README.md", path: "README.md" }]);
  });
});

describe("moving by dragging", () => {
  test("a row dropped on a folder goes into it, and on a file into the file's folder", () => {
    assert.equal(dropFolder({ path: "docs", isDir: true }), "docs");
    assert.equal(dropFolder({ path: "docs/a.md", isDir: false }), "docs");
    assert.equal(dropFolder({ path: "a.md", isDir: false }), "");
  });

  test("a file or folder moves anywhere but into itself, a folder in it, or where it already is", () => {
    assert.equal(canMove("a.md", "docs"), true);
    assert.equal(canMove("docs/a.md", ""), true);
    assert.equal(canMove("docs", "archive/old"), true);
    assert.equal(canMove("docs", "docs"), false);
    assert.equal(canMove("docs", "docs/inner"), false);
    assert.equal(canMove("docs/a.md", "docs"), false);
    assert.equal(canMove("", "docs"), false);
  });

  test("a folder whose name starts like another's can be moved into that other folder", () => {
    assert.equal(canMove("doc", "docs"), true);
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
