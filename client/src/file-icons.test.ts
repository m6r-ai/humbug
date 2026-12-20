import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { FILE_ICON_SHAPES } from "./file-icon-data.ts";
import { fileIconFor, splitExtension } from "./file-icons.ts";

describe("splitExtension", () => {
  test("splits at the last dot", () => {
    assert.deepEqual(splitExtension("a.test.ts"), ["a.test", ".ts"]);
    assert.deepEqual(splitExtension("archive.tar.gz"), ["archive.tar", ".gz"]);
  });

  test("a name's leading dots start no extension", () => {
    assert.deepEqual(splitExtension(".gitignore"), [".gitignore", ""]);
    assert.deepEqual(splitExtension(".env.local"), [".env", ".local"]);
    assert.deepEqual(splitExtension("Makefile"), ["Makefile", ""]);
  });
});

describe("fileIconFor", () => {
  test("a source file is drawn with its language's own icon", () => {
    const icons = ["app.py", "main.ts", "index.js", "lib.rs"].map((name) => fileIconFor(name).icon);
    assert.deepEqual(icons, ["lang_python", "lang_ts", "lang_js", "lang_rust"]);
  });

  test("a file of a known kind other than a language is drawn in that kind's colour", () => {
    assert.deepEqual(fileIconFor("photo.png").accent?.startsWith("#"), true);
  });

  test("a whole name is matched before an extension, ignoring case", () => {
    assert.equal(fileIconFor("package-lock.json").icon, "lock");
    assert.equal(fileIconFor("Package-Lock.JSON").icon, "lock");
    assert.equal(fileIconFor(".gitignore").icon, "git");
  });

  test("a name without its extension is matched next, so README.md is a book", () => {
    assert.equal(fileIconFor("README.md").icon, "book");
    assert.equal(fileIconFor("LICENSE").icon, "certificate");
  });

  test("a test file is a beaker, whatever its language", () => {
    assert.deepEqual(fileIconFor("parser.test.ts"), { icon: "beaker", accent: "#8bc34a" });
    assert.equal(fileIconFor("view.spec.js").icon, "beaker");
  });

  test("a file of no known kind is a plain file in the theme's accent", () => {
    assert.deepEqual(fileIconFor("notes.unknownext"), { icon: "file", accent: null });
  });

  test("every icon a file can be given is in the pack", () => {
    for (const name of ["a.py", "a.ts", "a.md", "README", "x.zip", "x.png", "x.mp3", "x.ipynb"]) {
      assert.ok(FILE_ICON_SHAPES[fileIconFor(name).icon] !== undefined, name);
    }
  });
});
