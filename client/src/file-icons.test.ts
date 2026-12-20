import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { FILE_ICON_SHAPES } from "./file-icon-data.ts";
import { BADGE_ICON, fileIconFor, splitExtension } from "./file-icons.ts";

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

  test("a document is a page labelled with its kind, in its kind's colour", () => {
    assert.deepEqual(fileIconFor("Report.PDF"), { icon: BADGE_ICON, accent: "#e5484d", label: "PDF" });
    assert.equal(fileIconFor("letter.docx").label, "DOC");
    assert.equal(fileIconFor("budget.xlsx").label, "XLS");
    assert.equal(fileIconFor("slides.pptx").label, "PPT");
    assert.equal(fileIconFor("README.md").label, "MD");
  });

  test("the kinds of document are told apart by colour, and the same kind keeps one colour", () => {
    const colour = (name: string): string | null => fileIconFor(name).accent;
    assert.equal(colour("a.doc"), colour("a.docx"));
    assert.equal(colour("a.xls"), colour("a.xlsx"));
    assert.equal(new Set(["a.pdf", "a.docx", "a.xlsx", "a.pptx", "a.md"].map(colour)).size, 5);
  });

  test("a name without its extension is matched after the documents, so LICENSE is a certificate", () => {
    assert.equal(fileIconFor("LICENSE").icon, "certificate");
    assert.equal(fileIconFor("README").icon, "book");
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
      const { icon } = fileIconFor(name);
      assert.ok(icon === BADGE_ICON || FILE_ICON_SHAPES[icon] !== undefined, name);
    }
  });
});
