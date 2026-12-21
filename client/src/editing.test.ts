import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { changedRange, characterCount, lineCount, offsetAt, positionAt, textEdit } from "./editing.ts";

describe("characterCount", () => {
  test("characters outside the basic plane count once", () => {
    assert.equal(characterCount("a😀b"), 3);
    assert.equal(characterCount(""), 0);
  });
});

describe("textEdit", () => {
  test("the same text needs no edit", () => {
    assert.equal(textEdit("abc", "abc"), null);
  });

  test("typing is an insertion where the cursor was", () => {
    assert.deepEqual(textEdit("hello world", "hello, world"), { start: 5, end: 5, text: "," });
  });

  test("deleting is a replacement with nothing", () => {
    assert.deepEqual(textEdit("hello world", "hello"), { start: 5, end: 11, text: "" });
  });

  test("a replacement spans what changed", () => {
    assert.deepEqual(textEdit("one two three", "one 2 three"), { start: 4, end: 7, text: "2" });
  });

  test("repeated letters are not taken as both kept and changed", () => {
    assert.deepEqual(textEdit("aaa", "aa"), { start: 2, end: 3, text: "" });
  });

  test("positions count characters, not UTF-16 units", () => {
    assert.deepEqual(textEdit("😀a", "😀ba"), { start: 1, end: 1, text: "b" });
  });

  test("an edit never splits a character in two", () => {
    assert.deepEqual(textEdit("x😀", "x😁"), { start: 1, end: 2, text: "😁" });
  });
});

describe("positionAt and offsetAt", () => {
  const text = "ab\n😀c\nlast";

  test("a position is a 1-based line and a column counted in characters", () => {
    assert.deepEqual(positionAt(text, 0), { line: 1, column: 1 });
    assert.deepEqual(positionAt(text, 5), { line: 2, column: 2 });
    assert.deepEqual(positionAt(text, text.length), { line: 3, column: 5 });
  });

  test("a line and column are found in the text", () => {
    assert.equal(offsetAt(text, 2, 2), 5);
    assert.equal(offsetAt(text, 3, 1), 7);
  });

  test("a place past the end is the end of its line or of the text", () => {
    assert.equal(offsetAt(text, 1, 99), 2);
    assert.equal(offsetAt(text, 9, 1), text.length);
  });
});

describe("lineCount", () => {
  test("lines are counted as their numbers show them", () => {
    assert.equal(lineCount(""), 1);
    assert.equal(lineCount("a\nb"), 2);
    assert.equal(lineCount("a\n"), 2);
  });
});

describe("changedRange", () => {
  test("gives what differs between two texts in UTF-16 units", () => {
    assert.deepEqual(changedRange("hello world", "hello there world"), [6, 6, "there "]);
    assert.deepEqual(changedRange("abc", "abc"), [3, 3, ""]);
  });

  test("never splits a character made of two UTF-16 units", () => {
    assert.deepEqual(changedRange("a😀b", "a😃b"), [1, 3, "😃"]);
  });
});
