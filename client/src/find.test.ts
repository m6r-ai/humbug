import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { MAX_MATCHES, findMatches, markRuns, matchFrom, replaceMatches } from "./find.ts";

const plain = { caseSensitive: false, wholeWord: false, regexp: false };

describe("findMatches", () => {
  test("finds a query ignoring case, with its characters taken literally", () => {
    assert.deepEqual(findMatches("A.b a.B axb", "a.b", plain).matches, [[0, 3], [4, 7]]);
  });

  test("matches by case, as a whole word, or as a regular expression when asked", () => {
    assert.deepEqual(findMatches("Cat cat", "cat", { ...plain, caseSensitive: true }).matches, [[4, 7]]);
    assert.deepEqual(findMatches("cats cat", "cat", { ...plain, wholeWord: true }).matches, [[5, 8]]);
    assert.deepEqual(findMatches("a1 b22", "\\d+", { ...plain, regexp: true }).matches, [[1, 2], [4, 6]]);
  });

  test("offsets count UTF-16 units, as a textarea's do", () => {
    assert.deepEqual(findMatches("😀 x", "x", plain).matches, [[3, 4]]);
  });

  test("an empty query finds nothing, and a bad or empty-matching expression is explained", () => {
    assert.deepEqual(findMatches("abc", "", plain), { matches: [], problem: null });
    assert.match(findMatches("abc", "(", { ...plain, regexp: true }).problem ?? "", /Not a regular expression/);
    assert.match(findMatches("abc", "x*", { ...plain, regexp: true }).problem ?? "", /match nothing/);
  });

  test("stops at the most matches it reports", () => {
    assert.equal(findMatches("a".repeat(MAX_MATCHES + 5), "a", plain).matches.length, MAX_MATCHES);
  });
});

describe("matchFrom", () => {
  const matches: [number, number][] = [[0, 2], [5, 7], [10, 12]];

  test("goes forward to the first match at or after a position, wrapping to the first", () => {
    assert.equal(matchFrom(matches, 3, false), 1);
    assert.equal(matchFrom(matches, 5, false), 1);
    assert.equal(matchFrom(matches, 11, false), 0);
  });

  test("goes back to the last match ending before a position, wrapping to the last", () => {
    assert.equal(matchFrom(matches, 9, true), 1);
    assert.equal(matchFrom(matches, 1, true), 2);
    assert.equal(matchFrom([], 0, true), -1);
  });
});

describe("replaceMatches", () => {
  test("replaces every match, taking the replacement literally", () => {
    assert.equal(replaceMatches("a-b-c", [[1, 2], [3, 4]], "$1"), "a$1b$1c");
  });
});

describe("markRuns", () => {
  test("splits coloured runs where matches begin and end", () => {
    assert.deepEqual(
      markRuns([["const x", 1], [" = 1", null]], [[6, 9, "current"]]),
      [["const ", 1, null], ["x", 1, "current"], [" =", null, "current"], [" 1", null, null]],
    );
  });

  test("a line with no matches is unchanged", () => {
    assert.deepEqual(markRuns([["abc", 2]], []), [["abc", 2, null]]);
  });
});
