import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { isExternalLink, normalizeAnchor } from "./preview.ts";

describe("normalizeAnchor", () => {
  test("an anchor is lower-cased, with spaces as hyphens and punctuation dropped", () => {
    assert.equal(normalizeAnchor("Getting Started!"), "getting-started");
  });

  test("an anchor starting with a digit is prefixed as headings are", () => {
    assert.equal(normalizeAnchor("2 Setup"), "h-2-setup");
  });
});

describe("isExternalLink", () => {
  for (const url of ["https://example.com", "http://x", "mailto:a@b.c"]) {
    test(`${url} is external`, () => {
      assert.equal(isExternalLink(url), true);
    });
  }

  for (const url of ["other.md", "../a/b.md", "/abs/c.md", "file:///abs/d.md", "C:\\m\\e.md", "#heading"]) {
    test(`${url} is not external`, () => {
      assert.equal(isExternalLink(url), false);
    });
  }
});
