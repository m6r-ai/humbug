import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { normalizeAnchor } from "./preview.ts";

describe("normalizeAnchor", () => {
  test("an anchor is lower-cased, with spaces as hyphens and punctuation dropped", () => {
    assert.equal(normalizeAnchor("Getting Started!"), "getting-started");
  });

  test("an anchor starting with a digit is prefixed as headings are", () => {
    assert.equal(normalizeAnchor("2 Setup"), "h-2-setup");
  });
});
