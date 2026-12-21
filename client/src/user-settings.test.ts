import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { keyToSend, linesToList } from "./user-settings.ts";

describe("linesToList", () => {
  test("each non-blank line is an entry, trimmed", () => {
    assert.deepEqual(linesToList(" ~/.ssh/**\n\n  ~/work/** \n"), ["~/.ssh/**", "~/work/**"]);
  });
});

describe("keyToSend", () => {
  test("nothing typed keeps the key, clearing sends an empty key, and a typed key is sent", () => {
    assert.equal(keyToSend("  ", false), null);
    assert.equal(keyToSend("new", true), "");
    assert.equal(keyToSend(" sk-1 ", false), "sk-1");
  });
});
