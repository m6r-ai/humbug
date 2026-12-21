import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { resolveTheme } from "./theme.ts";

describe("resolveTheme", () => {
  test("a light or dark theme is drawn as it says, whatever the system does", () => {
    assert.equal(resolveTheme("light", false), "light");
    assert.equal(resolveTheme("dark", true), "dark");
  });

  test("the system theme follows the system", () => {
    assert.equal(resolveTheme("system", true), "light");
    assert.equal(resolveTheme("system", false), "dark");
  });
});
