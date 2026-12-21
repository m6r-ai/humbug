import assert from "node:assert/strict";
import { describe, test } from "node:test";

import { imageSource, lastAtOrBefore } from "./address.ts";

const SOCKET = "ws://127.0.0.1:5000/ws?token=abc";

describe("imageSource", () => {
  test("a file is fetched from the backend with the token", () => {
    const source = new URL(imageSource(SOCKET, "/m/img/a b.png")!);
    assert.equal(source.origin, "http://127.0.0.1:5000");
    assert.equal(source.pathname, "/image");
    assert.equal(source.searchParams.get("token"), "abc");
    assert.equal(source.searchParams.get("path"), "/m/img/a b.png");
  });

  test("a Windows path is a file, not an address", () => {
    assert.equal(new URL(imageSource(SOCKET, "C:\\m\\a.png")!).searchParams.get("path"), "C:\\m\\a.png");
  });

  test("an embedded image is used as it is", () => {
    assert.equal(imageSource(SOCKET, "data:image/png;base64,AAAA"), "data:image/png;base64,AAAA");
  });

  for (const url of ["https://example.com/a.png", "http://example.com/a.png", "javascript:alert(1)", "data:text/html,x"]) {
    test(`${url} is not loaded`, () => {
      assert.equal(imageSource(SOCKET, url), null);
    });
  }
});

describe("lastAtOrBefore", () => {
  test("the last value at or before the target is found", () => {
    assert.equal(lastAtOrBefore([0, 2, 2, 5], 3), 2);
  });

  test("an exact value is found", () => {
    assert.equal(lastAtOrBefore([0, 2, 5], 5), 2);
  });

  test("a target before every value finds nothing", () => {
    assert.equal(lastAtOrBefore([3, 4], 1), -1);
  });
});
