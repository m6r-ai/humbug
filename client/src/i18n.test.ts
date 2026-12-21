import assert from "node:assert/strict";
import { readFileSync, readdirSync, statSync } from "node:fs";
import { join } from "node:path";
import { describe, test } from "node:test";
import { plural, t } from "./i18n.ts";
import { PARTS, TRANSLATIONS } from "./i18n/translations.ts";

const SOURCE = new URL(".", import.meta.url).pathname;

/** Every source file of the page, other than tests and the translations themselves. */
function sources(folder = SOURCE): string[] {
  return readdirSync(folder).flatMap((name) => {
    const path = join(folder, name);
    if (statSync(path).isDirectory()) {
      return name === "i18n" ? [] : sources(path);
    }

    return name.endsWith(".ts") && !name.endsWith(".test.ts") && !name.endsWith(".d.ts") ? [path] : [];
  });
}

const STRING = String.raw`"((?:[^"\\]|\\.)*)"`;

/** The English text the page translates: each t("…"), and each plural(n, "…", "…") as "one|many". */
function keys(): Set<string> {
  const found = new Set<string>();
  for (const path of sources()) {
    const text = readFileSync(path, "utf8");
    for (const match of text.matchAll(new RegExp(String.raw`\bt\(\s*` + STRING, "g"))) {
      found.add(JSON.parse(`"${match[1]}"`));
    }

    for (const match of text.matchAll(new RegExp(String.raw`\bplural\([^,]+,\s*` + STRING + String.raw`,\s*` + STRING, "g"))) {
      found.add(`${JSON.parse(`"${match[1]}"`)}|${JSON.parse(`"${match[2]}"`)}`);
    }
  }

  return found;
}

/** The names a text fills in, as "{name}". */
function holes(text: string): string[] {
  return [...new Set([...text.matchAll(/\{(\w+)\}/g)].map((match) => match[1]))].sort();
}

describe("the translations", () => {
  test("give every text the page shows in French and in Arabic", () => {
    const missing = [...keys()].filter((english) => !(english in TRANSLATIONS.FR) || !(english in TRANSLATIONS.AR));
    assert.deepEqual(missing, []);
  });

  test("hold no text the page does not show", () => {
    const used = keys();
    assert.deepEqual(Object.keys(TRANSLATIONS.FR).filter((english) => !used.has(english)), []);
  });

  test("say the same in every area that translates the same English", () => {
    const seen = new Map<string, [string, string, string]>();
    for (const [area, part] of Object.entries(PARTS)) {
      for (const [english, [french, arabic]] of Object.entries(part)) {
        const earlier = seen.get(english);
        if (earlier !== undefined) {
          assert.deepEqual([french, arabic], earlier.slice(1), `"${english}" differs between ${earlier[0]} and ${area}`);
        }

        seen.set(english, [area, french, arabic]);
      }
    }
  });

  test("fill in the same names as the English", () => {
    for (const [english, [french, arabic]] of Object.values(PARTS).flatMap((part) => Object.entries(part))) {
      assert.deepEqual(holes(french), holes(english), `French for "${english}"`);
      assert.deepEqual(holes(arabic), holes(english), `Arabic for "${english}"`);
    }
  });

  test("give a count's two English forms one or two French forms, and two or four Arabic", () => {
    for (const [english, [french, arabic]] of Object.values(PARTS).flatMap((part) => Object.entries(part))) {
      if (!english.includes("|")) {
        continue;
      }

      assert.ok([1, 2].includes(french.split("|").length), `French for "${english}"`);
      assert.ok([2, 4].includes(arabic.split("|").length), `Arabic for "${english}"`);
    }
  });
});

describe("t", () => {
  test("fills in the names it is given, in English with no language chosen", () => {
    assert.equal(t("Delete {name}?", { name: "a.txt" }), "Delete a.txt?");
    assert.equal(t("Left {name} alone", {}), "Left {name} alone");
  });

  test("counts in English", () => {
    assert.equal(plural(1, "{count} tab", "{count} tabs"), "1 tab");
    assert.equal(plural(3, "{count} tab", "{count} tabs"), "3 tabs");
  });
});
