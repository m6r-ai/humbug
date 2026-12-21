import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { COLOUR_SECTIONS, ROLE_COLOURS } from "./palette-data.ts";
import { TOKEN_ROLES, customAxis, isColour, lightnessOf, roleColour, tokenColours, withColour, withPreset, withoutRoles } from "./palette.ts";

describe("the window's colours for a theme", () => {
  test("the window's own themes give its tokens no colours of their own", () => {
    for (const theme of ["SYSTEM", "LIGHT", "DARK"]) {
      assert.deepEqual(tokenColours({ theme, custom: { TEXT_PRIMARY: { DARK: "#123456" } } }, "dark"), {});
    }
  });

  test("the colour-blind and ocean light themes are the Qt desktop's palettes", () => {
    const colourBlind = tokenColours({ theme: "COLOR_BLIND", custom: {} }, "dark");
    assert.equal(colourBlind["--hb-text"], ROLE_COLOURS.TEXT_PRIMARY[2]);
    assert.equal(colourBlind["--syntax-0"], ROLE_COLOURS.SYNTAX_ERROR[2]);
    const ocean = tokenColours({ theme: "OCEAN_LIGHT", custom: {} }, "light");
    assert.equal(ocean["--hb-bg-canvas"], ROLE_COLOURS.BACKGROUND_PRIMARY[3]);
  });

  test("the custom theme gives only the colours the user chose, for the mode shown", () => {
    const palette = { theme: "CUSTOM", custom: { BRAND_PRIMARY: { DARK: "#111111", LIGHT: "#eeeeee" } } };
    assert.deepEqual(tokenColours(palette, "dark"), { "--hb-brand": "#111111", "--hb-focus-ring": "#111111" });
    assert.deepEqual(tokenColours(palette, "light"), { "--hb-brand": "#eeeeee", "--hb-focus-ring": "#eeeeee" });
  });

  test("every role a token is drawn from has a colour in each palette", () => {
    for (const [, role] of TOKEN_ROLES) {
      assert.equal(ROLE_COLOURS[role]?.length, 4, role);
    }
  });

  test("every colour the picker offers has a colour in each palette", () => {
    for (const [, , rows] of COLOUR_SECTIONS) {
      for (const [, role] of rows) {
        assert.ok(ROLE_COLOURS[role]?.every(isColour), role);
      }
    }
  });
});

describe("which way the custom theme draws", () => {
  test("colours for one mode only draw in that mode", () => {
    assert.equal(customAxis({ A: { LIGHT: "#ffffff" } }), "light");
    assert.equal(customAxis({ A: { DARK: "#000000" } }), "dark");
  });

  test("colours for both modes, or none, follow the system", () => {
    assert.equal(customAxis({ A: { LIGHT: "#ffffff" }, B: { DARK: "#000000" } }), "system");
    assert.equal(customAxis({}), "system");
  });
});

describe("changing the custom colours", () => {
  test("a role's colour is the user's, or else the Qt desktop's", () => {
    assert.equal(roleColour({ TEXT_PRIMARY: { DARK: "#123456" } }, "TEXT_PRIMARY", "DARK"), "#123456");
    assert.equal(roleColour({ TEXT_PRIMARY: { DARK: "#123456" } }, "TEXT_PRIMARY", "LIGHT"), ROLE_COLOURS.TEXT_PRIMARY[1]);
  });

  test("a colour is changed for one mode, leaving the other", () => {
    const custom = { TEXT_PRIMARY: { LIGHT: "#000000" } };
    assert.deepEqual(withColour(custom, "TEXT_PRIMARY", "DARK", "#ffffff"), { TEXT_PRIMARY: { LIGHT: "#000000", DARK: "#ffffff" } });
    assert.deepEqual(custom, { TEXT_PRIMARY: { LIGHT: "#000000" } });
  });

  test("resetting a section forgets its roles in both modes", () => {
    assert.deepEqual(withoutRoles({ A: { DARK: "#000000" }, B: { LIGHT: "#ffffff" } }, ["A"]), { B: { LIGHT: "#ffffff" } });
  });

  test("a preset replaces the colours of the roles it names and keeps the rest", () => {
    const custom = { A: { DARK: "#000000", LIGHT: "#111111" }, B: { DARK: "#222222" } };
    assert.deepEqual(withPreset(custom, { A: { DARK: "#333333" } }), { A: { DARK: "#333333" }, B: { DARK: "#222222" } });
  });

  test("only #rrggbb colours are kept", () => {
    assert.ok(isColour("#a0B1c2"));
    assert.ok(!isColour("red"));
    assert.ok(!isColour("#abc"));
  });
});

describe("the lightness of a theme", () => {
  test("each theme is drawn as Humbug draws it", () => {
    assert.equal(lightnessOf("OCEAN_LIGHT", {}), "light");
    assert.equal(lightnessOf("COLOR_BLIND", {}), "dark");
    assert.equal(lightnessOf("SYSTEM", {}), "system");
    assert.equal(lightnessOf("CUSTOM", { A: { LIGHT: "#ffffff" } }), "light");
  });
});
