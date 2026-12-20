import { ROLE_COLOURS } from "./palette-data.ts";

/** Colours the user has chosen: by Qt colour role, then by mode ("LIGHT" or "DARK"), a `#rrggbb` colour. */
export type CustomColours = Record<string, Record<string, string>>;

/** The colours the window draws in: the user's theme, and their own colours for the custom theme. */
export interface WindowPalette {
  /** The theme, as Humbug names it: SYSTEM, LIGHT, DARK, COLOR_BLIND, OCEAN_LIGHT or CUSTOM. */
  theme: string;
  custom: CustomColours;
}

/**
 * The Qt colour role each of the window's colour tokens is drawn from when a theme gives it a colour.
 *
 * A token missing here keeps the window's own colour in every theme.
 */
export const TOKEN_ROLES: [string, string][] = [
  ["--hb-brand", "BRAND_PRIMARY"],
  ["--hb-focus-ring", "BRAND_PRIMARY"],
  ["--hb-file-folder", "MINDSPACE_FOLDER"],
  ["--hb-file-folder-root", "MINDSPACE_FOLDER_BREADCRUMB"],
  ["--hb-file-accent", "BUTTON_BACKGROUND_HOVER"],
  ["--hb-bg-canvas", "BACKGROUND_PRIMARY"],
  ["--hb-bg-sunken", "BACKGROUND_TERTIARY"],
  ["--hb-bg-surface", "MESSAGE_BACKGROUND"],
  ["--hb-bg-raised", "BACKGROUND_DIALOG"],
  ["--hb-bg-overlay", "MENU_BACKGROUND"],
  ["--hb-bg-chrome", "TAB_BAR_BACKGROUND"],
  ["--hb-bg-rail", "MINDSPACE_TOOL_RAIL_BACKGROUND"],
  ["--hb-bg-hover", "BACKGROUND_TERTIARY_HOVER"],
  ["--hb-bg-pressed", "BACKGROUND_TERTIARY_PRESSED"],
  ["--hb-bg-selected", "TEXT_SELECTED"],
  ["--hb-bg-input", "EDIT_BOX_BACKGROUND"],
  ["--hb-bg-user-message", "MESSAGE_USER_BACKGROUND"],
  ["--hb-bg-sidebar", "MINDSPACE_BACKGROUND"],
  ["--hb-bg-tabbar", "STATUS_BAR_BACKGROUND"],
  ["--hb-bg-tab-active", "TAB_BACKGROUND_ACTIVE"],
  ["--hb-border", "MESSAGE_BORDER"],
  ["--hb-border-strong", "MENU_BORDER"],
  ["--hb-border-input", "EDIT_BOX_BORDER"],
  ["--hb-text", "TEXT_PRIMARY"],
  ["--hb-text-strong", "TEXT_BRIGHT"],
  ["--hb-text-muted", "TEXT_INACTIVE"],
  ["--hb-text-subtle", "TEXT_DISABLED"],
  ["--hb-text-heading", "TEXT_HEADING"],
  ["--hb-text-link", "TEXT_LINK"],
  ["--hb-text-on-accent", "TEXT_RECOMMENDED"],
  ["--hb-text-ephemeral", "TEXT_EPHEMERAL"],
  ["--hb-accent", "BUTTON_BACKGROUND_RECOMMENDED"],
  ["--hb-accent-hover", "BUTTON_BACKGROUND_RECOMMENDED_HOVER"],
  ["--hb-accent-pressed", "BUTTON_BACKGROUND_RECOMMENDED_PRESSED"],
  ["--hb-danger", "BUTTON_BACKGROUND_DESTRUCTIVE"],
  ["--hb-danger-hover", "BUTTON_BACKGROUND_DESTRUCTIVE_HOVER"],
  ["--hb-danger-text", "TEXT_ERROR"],
  ["--hb-success", "TEXT_SUCCESS"],
  ["--hb-warning", "MESSAGE_WARNING"],
  ["--hb-ai", "MESSAGE_AI"],
  ["--hb-tab-active-border", "TAB_BORDER_ACTIVE"],
  ["--hb-found", "TEXT_FOUND_DIM"],
  ["--hb-found-current", "TEXT_FOUND"],
  ["--hb-vcs-modified", "VCS_MODIFIED"],
  ["--hb-vcs-added", "VCS_ADDED"],
  ["--hb-vcs-deleted", "VCS_DELETED"],
  ["--hb-vcs-renamed", "VCS_RENAMED"],
  ["--hb-switch-on", "SWITCH_TRACK_ON"],
  ["--syntax-0", "SYNTAX_ERROR"],
  ...Array.from({ length: 21 }, (_, index): [string, string] => [`--syntax-${index + 1}`, `SYNTAX_${String(index + 1).padStart(2, "0")}`]),
];

/** The roles the window draws with, so a colour chosen for one of them shows here as well as in the Qt desktop. */
export const WINDOW_ROLES = new Set(TOKEN_ROLES.map(([, role]) => role));

const PALETTE_INDEX = { DARK: 0, LIGHT: 1, COLOR_BLIND: 2, OCEAN_LIGHT: 3 } as const;

/**
 * Return whether the custom theme draws light, dark, or as the system does, as the Qt desktop decides it.
 *
 * Colours chosen for one mode only say which; colours for both, or none,
 * follow the system.
 */
export function customAxis(custom: CustomColours): "light" | "dark" | "system" {
  const modes = new Set(Object.values(custom).flatMap((byMode) => Object.keys(byMode)));
  if (modes.has("LIGHT") && !modes.has("DARK")) {
    return "light";
  }

  if (modes.has("DARK") && !modes.has("LIGHT")) {
    return "dark";
  }

  return "system";
}

/**
 * Return the colours a palette gives the window's tokens, over the window's own light or dark colours.
 *
 * The colour-blind and ocean light themes are the Qt desktop's fixed
 * palettes; the custom theme is the user's colours for the mode shown.  Any
 * other theme is the window's own colours, so gives none.
 */
export function tokenColours(palette: WindowPalette, shown: "light" | "dark"): Record<string, string> {
  const colours: Record<string, string> = {};
  for (const [token, role] of TOKEN_ROLES) {
    let colour: string | undefined;
    if (palette.theme === "COLOR_BLIND" || palette.theme === "OCEAN_LIGHT") {
      colour = ROLE_COLOURS[role]?.[PALETTE_INDEX[palette.theme]];
    } else if (palette.theme === "CUSTOM") {
      colour = palette.custom[role]?.[shown.toUpperCase()];
    }

    if (colour !== undefined) {
      colours[token] = colour;
    }
  }

  return colours;
}

/** Return the colour a role is drawn in for a mode: the user's own, or else the Qt desktop's. */
export function roleColour(custom: CustomColours, role: string, mode: "LIGHT" | "DARK"): string {
  return custom[role]?.[mode] ?? ROLE_COLOURS[role]?.[PALETTE_INDEX[mode]] ?? "#000000";
}

/** Return the colours with one role's colour for one mode changed. */
export function withColour(custom: CustomColours, role: string, mode: "LIGHT" | "DARK", colour: string): CustomColours {
  return { ...custom, [role]: { ...custom[role], [mode]: colour } };
}

/** Return the colours with those chosen for some roles removed, in both modes. */
export function withoutRoles(custom: CustomColours, roles: string[]): CustomColours {
  return Object.fromEntries(Object.entries(custom).filter(([role]) => !roles.includes(role)));
}

/** Return the colours with a preset's laid over them: each role the preset names takes the preset's colours. */
export function withPreset(custom: CustomColours, preset: CustomColours): CustomColours {
  return { ...custom, ...structuredClone(preset) };
}

/** Whether a colour is one the user's settings can hold: `#rrggbb`. */
export function isColour(value: string): boolean {
  return /^#[0-9a-fA-F]{6}$/.test(value);
}

/**
 * Return whether a theme draws light, dark or as the system does, as Humbug decides it for the window.
 *
 * The colour picker draws the window in the colours chosen before they are
 * saved, so it decides here what Humbug will decide once they are.
 */
export function lightnessOf(theme: string, custom: CustomColours): "light" | "dark" | "system" {
  if (theme === "LIGHT" || theme === "OCEAN_LIGHT") {
    return "light";
  }

  if (theme === "DARK" || theme === "COLOR_BLIND") {
    return "dark";
  }

  return theme === "CUSTOM" ? customAxis(custom) : "system";
}
