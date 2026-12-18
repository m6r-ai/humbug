/**
 * What each theme is called, and how the window draws it, since it has only the default light and dark palettes.
 */
export const THEME_LABELS: Record<string, string> = {
  SYSTEM: "Follow the system",
  LIGHT: "Light",
  DARK: "Dark",
  OCEAN_LIGHT: "Ocean light (drawn light in this window)",
  COLOR_BLIND: "Colour-blind (drawn dark in this window)",
  CUSTOM: "Custom (follows the system in this window)",
};

/**
 * Return the entries of a list typed one per line, without blank lines.
 */
export function linesToList(text: string): string[] {
  return text
    .split("\n")
    .map((line) => line.trim())
    .filter((line) => line !== "");
}

/**
 * Return the API key to send: null to keep the one set, "" to clear it, or the new key typed.
 */
export function keyToSend(typed: string, clear: boolean): string | null {
  if (clear) {
    return "";
  }

  return typed.trim() === "" ? null : typed.trim();
}
