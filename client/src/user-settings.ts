import { t } from "./i18n.ts";

/**
 * What each theme is called.
 */
export const THEME_LABELS: Record<string, string> = {
  SYSTEM: t("Follow the system"),
  LIGHT: t("Light"),
  DARK: t("Dark"),
  OCEAN_LIGHT: t("Ocean Light"),
  COLOR_BLIND: t("Colour-blind"),
  CUSTOM: t("Custom"),
};

/** Each language Humbug has, in its own name, as the Qt desktop names it. */
export const LANGUAGE_NAMES: Record<string, string> = {
  EN: "English",
  FR: "Français",
  AR: "العربية",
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
