import { PART as CHROME } from "./parts/chrome.ts";
import { PART as CONTENT } from "./parts/content.ts";
import { PART as MAIN } from "./parts/main.ts";
import { PART as PANELS } from "./parts/panels.ts";
import { PART as SETTINGS } from "./parts/settings.ts";

/** Each area's translations, which the test checks have no English in common. */
export const PARTS: Record<string, Record<string, [french: string, arabic: string]>> = {
  chrome: CHROME,
  content: CONTENT,
  main: MAIN,
  panels: PANELS,
  settings: SETTINGS,
};

function language(index: 0 | 1): Record<string, string> {
  return Object.fromEntries(Object.values(PARTS).flatMap((part) => Object.entries(part).map(([english, both]) => [english, both[index]])));
}

/**
 * The window's text in French and in Arabic, keyed by the English.
 */
export const TRANSLATIONS: Record<"FR" | "AR", Record<string, string>> = {
  FR: language(0),
  AR: language(1),
};
