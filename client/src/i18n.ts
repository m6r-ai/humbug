import { TRANSLATIONS } from "./i18n/translations.ts";

/**
 * The languages Humbug is written in, as the user's settings name them.
 */
export type Language = "EN" | "FR" | "AR";

export const LANGUAGES: readonly Language[] = ["EN", "FR", "AR"];

/** Where the window keeps the language it was last drawn in, so it is drawn in it from the start. */
const LANGUAGE_KEY = "humbug.language";

/**
 * Return the language the window was last drawn in, which it starts in.
 */
function storedLanguage(): Language {
  const stored = typeof localStorage === "undefined" ? null : localStorage.getItem(LANGUAGE_KEY);
  return LANGUAGES.find((language) => language === stored) ?? "EN";
}

let current: Language = storedLanguage();

/** The language the window is drawn in. */
export function language(): Language {
  return current;
}

/**
 * Keep the language the user chose, for the window to start in; return whether it differs from the one drawn.
 */
export function chooseLanguage(chosen: Language): boolean {
  if (chosen === current) {
    return false;
  }

  if (typeof localStorage !== "undefined") {
    localStorage.setItem(LANGUAGE_KEY, chosen);
  }

  return true;
}

/** Whether a language is written from right to left. */
export function isRightToLeft(chosen: Language = current): boolean {
  return chosen === "AR";
}

/**
 * Return the English text in the window's language, with each `{name}` in it replaced by its value.
 *
 * The English text is the key, so the code reads as the window does in
 * English; text with no translation is shown in English.
 */
export function t(english: string, values: Record<string, string | number> = {}): string {
  const text = current === "EN" ? english : TRANSLATIONS[current][english] ?? english;
  return text.replace(/\{(\w+)\}/g, (whole, name: string) => (name in values ? String(values[name]) : whole));
}

/**
 * Return a count with its noun, in the window's language: "1 tab", "3 tabs".
 *
 * Arabic has forms for one, two, a few (3 to 10) and many, which the
 * translations give as "one|two|few|many".
 */
export function plural(count: number, one: string, many: string): string {
  const forms = t(`${one}|${many}`).split("|");
  if (forms.length === 4) {
    const [single, dual, few, rest] = forms;
    const form = count === 1 ? single : count === 2 ? dual : count % 100 >= 3 && count % 100 <= 10 ? few : rest;
    return form.replace("{count}", String(count));
  }

  return (count === 1 ? forms[0] : forms[1] ?? forms[0]).replace("{count}", String(count));
}
