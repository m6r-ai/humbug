import type { WindowTheme } from "./protocol.ts";

/**
 * Return whether the window draws light or dark: as the theme says, or as the system does.
 */
export function resolveTheme(theme: WindowTheme, systemIsLight: boolean): "light" | "dark" {
  if (theme === "system") {
    return systemIsLight ? "light" : "dark";
  }

  return theme;
}
