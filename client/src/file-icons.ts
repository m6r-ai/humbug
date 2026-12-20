import { BY_BASENAME, BY_EXTENSION, BY_FILENAME } from "./file-icon-data.ts";

/** The icon a row in a file tree is drawn with, and the colour of its accent, null for the theme's own. */
export interface FileIconChoice {
  icon: string;
  accent: string | null;
}

/**
 * Split a name at its last extension, as Python's os.path.splitext does: a name's leading dots start no extension.
 */
export function splitExtension(name: string): [string, string] {
  const dot = name.lastIndexOf(".");
  const leading = name.length - name.replace(/^\.+/, "").length;
  return dot < leading ? [name, ""] : [name.slice(0, dot), name.slice(dot)];
}

/**
 * Return the icon a file is drawn with, as the Qt desktop chooses it.
 *
 * Its whole name is looked for first, then its name without its extension
 * (README, LICENSE and the like), then whether it holds tests, and then its
 * extension; a file matching none is a plain file.
 */
export function fileIconFor(name: string): FileIconChoice {
  const lower = name.toLowerCase();
  const [stem, extension] = splitExtension(lower);
  const found = BY_FILENAME[lower] ?? BY_BASENAME[stem];
  if (found !== undefined) {
    return { icon: found[0], accent: found[1] };
  }

  if (stem.endsWith(".test") || stem.endsWith(".spec") || extension === ".snap") {
    return { icon: "beaker", accent: "#8bc34a" };
  }

  const byExtension = BY_EXTENSION[extension];
  return byExtension === undefined ? { icon: "file", accent: null } : { icon: byExtension[0], accent: byExtension[1] };
}
