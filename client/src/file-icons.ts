import { BY_BASENAME, BY_EXTENSION, BY_FILENAME } from "./file-icon-data.ts";

/**
 * The icon a row in a file tree is drawn with, and the colour of its accent, null for the theme's own.
 *
 * A document's icon is a page with a band of its accent's colour, and the
 * band's label says what kind of document it is.
 */
export interface FileIconChoice {
  icon: string;
  accent: string | null;
  label?: string;
}

/** The icon a page with a labelled band is drawn with. */
export const BADGE_ICON = "badge";

/**
 * The documents, data, pictures, sounds and archives drawn as a labelled page: each one's label and colour.
 *
 * These are the kinds of file a user opens to read rather than to program, and
 * whose kind is told apart at a glance by the band's colour as much as its label.
 */
const BADGES: Record<string, [label: string, colour: string]> = {
  ".pdf": ["PDF", "#e5484d"],
  ".doc": ["DOC", "#2f6fed"],
  ".docx": ["DOC", "#2f6fed"],
  ".odt": ["DOC", "#2f6fed"],
  ".rtf": ["RTF", "#2f6fed"],
  ".xls": ["XLS", "#1f9d55"],
  ".xlsx": ["XLS", "#1f9d55"],
  ".xlsm": ["XLS", "#1f9d55"],
  ".ods": ["XLS", "#1f9d55"],
  ".csv": ["CSV", "#12a594"],
  ".tsv": ["TSV", "#12a594"],
  ".ppt": ["PPT", "#e8590c"],
  ".pptx": ["PPT", "#e8590c"],
  ".odp": ["PPT", "#e8590c"],
  ".key": ["KEY", "#e8590c"],
  ".md": ["MD", "#4c6ef5"],
  ".markdown": ["MD", "#4c6ef5"],
  ".mdx": ["MDX", "#4c6ef5"],
  ".txt": ["TXT", "#6b7280"],
  ".log": ["LOG", "#6b7280"],
  ".epub": ["BOOK", "#9c36b5"],
  ".json": ["{ }", "#d29922"],
  ".jsonl": ["{ }", "#d29922"],
  ".yaml": ["YML", "#a855f7"],
  ".yml": ["YML", "#a855f7"],
  ".toml": ["TOML", "#9c6644"],
  ".xml": ["XML", "#0ea5e9"],
  ".sql": ["SQL", "#336791"],
  ".png": ["PNG", "#8b5cf6"],
  ".jpg": ["JPG", "#8b5cf6"],
  ".jpeg": ["JPG", "#8b5cf6"],
  ".gif": ["GIF", "#8b5cf6"],
  ".webp": ["IMG", "#8b5cf6"],
  ".bmp": ["IMG", "#8b5cf6"],
  ".ico": ["ICO", "#8b5cf6"],
  ".svg": ["SVG", "#f59e0b"],
  ".mp3": ["MP3", "#db2777"],
  ".wav": ["WAV", "#db2777"],
  ".flac": ["FLAC", "#db2777"],
  ".ogg": ["OGG", "#db2777"],
  ".m4a": ["M4A", "#db2777"],
  ".mp4": ["MP4", "#c2255c"],
  ".mov": ["MOV", "#c2255c"],
  ".webm": ["VID", "#c2255c"],
  ".zip": ["ZIP", "#a16207"],
  ".tar": ["TAR", "#a16207"],
  ".gz": ["GZ", "#a16207"],
  ".tgz": ["TGZ", "#a16207"],
  ".7z": ["7Z", "#a16207"],
  ".rar": ["RAR", "#a16207"],
};

/**
 * Split a name at its last extension, as Python's os.path.splitext does: a name's leading dots start no extension.
 */
export function splitExtension(name: string): [string, string] {
  const dot = name.lastIndexOf(".");
  const leading = name.length - name.replace(/^\.+/, "").length;
  return dot < leading ? [name, ""] : [name.slice(0, dot), name.slice(dot)];
}

/**
 * Return the icon a file is drawn with, much as the Qt desktop chooses it.
 *
 * Its whole name is looked for first, then whether it is a document drawn as a
 * labelled page, then its name without its extension (README, LICENSE and the
 * like), then whether it holds tests, and then its extension; a file matching
 * none is a plain file.
 */
export function fileIconFor(name: string): FileIconChoice {
  const lower = name.toLowerCase();
  const [stem, extension] = splitExtension(lower);
  const named = BY_FILENAME[lower];
  if (named !== undefined) {
    return { icon: named[0], accent: named[1] };
  }

  const badge = BADGES[extension];
  if (badge !== undefined) {
    return { icon: BADGE_ICON, accent: badge[1], label: badge[0] };
  }

  const found = BY_BASENAME[stem];
  if (found !== undefined) {
    return { icon: found[0], accent: found[1] };
  }

  if (stem.endsWith(".test") || stem.endsWith(".spec") || extension === ".snap") {
    return { icon: "beaker", accent: "#8bc34a" };
  }

  const byExtension = BY_EXTENSION[extension];
  return byExtension === undefined ? { icon: "file", accent: null } : { icon: byExtension[0], accent: byExtension[1] };
}
