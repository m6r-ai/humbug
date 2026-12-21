/**
 * An edit to a text: the characters from start to end are replaced by text.
 *
 * Positions count characters (Unicode code points), as Humbug's server does,
 * rather than the UTF-16 units JavaScript strings are indexed by.
 */
export interface TextEdit {
  start: number;
  end: number;
  text: string;
}

function isHighSurrogate(code: number): boolean {
  return code >= 0xd800 && code <= 0xdbff;
}

function isLowSurrogate(code: number): boolean {
  return code >= 0xdc00 && code <= 0xdfff;
}

/**
 * Return how many characters a string holds.
 */
export function characterCount(text: string): number {
  let count = 0;
  for (let index = 0; index < text.length; index++) {
    if (!isLowSurrogate(text.charCodeAt(index)) || index === 0 || !isHighSurrogate(text.charCodeAt(index - 1))) {
      count++;
    }
  }

  return count;
}

/**
 * Return the part of one text that differs from another, in UTF-16 units: its start and end in the first, and what replaces it.
 *
 * It spans from the first unit that differs to the last, and never starts or
 * ends between the two halves of a character.
 */
export function changedRange(before: string, after: string): [number, number, string] {
  const shorter = Math.min(before.length, after.length);
  let prefix = 0;
  while (prefix < shorter && before.charCodeAt(prefix) === after.charCodeAt(prefix)) {
    prefix++;
  }

  if (prefix > 0 && isHighSurrogate(before.charCodeAt(prefix - 1))) {
    prefix--;
  }

  let suffix = 0;
  while (
    suffix < shorter - prefix &&
    before.charCodeAt(before.length - 1 - suffix) === after.charCodeAt(after.length - 1 - suffix)
  ) {
    suffix++;
  }

  if (suffix > 0 && isLowSurrogate(before.charCodeAt(before.length - suffix))) {
    suffix--;
  }

  return [prefix, before.length - suffix, after.slice(prefix, after.length - suffix)];
}

/**
 * Return the single edit that turns one text into another, or null if they are the same.
 *
 * The edit spans from the first character that differs to the last, so a
 * change made by typing, deleting or pasting is sent as just what changed.
 */
export function textEdit(before: string, after: string): TextEdit | null {
  if (before === after) {
    return null;
  }

  const [startUnit, endUnit, text] = changedRange(before, after);
  const start = characterCount(before.slice(0, startUnit));
  return { start, end: start + characterCount(before.slice(startUnit, endUnit)), text };
}

/**
 * Return the 1-based line and column of a position in a text, given in UTF-16 units.
 *
 * The column counts characters, as Humbug's server does.
 */
export function positionAt(text: string, offset: number): { line: number; column: number } {
  const before = text.slice(0, offset);
  const lineStart = before.lastIndexOf("\n") + 1;
  let line = 1;
  for (let index = 0; index < lineStart; index++) {
    if (before.charCodeAt(index) === 10) {
      line++;
    }
  }

  return { line, column: characterCount(before.slice(lineStart)) + 1 };
}

/**
 * Return the position, in UTF-16 units, of a 1-based line and column in a text.
 *
 * A line or column past the end is taken as the end of the text or of the line.
 */
export function offsetAt(text: string, line: number, column: number): number {
  let lineStart = 0;
  for (let current = 1; current < line; current++) {
    const next = text.indexOf("\n", lineStart);
    if (next === -1) {
      return text.length;
    }

    lineStart = next + 1;
  }

  const lineEnd = text.indexOf("\n", lineStart) === -1 ? text.length : text.indexOf("\n", lineStart);
  let offset = lineStart;
  for (let characters = 1; characters < column && offset < lineEnd; characters++) {
    offset += isHighSurrogate(text.charCodeAt(offset)) ? 2 : 1;
  }

  return Math.min(offset, lineEnd);
}

/**
 * Return how many lines a text has, as its line numbers show them.
 */
export function lineCount(text: string): number {
  let count = 1;
  for (let index = 0; index < text.length; index++) {
    if (text.charCodeAt(index) === 10) {
      count++;
    }
  }

  return count;
}
