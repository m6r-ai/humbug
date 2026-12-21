import type { TerminalMessage, TerminalSpan } from "./protocol.ts";

export const BOLD = 1;
export const ITALIC = 2;
export const UNDERLINE = 4;
export const STRIKE = 8;
export const HIDDEN = 16;
export const INVERSE = 64;
export const DIM = 128;

/**
 * Apply a frame to the lines a terminal holds, returning the indices of the lines to draw again.
 *
 * The lines are changed in place: trimmed from the front, made the frame's
 * length, and given the frame's changed lines.  A reset replaces them all.
 */
export function applyFrame(lines: TerminalSpan[][], frame: TerminalMessage): Set<number> | "all" {
  if (frame.reset) {
    lines.length = 0;
  } else if (frame.trim > 0) {
    lines.splice(0, frame.trim);
  }

  while (lines.length < frame.total) {
    lines.push([]);
  }

  lines.length = frame.total;
  const changed = new Set<number>();
  for (const [index, spans] of frame.lines) {
    lines[index] = spans;
    changed.add(index);
  }

  return frame.reset ? "all" : changed;
}

/**
 * Split a line's runs so the character at a column is a run of its own, returning that run's index.
 *
 * A column past the end of the line's text is padded with spaces, so the
 * cursor can sit beyond the last character.  Returns the new runs and the
 * index of the run holding the column.
 */
export function splitAtColumn(spans: TerminalSpan[], column: number): { spans: TerminalSpan[]; index: number } {
  const result: TerminalSpan[] = [];
  let start = 0;
  let index = -1;
  for (const span of spans) {
    const characters = Array.from(span[0]);
    const end = start + characters.length;
    if (index === -1 && column >= start && column < end) {
      const offset = column - start;
      if (offset > 0) {
        result.push([characters.slice(0, offset).join(""), span[1], span[2], span[3]]);
      }

      index = result.length;
      result.push([characters[offset], span[1], span[2], span[3]]);
      if (offset + 1 < characters.length) {
        result.push([characters.slice(offset + 1).join(""), span[1], span[2], span[3]]);
      }
    } else {
      result.push(span);
    }

    start = end;
  }

  if (index === -1) {
    if (column > start) {
      result.push([" ".repeat(column - start), 0, null, null]);
    }

    index = result.length;
    result.push([" ", 0, null, null]);
  }

  return { spans: result, index };
}

function rgb(colour: number): string {
  return `#${colour.toString(16).padStart(6, "0")}`;
}

/**
 * Return the colours a run is drawn in, as CSS values, or null where the terminal's default is used.
 *
 * Inverse video swaps foreground and background, as does the whole screen
 * being reversed; hidden text is drawn in its background colour.
 */
export function spanColours(span: TerminalSpan, reverse: boolean): { color: string | null; background: string | null } {
  let color = span[2] === null ? null : rgb(span[2]);
  let background = span[3] === null ? null : rgb(span[3]);
  if (Boolean(span[1] & INVERSE) !== reverse) {
    [color, background] = [background ?? "var(--terminal-background)", color ?? "var(--terminal-text)"];
  }

  if (span[1] & HIDDEN) {
    color = background ?? "var(--terminal-background)";
  }

  return { color, background };
}
