import type { CodeSpan, EditorHighlightMessage } from "./protocol.ts";

/**
 * Apply the colours Humbug sent to the colours an editor holds, returning the new colours.
 */
export function applyHighlight(held: CodeSpan[][], message: EditorHighlightMessage): CodeSpan[][] {
  const before = message.reset ? [] : held;
  return [...before.slice(0, message.start), ...message.lines, ...before.slice(message.start + message.removed)];
}

/**
 * Return the runs of a line in its colours: each piece of the line's text and the style it is drawn in.
 *
 * Colours that do not cover exactly the line's characters were made for other
 * text, such as the line before the user typed in it, and give null: the line
 * is drawn plain until Humbug sends colours that fit.
 */
export function colourLine(line: string, spans: CodeSpan[] | undefined): [string, number][] | null {
  if (spans === undefined) {
    return null;
  }

  const characters = Array.from(line);
  let total = 0;
  for (const [length] of spans) {
    total += length;
  }

  if (total !== characters.length) {
    return null;
  }

  const runs: [string, number][] = [];
  let position = 0;
  for (const [length, style] of spans) {
    runs.push([characters.slice(position, position + length).join(""), style]);
    position += length;
  }

  return runs;
}
