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

/**
 * Return an editor's colours as semantic tokens: five numbers for each run, as the editor component reads them.
 *
 * Each run gives the lines it moves down from the run before, its start
 * (counted from the run before on the same line, or from the line's start),
 * its length, its style and no modifiers.  Positions and lengths are in UTF-16
 * units, as the editor indexes text, though Humbug counts characters.  A line
 * whose colours were made for other text gets no runs, as colourLine draws it
 * plain.
 */
export function semanticTokens(lines: string[], colours: CodeSpan[][]): Uint32Array {
  const data: number[] = [];
  let lastLine = 0;
  let lastStart = 0;
  const count = Math.min(lines.length, colours.length);
  for (let index = 0; index < count; index++) {
    const runs = colourLine(lines[index], colours[index]);
    if (runs === null) {
      continue;
    }

    let start = 0;
    for (const [text, style] of runs) {
      if (text.length > 0) {
        const sameLine = index === lastLine && data.length > 0;
        data.push(index - lastLine, sameLine ? start - lastStart : start, text.length, style, 0);
        lastLine = index;
        lastStart = start;
      }

      start += text.length;
    }
  }

  return Uint32Array.from(data);
}
