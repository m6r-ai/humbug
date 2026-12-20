/**
 * How a find matches: by case, as a whole word, or as a regular expression.
 */
export interface FindOptions {
  caseSensitive: boolean;
  wholeWord: boolean;
  regexp: boolean;
}

/**
 * The matches of a find in a text, as [start, end) offsets in UTF-16 units, or why the query cannot be searched for.
 */
export interface FindResult {
  matches: [number, number][];
  problem: string | null;
}

/** The most matches a find reports, so a find for a single letter in a long text stays quick. */
export const MAX_MATCHES = 10000;

function escape(text: string): string {
  return text.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
}

/**
 * Find a query in a text, in order.
 *
 * A regular expression that can match nothing would match everywhere, so it
 * is reported as a problem rather than searched for.
 */
export function findMatches(text: string, query: string, options: FindOptions): FindResult {
  if (query === "") {
    return { matches: [], problem: null };
  }

  let source = options.regexp ? query : escape(query);
  if (options.wholeWord) {
    source = `\\b(?:${source})\\b`;
  }

  let pattern: RegExp;
  try {
    pattern = new RegExp(source, options.caseSensitive ? "gu" : "giu");
  } catch (error) {
    return { matches: [], problem: `Not a regular expression: ${(error as Error).message}` };
  }

  if (pattern.test("")) {
    return { matches: [], problem: "This would match nothing at every position" };
  }

  pattern.lastIndex = 0;
  const matches: [number, number][] = [];
  for (const found of text.matchAll(pattern)) {
    const start = found.index ?? 0;
    matches.push([start, start + found[0].length]);
    if (matches.length === MAX_MATCHES) {
      break;
    }
  }

  return { matches, problem: null };
}

/**
 * Return the match to go to from a position: the first starting at or after it, or the last ending before it going back, wrapping round.
 */
export function matchFrom(matches: [number, number][], position: number, backward: boolean): number {
  if (matches.length === 0) {
    return -1;
  }

  if (backward) {
    for (let index = matches.length - 1; index >= 0; index--) {
      if (matches[index][1] <= position) {
        return index;
      }
    }

    return matches.length - 1;
  }

  const index = matches.findIndex(([start]) => start >= position);
  return index === -1 ? 0 : index;
}

/**
 * Return a text with every match replaced, as the text it was found in replaced them.
 */
export function replaceMatches(text: string, matches: [number, number][], replacement: string): string {
  let result = "";
  let position = 0;
  for (const [start, end] of matches) {
    result += text.slice(position, start) + replacement;
    position = end;
  }

  return result + text.slice(position);
}

/**
 * A run of a line's text: its colour style (null for plain), and how it is marked by a find (null for not at all).
 */
export type MarkedRun = [text: string, style: number | null, mark: "match" | "current" | null];

/**
 * Split a line's coloured runs where finds' matches begin and end, marking the parts they cover.
 *
 * Marks are [start, end, kind] in the line's UTF-16 offsets.
 */
export function markRuns(runs: [string, number | null][], marks: [number, number, "match" | "current"][]): MarkedRun[] {
  const result: MarkedRun[] = [];
  let offset = 0;
  for (const [text, style] of runs) {
    const end = offset + text.length;
    const cuts = new Set<number>([offset, end]);
    for (const [start, stop] of marks) {
      for (const cut of [start, stop]) {
        if (cut > offset && cut < end) {
          cuts.add(cut);
        }
      }
    }

    const sorted = [...cuts].sort((a, b) => a - b);
    for (let index = 0; index + 1 < sorted.length; index++) {
      const [from, to] = [sorted[index], sorted[index + 1]];
      const covering = marks.find(([start, stop]) => start <= from && stop >= to);
      result.push([text.slice(from - offset, to - offset), style, covering === undefined ? null : covering[2]]);
    }

    offset = end;
  }

  return result;
}
