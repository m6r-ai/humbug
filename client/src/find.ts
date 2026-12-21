import { t } from "./i18n.ts";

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
    return { matches: [], problem: t("Not a regular expression: {error}", { error: (error as Error).message }) };
  }

  if (pattern.test("")) {
    return { matches: [], problem: t("This would match nothing at every position") };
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
