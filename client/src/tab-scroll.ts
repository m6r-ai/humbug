/**
 * Which ways a row of tabs can still be scrolled.
 */
export interface TabScroll {
  /** Whether the tabs are wider than the row, so the arrows are wanted at all. */
  overflowing: boolean;
  /** Whether there are tabs hidden before the first one shown. */
  back: boolean;
  /** Whether there are tabs hidden after the last one shown. */
  forward: boolean;
}

/**
 * Work out which ways a row of tabs can be scrolled, from how far along it is scrolled, how wide it is and how wide its tabs are.
 *
 * How far along is counted from the start of the line, whichever way the line
 * runs, and a pixel's rounding either way is not counted as more to see.
 */
export function tabScroll(along: number, width: number, contentWidth: number): TabScroll {
  const hidden = contentWidth - width;
  if (hidden <= 1) {
    return { overflowing: false, back: false, forward: false };
  }

  return { overflowing: true, back: along > 1, forward: along < hidden - 1 };
}
