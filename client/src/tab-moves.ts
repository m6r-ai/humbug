/**
 * The ways a tab can be moved: to the column before, the column after, or a new column after the last.
 */
export interface TabMoves {
  left: number | null;
  right: number | null;
  newColumn: number | null;
}

/** The most columns Humbug arranges tabs in. */
export const MAX_COLUMNS = 6;

/**
 * Return where a tab in a column can be moved.
 *
 * A tab alone in the last column has nowhere new to go: the column it
 * leaves would be removed, and it would be back where it started.
 */
export function tabMoves(column: number, columnCount: number, tabsInColumn: number): TabMoves {
  const lastAlone = column === columnCount - 1 && tabsInColumn === 1;
  return {
    left: column > 0 ? column - 1 : null,
    right: column < columnCount - 1 ? column + 1 : null,
    newColumn: columnCount < MAX_COLUMNS && !lastAlone ? columnCount : null,
  };
}

/**
 * Return the View menu's arrangements that can be done to a tab, by the name Humbug knows each by.
 *
 * A column with one tab cannot be split, nor split past the most columns;
 * a column merges or swaps only with a neighbour; and a tab moves within its
 * column only if it is not already where it would go.
 */
export function arrangements(column: number, columnCount: number, position: number, tabsInColumn: number): Set<string> {
  const can = new Set<string>();
  if (tabsInColumn > 1 && columnCount < MAX_COLUMNS) {
    can.add("split_left").add("split_right");
  }

  if (column > 0) {
    can.add("merge_left").add("swap_left");
  }

  if (column < columnCount - 1) {
    can.add("merge_right").add("swap_right");
  }

  if (position > 0) {
    can.add("move_left").add("move_start");
  }

  if (position < tabsInColumn - 1) {
    can.add("move_right").add("move_end");
  }

  return can;
}
