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
