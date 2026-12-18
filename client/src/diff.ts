import type { DiffRow } from "./protocol.ts";

/**
 * Return the index of the row to show for a working-tree line.
 *
 * That is the row carrying the line on its right side or, when no row does (the
 * line sits in a removed block or past the diffed region), the nearest row before
 * it that carries a right-side line.  The first row is used when there is none.
 */
export function rowForLine(rows: readonly DiffRow[], line: number): number {
  let target = 0;
  for (let index = 0; index < rows.length; index++) {
    const rightLine = rows[index][4];
    if (rightLine === null) {
      continue;
    }

    if (rightLine > line) {
      break;
    }

    target = index;
  }

  return target;
}

/**
 * Return the index of the first row that is not unchanged, or 0 if every row is.
 */
export function firstChangeRow(rows: readonly DiffRow[]): number {
  const index = rows.findIndex((row) => row[0] !== "context");
  return index === -1 ? 0 : index;
}
