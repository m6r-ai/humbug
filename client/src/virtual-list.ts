/**
 * Which items of a list to draw: the first and the one after the last, and the space the items before and after them take.
 */
export interface VisibleRange {
  first: number;
  end: number;
  before: number;
  after: number;
}

/**
 * Return the items to draw for a view of a list, with as much again above and below as the view is tall.
 *
 * Items are given by their heights; a hidden item has a height of 0 and is
 * never drawn.  The extra above and below means a scroll of up to a view's
 * height finds its items already drawn.
 */
export function visibleRange(heights: number[], scrollTop: number, viewHeight: number): VisibleRange {
  const top = Math.max(0, scrollTop - viewHeight);
  const bottom = scrollTop + viewHeight * 2;
  let first = heights.length;
  let end = heights.length;
  let position = 0;
  let before = 0;
  for (let index = 0; index < heights.length; index++) {
    const next = position + heights[index];
    if (first === heights.length && next > top && heights[index] > 0) {
      first = index;
      before = position;
    }

    if (first !== heights.length && position >= bottom) {
      end = index;
      break;
    }

    position = next;
  }

  if (first === heights.length) {
    // The view is past every item, as it is when a list has shrunk: draw from the last.
    first = lastShown(heights);
    before = heights.slice(0, first).reduce((sum, height) => sum + height, 0);
  }

  let total = position;
  for (let index = end; index < heights.length; index++) {
    total += heights[index];
  }

  const drawn = heights.slice(first, end).reduce((sum, height) => sum + height, 0);
  return { first, end, before, after: Math.max(0, total - before - drawn) };
}

/**
 * Return where an item starts: the heights of the items before it.
 */
export function offsetOf(heights: number[], index: number): number {
  let offset = 0;
  for (let each = 0; each < index && each < heights.length; each++) {
    offset += heights[each];
  }

  return offset;
}

function lastShown(heights: number[]): number {
  for (let index = heights.length - 1; index >= 0; index--) {
    if (heights[index] > 0) {
      return index;
    }
  }

  return heights.length;
}

/**
 * Return the item to step to from a scroll position: the first shown item starting below the top, or the last starting above it.
 *
 * An item of no height is not shown, and is passed over.
 */
export function stepTo(heights: number[], top: number, direction: 1 | -1): number | null {
  let offset = 0;
  let found: number | null = null;
  for (let index = 0; index < heights.length; index++) {
    if (heights[index] > 0) {
      if (direction === 1 && offset > top + 1) {
        return index;
      }

      if (direction === -1 && offset < top - 1) {
        found = index;
      }
    }

    offset += heights[index];
  }

  return found;
}
