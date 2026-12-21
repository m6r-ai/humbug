import type { ContextSummary } from "./protocol.ts";

/**
 * One open tab as the tab overview and the carousel show it.
 */
export interface TabCard {
  contextId: string;
  contextType: string;
  title: string;
  /** Where the tab's file is, relative to the mindspace, or its title if it has none. */
  where: string;
  modified: boolean;
  /** Whether it is the focused tab. */
  current: boolean;
}

/**
 * Return the open tabs, column by column and in each column in order, as the Qt desktop's overview lists them.
 */
export function tabCards(contexts: ContextSummary[], focusedId: string | null): TabCard[] {
  return [...contexts]
    .sort((a, b) => a.column - b.column || a.position - b.position)
    .map((context) => ({
      contextId: context.context_id,
      contextType: context.context_type,
      title: context.title,
      where: context.file || context.conversation || context.title,
      modified: context.is_modified,
      current: context.context_id === focusedId,
    }));
}

/**
 * Return the card a key moves the overview's selection to, in a grid of the given cards per row.
 *
 * Left and right, and Tab, move through every card and wrap around at the
 * ends; up and down move a row, staying put at the top and bottom.  Any other
 * key leaves the selection where it is.
 */
export function gridStep(index: number, key: string, count: number, perRow: number): number {
  if (count === 0) {
    return -1;
  }

  switch (key) {
    case "ArrowRight":
    case "Tab":
      return (index + 1) % count;

    case "ArrowLeft":
    case "ShiftTab":
      return (index - 1 + count) % count;

    case "ArrowDown":
      return index + perRow < count ? index + perRow : index;

    case "ArrowUp":
      return index - perRow >= 0 ? index - perRow : index;

    case "Home":
      return 0;

    case "End":
      return count - 1;

    default:
      return index;
  }
}

/**
 * Where a carousel card is drawn, from how far it is from the card in front.
 */
export interface CarouselPlace {
  /** How far across, in card widths, its centre is from the middle. */
  across: number;
  scale: number;
  /** How far it is turned away, in degrees. */
  turn: number;
  opacity: number;
  /** Which is drawn over which: the card in front over those beside it. */
  depth: number;
}

/** How many cards either side of the front one are drawn. */
export const CAROUSEL_REACH = 3;

/**
 * Return where a carousel card is drawn when it is `offset` cards from the front, which may be fractional while it moves.
 *
 * The card in front is whole and square on; the further a card is from it the
 * smaller, more turned away and fainter it is, and the closer it sits to its
 * neighbour, so the cards beside it read as a stack behind it.
 */
export function carouselPlace(offset: number): CarouselPlace {
  const distance = Math.min(Math.abs(offset), CAROUSEL_REACH + 1);
  const side = Math.sign(offset);
  const near = Math.min(distance, 1);
  return {
    across: side * (near * 0.74 + Math.max(distance - 1, 0) * 0.3),
    scale: 1 - near * 0.18 - Math.max(distance - 1, 0) * 0.08,
    // Adding 0 makes the front card's turn 0 rather than -0.
    turn: side * near * -24 + 0,
    opacity: distance > CAROUSEL_REACH ? 0 : 1 - Math.max(distance - 1, 0) * 0.25,
    depth: 100 - Math.round(distance * 10),
  };
}
