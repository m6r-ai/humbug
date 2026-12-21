/** The narrowest and widest the sidebar can be dragged to, in pixels. */
export const SIDEBAR_MIN = 170;
export const SIDEBAR_MAX = 640;
export const SIDEBAR_DEFAULT = 260;

/** The narrowest a column can be dragged to, in pixels. */
export const COLUMN_MIN = 220;

/**
 * Return the sidebar's width after a drag, kept within its limits and leaving the columns room.
 */
export function clampSidebar(width: number, windowWidth: number): number {
  const most = Math.max(SIDEBAR_MIN, Math.min(SIDEBAR_MAX, windowWidth - COLUMN_MIN - 48));
  return Math.round(Math.min(most, Math.max(SIDEBAR_MIN, width)));
}

/**
 * Return the columns' shares of the width after the boundary to the right of one of them is dragged.
 *
 * Only the two columns beside the boundary change, and neither is made
 * narrower than the narrowest a column can be; the shares still add up to
 * what they did, so the other columns keep their widths.
 */
export function dragBoundary(shares: number[], boundary: number, deltaPx: number, totalPx: number): number[] {
  const sum = shares.reduce((total, share) => total + share, 0);
  if (boundary < 0 || boundary >= shares.length - 1 || totalPx <= 0 || sum <= 0) {
    return shares;
  }

  const pxPerShare = totalPx / sum;
  const left = shares[boundary] * pxPerShare;
  const right = shares[boundary + 1] * pxPerShare;
  const pair = left + right;
  const least = Math.min(COLUMN_MIN, pair / 2);
  const newLeft = Math.min(pair - least, Math.max(least, left + deltaPx));
  const next = [...shares];
  next[boundary] = newLeft / pxPerShare;
  next[boundary + 1] = (pair - newLeft) / pxPerShare;
  return next;
}

/**
 * Return the columns' shares for a number of columns, keeping those already set and sharing equally otherwise.
 */
export function sharesFor(shares: number[], count: number): number[] {
  if (shares.length === count) {
    return shares;
  }

  return Array.from({ length: count }, () => 1);
}
