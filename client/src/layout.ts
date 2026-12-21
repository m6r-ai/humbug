import type { ContextSummary, LayoutMessage } from "./protocol.ts";

/**
 * One column of tabs, and the tab it shows.
 */
export interface Column {
  index: number;
  tabs: ContextSummary[];
  visibleId: string | null;
}

/**
 * Arrange a layout's contexts into columns, and choose the tab each column shows.
 *
 * A column shows the tab the user picked in it, while that tab is still there;
 * otherwise the tab the server says is current in it, then the focused tab, then its first tab.
 */
export function arrangeColumns(layout: LayoutMessage, picked: ReadonlyMap<number, string>): Column[] {
  const highestColumn = layout.contexts.reduce((highest, context) => Math.max(highest, context.column), -1);
  const count = Math.max(layout.num_columns, highestColumn + 1, 1);
  const columns: Column[] = [];
  for (let index = 0; index < count; index++) {
    const tabs = layout.contexts
      .filter((context) => context.column === index)
      .sort((a, b) => a.position - b.position);
    const ids = new Set(tabs.map((tab) => tab.context_id));
    const candidates = [picked.get(index), layout.current_by_column[String(index)], layout.focused_id ?? undefined];
    const visibleId = candidates.find((id) => id !== undefined && ids.has(id)) ?? tabs[0]?.context_id ?? null;
    columns.push({ index, tabs, visibleId });
  }

  return columns;
}

/**
 * Return the contexts a new layout brings forward in their columns.
 *
 * A context opened since the last layout is shown, as is one that has just been
 * focused, so a tab Humbug opens or switches to comes into view.  The first
 * layout brings nothing forward: it restores what was showing.
 */
export function contextsToShow(previous: LayoutMessage | null, next: LayoutMessage): ContextSummary[] {
  if (previous === null) {
    return [];
  }

  const known = new Set(previous.contexts.map((context) => context.context_id));
  return next.contexts.filter(
    (context) =>
      !known.has(context.context_id) ||
      (context.context_id === next.focused_id && next.focused_id !== previous.focused_id),
  );
}
