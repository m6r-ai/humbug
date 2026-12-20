/**
 * What a tab is named by: its title, and where its file is.
 */
export interface NamedTab {
  context_id: string;
  title: string;
  path: string;
}

/**
 * Return, for each tab whose title another open tab shares, the end of its folder's path that tells them apart.
 *
 * As few of the folders as tell the tabs apart are given, so two `index.ts`
 * tabs read `ui` and `workbench` rather than their whole paths.  A tab whose
 * title no other tab shares, or that has no path, has no hint.
 */
export function tabHints(tabs: NamedTab[]): Map<string, string> {
  const byTitle = new Map<string, NamedTab[]>();
  for (const tab of tabs) {
    if (tab.path !== "") {
      byTitle.set(tab.title, [...(byTitle.get(tab.title) ?? []), tab]);
    }
  }

  const hints = new Map<string, string>();
  for (const group of byTitle.values()) {
    const folders = group.map((tab) => tab.path.split(/[\\/]/).filter((part) => part !== "").slice(0, -1));
    if (new Set(folders.map((parts) => parts.join("/"))).size < 2) {
      continue;
    }

    const deepest = Math.max(...folders.map((parts) => parts.length));
    let depth = 1;
    const tail = (parts: string[]): string => parts.slice(-depth).join("/");
    while (depth < deepest && new Set(folders.map(tail)).size < new Set(folders.map((parts) => parts.join("/"))).size) {
      depth += 1;
    }

    group.forEach((tab, index) => hints.set(tab.context_id, tail(folders[index])));
  }

  return hints;
}
