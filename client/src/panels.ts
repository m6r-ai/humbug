import { t } from "./i18n.ts";
import type { JournalRow, VCSFile } from "./protocol.ts";

/**
 * The changed files in one folder, in the order git reported them.
 */
export interface FolderGroup {
  /** The folder, relative to the mindspace; "" for the mindspace itself. */
  folder: string;
  files: VCSFile[];
}

/**
 * Return the folder a mindspace-relative path is in, or "" for the mindspace itself.
 */
export function folderOf(path: string): string {
  const slash = path.lastIndexOf("/");
  return slash === -1 ? "" : path.slice(0, slash);
}

/**
 * Return the name at the end of a path.
 */
export function nameOf(path: string): string {
  return path.slice(path.lastIndexOf("/") + 1);
}

/**
 * Group changed files by their folder, each group where its first file was in git's order.
 */
export function groupByFolder(files: VCSFile[]): FolderGroup[] {
  const groups = new Map<string, FolderGroup>();
  for (const file of files) {
    const folder = folderOf(file.path);
    let group = groups.get(folder);
    if (group === undefined) {
      group = { folder, files: [] };
      groups.set(folder, group);
    }

    group.files.push(file);
  }

  return [...groups.values()];
}

/**
 * Journal entries under a heading.
 */
export interface JournalBucket {
  heading: string;
  entries: JournalRow[];
}

function sameDay(a: Date, b: Date): boolean {
  return a.getFullYear() === b.getFullYear() && a.getMonth() === b.getMonth() && a.getDate() === b.getDate();
}

/**
 * Put journal entries, newest first, under "Today" and "Earlier", by the day they were made where the user is.
 */
export function journalBuckets(entries: JournalRow[], now: Date): JournalBucket[] {
  const today = entries.filter((entry) => sameDay(new Date(entry.timestamp), now));
  const earlier = entries.filter((entry) => !sameDay(new Date(entry.timestamp), now));
  return [
    { heading: t("Today"), entries: today },
    { heading: t("Earlier"), entries: earlier },
  ].filter((bucket) => bucket.entries.length > 0);
}

/**
 * Say who made a recorded change.
 */
export function actorLabel(actor: string): string {
  if (actor === "human") {
    return t("You");
  }

  if (actor === "ai") {
    return t("AI");
  }

  return t("Detected");
}

/**
 * Numbers the searches the window asks for, so the results of a search since replaced can be ignored.
 */
export class SearchRequests {
  private latest = 0;

  /** Return the number for a new search, which replaces any earlier one. */
  next(): number {
    this.latest += 1;
    return this.latest;
  }

  /** Return whether a search is the latest asked for. */
  isCurrent(requestId: number): boolean {
    return requestId === this.latest;
  }
}

/**
 * Say how long ago something was deleted, as the Trash panel shows it, or give the time as sent if it cannot be read.
 */
export function deletedAgo(deletedAt: string, now: Date): string {
  const deleted = new Date(deletedAt);
  if (Number.isNaN(deleted.getTime())) {
    return deletedAt;
  }

  const minutes = Math.floor((now.getTime() - deleted.getTime()) / 60000);
  if (minutes < 1) {
    return t("Just now");
  }

  if (minutes < 60) {
    return t("{minutes}m ago", { minutes });
  }

  const hours = Math.floor(minutes / 60);
  return hours < 24 ? t("{hours}h ago", { hours }) : t("{days}d ago", { days: Math.floor(hours / 24) });
}
