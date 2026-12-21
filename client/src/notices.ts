import type { ContextSummary } from "./protocol.ts";

/** Why the user is told about a conversation: its reply has finished, or a tool call waits for their approval. */
export type NoticeKind = "finished" | "approval";

/** A conversation the user is to be told about. */
export interface ActivityNotice {
  contextId: string;
  title: string;
  kind: NoticeKind;
}

/**
 * Return the conversations whose turn has just finished, or has just come to wait for an approval.
 *
 * A turn that ends while it waits for an approval is not a finished reply,
 * since the user stopped it, and a conversation first seen already busy is
 * not one that has changed.
 *
 * Args are the activity each conversation had in the layout before, by its
 * context, and the conversations now.
 */
export function activityNotices(before: ReadonlyMap<string, string>, contexts: ContextSummary[]): ActivityNotice[] {
  const notices: ActivityNotice[] = [];
  for (const context of contexts) {
    const was = before.get(context.context_id);
    if (was === undefined || context.context_type !== "conversation" || was === context.activity) {
      continue;
    }

    if (context.activity === "approval") {
      notices.push({ contextId: context.context_id, title: context.title, kind: "approval" });
    } else if (context.activity === "" && was === "responding") {
      notices.push({ contextId: context.context_id, title: context.title, kind: "finished" });
    }
  }

  return notices;
}

/** Return each conversation's activity, by its context, to compare the next layout with. */
export function activities(contexts: ContextSummary[]): Map<string, string> {
  return new Map(contexts.filter((context) => context.context_type === "conversation").map((context) => [context.context_id, context.activity]));
}
