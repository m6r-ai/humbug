/**
 * One open context, as the server describes it in a layout message.
 */
export interface ContextSummary {
  context_id: string;
  context_type: string;
  path: string;
  title: string;
  is_modified: boolean;
  is_ephemeral: boolean;
  read_only: boolean;
  column: number;
  position: number;
}

/**
 * The open contexts and how they are arranged into columns.
 */
export interface LayoutMessage {
  type: "layout";
  contexts: ContextSummary[];
  focused_id: string | null;
  num_columns: number;
  current_by_column: Record<string, string>;
}

/**
 * A request the server could not act on.
 */
export interface ErrorMessage {
  type: "error";
  message: string;
}

export type DiffRowType = "context" | "removed" | "added" | "changed";

/**
 * One row of a side-by-side diff: its type, the left and right text, and the
 * left and right line numbers (null on a side with no line).
 */
export type DiffRow = [DiffRowType, string, string, number | null, number | null];

/**
 * A diff's rows, or a message saying why it has none.
 */
export interface DiffMessage {
  type: "diff";
  context_id: string;
  rows: DiffRow[];
  message: string | null;
  initial_line: number | null;
}

/**
 * A request to bring a diff's working-tree line into view.
 */
export interface DiffScrollMessage {
  type: "diff_scroll";
  context_id: string;
  line: number;
}

/**
 * A node of parsed Markdown.  Every node has a kind and children; the other
 * fields belong to particular kinds, and line is the 0-based source line a
 * block starts on.
 */
export interface MarkdownNode {
  kind: string;
  children: MarkdownNode[];
  line?: number;
  text?: string;
  level?: number;
  anchor?: string;
  start?: number;
  url?: string;
  title?: string | null;
  alt?: string;
  language?: string;
  header?: boolean;
  align?: string;
}

/**
 * One block of a preview: parsed Markdown, or a file's text.  A source block
 * holds the previewed file's own lines.
 */
export type PreviewBlock =
  | { kind: "markdown"; tree: MarkdownNode; source: boolean }
  | { kind: "file"; text: string; source: boolean };

/**
 * A preview's content, or a message saying why it has none.
 */
export interface PreviewMessage {
  type: "preview";
  context_id: string;
  blocks: PreviewBlock[];
  message: string | null;
  initial_line: number | null;
}

/**
 * A request to bring a line of a preview's file into view.
 */
export interface PreviewScrollLineMessage {
  type: "preview_scroll_line";
  context_id: string;
  line: number;
}

/**
 * A request to bring a block of a preview into view.
 */
export interface PreviewScrollBlockMessage {
  type: "preview_scroll_block";
  context_id: string;
  block: number;
  viewport: "top" | "center" | "bottom";
}

export type MessageSource = "user" | "ai" | "reasoning" | "system" | "tool_call" | "tool_result" | "user_queued";

/**
 * One message of a conversation.  A message that is not shown, such as a
 * response that has no content yet, is kept in its place in case it becomes shown.
 */
export interface ConversationEntry {
  id: string;
  source: MessageSource;
  tree: MarkdownNode;
  shown: boolean;
  completed: boolean;
  model: string | null;
  user_name: string | null;
  error: boolean;
}

/**
 * A tool call waiting for the user to approve or reject it.
 */
export interface ToolApproval {
  message_id: string | null;
  tool: string;
  operation: string | null;
  reason: string;
  context: string | null;
  destructive: boolean;
  file_change: boolean;
}

/**
 * The state of a conversation's turn: whether one is in progress, and what it waits on the user for.
 */
export interface ConversationState {
  busy: boolean;
  approval: ToolApproval | null;
  wait: number | null;
}

/**
 * A whole conversation, sent when the window starts showing it.
 */
export interface ConversationMessage extends ConversationState {
  type: "conversation";
  context_id: string;
  messages: ConversationEntry[];
}

/**
 * A conversation message that has been added or has changed.
 */
export interface ConversationUpdateMessage {
  type: "conversation_message";
  context_id: string;
  message: ConversationEntry;
}

/**
 * A change in the state of a conversation's turn.
 */
export interface ConversationStateMessage extends ConversationState {
  type: "conversation_state";
  context_id: string;
}

/**
 * A request to bring a conversation message into view.
 */
export interface ConversationScrollMessage {
  type: "conversation_scroll";
  context_id: string;
  message_id: string;
}

export type ServerMessage =
  | LayoutMessage
  | ConversationMessage
  | ConversationUpdateMessage
  | ConversationStateMessage
  | ConversationScrollMessage
  | ErrorMessage
  | DiffMessage
  | DiffScrollMessage
  | PreviewMessage
  | PreviewScrollLineMessage
  | PreviewScrollBlockMessage;

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value);
}

function isContextSummary(value: unknown): value is ContextSummary {
  return (
    isRecord(value) &&
    typeof value.context_id === "string" &&
    typeof value.context_type === "string" &&
    typeof value.path === "string" &&
    typeof value.title === "string" &&
    typeof value.is_modified === "boolean" &&
    typeof value.is_ephemeral === "boolean" &&
    typeof value.read_only === "boolean" &&
    Number.isInteger(value.column) &&
    Number.isInteger(value.position)
  );
}

const DIFF_ROW_TYPES: ReadonlySet<unknown> = new Set(["context", "removed", "added", "changed"]);

function isLineNumber(value: unknown): value is number | null {
  return value === null || (Number.isInteger(value) && (value as number) > 0);
}

function isDiffRow(value: unknown): value is DiffRow {
  return (
    Array.isArray(value) &&
    value.length === 5 &&
    DIFF_ROW_TYPES.has(value[0]) &&
    typeof value[1] === "string" &&
    typeof value[2] === "string" &&
    isLineNumber(value[3]) &&
    isLineNumber(value[4])
  );
}

function parseDiff(value: Record<string, unknown>): DiffMessage | null {
  const { context_id, rows, message, initial_line } = value;
  if (
    typeof context_id !== "string" ||
    !Array.isArray(rows) ||
    !rows.every(isDiffRow) ||
    !(message === null || typeof message === "string") ||
    !isLineNumber(initial_line)
  ) {
    return null;
  }

  return { type: "diff", context_id, rows, message, initial_line };
}

function parseDiffScroll(value: Record<string, unknown>): DiffScrollMessage | null {
  const { context_id, line } = value;
  if (typeof context_id !== "string" || !Number.isInteger(line) || (line as number) < 1) {
    return null;
  }

  return { type: "diff_scroll", context_id, line: line as number };
}

const MARKDOWN_KINDS: ReadonlySet<unknown> = new Set([
  "document", "paragraph", "heading", "ordered_list", "unordered_list", "list_item", "text", "bold",
  "emphasis", "strikethrough", "inline_code", "link", "image", "code_block", "line_break", "table",
  "table_header", "table_body", "table_row", "table_cell", "horizontal_rule", "blockquote",
]);

const MAX_MARKDOWN_DEPTH = 200;

function optional(value: unknown, check: (value: unknown) => boolean): boolean {
  return value === undefined || check(value);
}

function isString(value: unknown): boolean {
  return typeof value === "string";
}

function isMarkdownNode(value: unknown, depth = 0): value is MarkdownNode {
  if (!isRecord(value) || depth > MAX_MARKDOWN_DEPTH || !MARKDOWN_KINDS.has(value.kind)) {
    return false;
  }

  return (
    Array.isArray(value.children) &&
    optional(value.line, (line) => Number.isInteger(line) && (line as number) >= 0) &&
    optional(value.text, isString) &&
    optional(value.level, (level) => Number.isInteger(level) && (level as number) >= 1 && (level as number) <= 6) &&
    optional(value.anchor, isString) &&
    optional(value.start, Number.isInteger) &&
    optional(value.url, isString) &&
    optional(value.title, (title) => title === null || isString(title)) &&
    optional(value.alt, isString) &&
    optional(value.language, isString) &&
    optional(value.header, (header) => typeof header === "boolean") &&
    optional(value.align, isString) &&
    value.children.every((child) => isMarkdownNode(child, depth + 1))
  );
}

function isPreviewBlock(value: unknown): value is PreviewBlock {
  if (!isRecord(value) || typeof value.source !== "boolean") {
    return false;
  }

  if (value.kind === "markdown") {
    return isMarkdownNode(value.tree);
  }

  return value.kind === "file" && typeof value.text === "string";
}

function parsePreview(value: Record<string, unknown>): PreviewMessage | null {
  const { context_id, blocks, message, initial_line } = value;
  if (
    typeof context_id !== "string" ||
    !Array.isArray(blocks) ||
    !blocks.every(isPreviewBlock) ||
    !(message === null || typeof message === "string") ||
    !isLineNumber(initial_line)
  ) {
    return null;
  }

  return { type: "preview", context_id, blocks, message, initial_line };
}

function parsePreviewScrollLine(value: Record<string, unknown>): PreviewScrollLineMessage | null {
  const { context_id, line } = value;
  if (typeof context_id !== "string" || !Number.isInteger(line) || (line as number) < 1) {
    return null;
  }

  return { type: "preview_scroll_line", context_id, line: line as number };
}

function parsePreviewScrollBlock(value: Record<string, unknown>): PreviewScrollBlockMessage | null {
  const { context_id, block, viewport } = value;
  if (
    typeof context_id !== "string" ||
    !Number.isInteger(block) ||
    (block as number) < 0 ||
    (viewport !== "top" && viewport !== "center" && viewport !== "bottom")
  ) {
    return null;
  }

  return { type: "preview_scroll_block", context_id, block: block as number, viewport };
}

const MESSAGE_SOURCES: ReadonlySet<unknown> = new Set([
  "user", "ai", "reasoning", "system", "tool_call", "tool_result", "user_queued",
]);

function isNullableString(value: unknown): value is string | null {
  return value === null || typeof value === "string";
}

function isConversationEntry(value: unknown): value is ConversationEntry {
  return (
    isRecord(value) &&
    typeof value.id === "string" &&
    MESSAGE_SOURCES.has(value.source) &&
    isMarkdownNode(value.tree) &&
    typeof value.shown === "boolean" &&
    typeof value.completed === "boolean" &&
    isNullableString(value.model) &&
    isNullableString(value.user_name) &&
    typeof value.error === "boolean"
  );
}

function isToolApproval(value: unknown): value is ToolApproval {
  return (
    isRecord(value) &&
    isNullableString(value.message_id) &&
    typeof value.tool === "string" &&
    isNullableString(value.operation) &&
    typeof value.reason === "string" &&
    isNullableString(value.context) &&
    typeof value.destructive === "boolean" &&
    typeof value.file_change === "boolean"
  );
}

function parseState(value: Record<string, unknown>): ConversationState | null {
  const { busy, approval, wait } = value;
  if (
    typeof busy !== "boolean" ||
    !(approval === null || isToolApproval(approval)) ||
    !(wait === null || (typeof wait === "number" && Number.isFinite(wait) && wait >= 0))
  ) {
    return null;
  }

  return { busy, approval, wait };
}

function parseConversation(value: Record<string, unknown>): ConversationMessage | null {
  const { context_id, messages } = value;
  const state = parseState(value);
  if (typeof context_id !== "string" || !Array.isArray(messages) || !messages.every(isConversationEntry) || state === null) {
    return null;
  }

  return { type: "conversation", context_id, messages, ...state };
}

function parseConversationUpdate(value: Record<string, unknown>): ConversationUpdateMessage | null {
  const { context_id, message } = value;
  if (typeof context_id !== "string" || !isConversationEntry(message)) {
    return null;
  }

  return { type: "conversation_message", context_id, message };
}

function parseConversationState(value: Record<string, unknown>): ConversationStateMessage | null {
  const { context_id } = value;
  const state = parseState(value);
  if (typeof context_id !== "string" || state === null) {
    return null;
  }

  return { type: "conversation_state", context_id, ...state };
}

function parseConversationScroll(value: Record<string, unknown>): ConversationScrollMessage | null {
  const { context_id, message_id } = value;
  if (typeof context_id !== "string" || typeof message_id !== "string") {
    return null;
  }

  return { type: "conversation_scroll", context_id, message_id };
}

/**
 * Decode a message from the server, or return null if it is not one the client understands.
 */
export function parseServerMessage(text: string): ServerMessage | null {
  let value: unknown;
  try {
    value = JSON.parse(text);
  } catch {
    return null;
  }

  if (!isRecord(value)) {
    return null;
  }

  if (value.type === "error") {
    return typeof value.message === "string" ? { type: "error", message: value.message } : null;
  }

  if (value.type === "diff") {
    return parseDiff(value);
  }

  if (value.type === "diff_scroll") {
    return parseDiffScroll(value);
  }

  if (value.type === "preview") {
    return parsePreview(value);
  }

  if (value.type === "conversation") {
    return parseConversation(value);
  }

  if (value.type === "conversation_message") {
    return parseConversationUpdate(value);
  }

  if (value.type === "conversation_state") {
    return parseConversationState(value);
  }

  if (value.type === "conversation_scroll") {
    return parseConversationScroll(value);
  }

  if (value.type === "preview_scroll_line") {
    return parsePreviewScrollLine(value);
  }

  if (value.type === "preview_scroll_block") {
    return parsePreviewScrollBlock(value);
  }

  if (value.type !== "layout") {
    return null;
  }

  const { contexts, focused_id, num_columns, current_by_column } = value;
  if (
    !Array.isArray(contexts) ||
    !contexts.every(isContextSummary) ||
    !(focused_id === null || typeof focused_id === "string") ||
    !Number.isInteger(num_columns) ||
    !isRecord(current_by_column) ||
    !Object.values(current_by_column).every((id) => typeof id === "string")
  ) {
    return null;
  }

  return {
    type: "layout",
    contexts,
    focused_id,
    num_columns: num_columns as number,
    current_by_column: current_by_column as Record<string, string>,
  };
}
