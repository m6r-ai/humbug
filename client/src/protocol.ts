import { LANGUAGES } from "./i18n.ts";
import type { Language } from "./i18n.ts";
/**
 * One open context, as the server describes it in a layout message.
 */
export interface ContextSummary {
  context_id: string;
  context_type: string;
  path: string;
  /** The file it is of, relative to the mindspace as the Files panel names it, or "" if none there. */
  file: string;
  /** A conversation's file, relative to the conversations folder as its panel names it, or "" if not one there. */
  conversation: string;
  title: string;
  is_modified: boolean;
  is_ephemeral: boolean;
  /** A conversation's turn: "responding", "approval" while a tool call waits for the user, or "" when idle. */
  activity: "" | "responding" | "approval";
  read_only: boolean;
  column: number;
  position: number;
}

/**
 * The open contexts and how they are arranged into columns.
 */
export interface LayoutMessage {
  type: "layout";
  /** The open mindspace's folder, or "" when none is open. */
  mindspace: string;
  /** Whether to draw light, dark or as the system does, from the user's theme. */
  theme: WindowTheme;
  /** The user's theme by name, and the custom theme's colours, which the window's tokens take. */
  palette: { theme: string; custom: Record<string, Record<string, string>> };
  /** The user's font size in points, or null for the window's own. */
  font_size: number | null;
  /** Whether code is drawn with ligatures. */
  font_ligatures: boolean;
  /** The language the user chose, which the window is drawn in. */
  language: Language;
  /** Whether conversations show a marker for each prompt beside them, from the mindspace's settings. */
  prompt_markers: boolean;
  /** Whether the user has yet to see the tour of the window, in this window or the Qt desktop's. */
  tour_due: boolean;
  /** Humbug's version, which About Humbug shows. */
  version: number;
  contexts: ContextSummary[];
  focused_id: string | null;
  num_columns: number;
  current_by_column: Record<string, string>;
}

export type WindowTheme = "light" | "dark" | "system";

/**
 * An AI backend's settings, as the window may show them: never its key, only whether it has one.
 */
export interface BackendSettings {
  id: string;
  enabled: boolean;
  has_key: boolean;
  url: string;
  default_url: string;
}

/**
 * The user settings the window offers.
 */
export interface UserSettingsValues {
  theme: string;
  themes: string[];
  custom_colors: Record<string, Record<string, string>>;
  saved_color_themes: Record<string, Record<string, Record<string, string>>>;
  active_custom_theme_name: string | null;
  language: string;
  languages: string[];
  font_size: number | null;
  font_sizes: [number, number];
  font_ligatures: boolean;
  check_for_updates: boolean;
  file_sort_order: string;
  allow_external_file_access: boolean;
  allow_external_http_access: boolean;
  external_file_allowlist: string[];
  external_file_denylist: string[];
  external_http_allowlist: string[];
  external_http_denylist: string[];
  backends: BackendSettings[];
}

/**
 * An AI tool, with whether the open mindspace lets the AI use it.
 */
export interface ToolSetting {
  name: string;
  label: string;
  enabled: boolean;
}

/**
 * The open mindspace's settings the window offers, and the limits of those that are numbers.
 */
export interface MindspaceSettingsValues {
  /** The AI settings new conversations start with, and the models that can be chosen. */
  ai: { settings: ConversationSettings; models: ModelChoice[] };
  tools: ToolSetting[];
  soft_tabs: boolean;
  tab_size: number;
  auto_backup: boolean;
  /** Seconds between an editor's backups. */
  auto_backup_interval: number;
  prompt_markers_visible: boolean;
  diff_side_by_side: boolean;
  terminal_fixed_width_enabled: boolean;
  terminal_fixed_width: number;
  terminal_scrollback_enabled: boolean;
  terminal_scrollback_lines: number;
  terminal_close_on_exit: boolean;
  journal_checkpoint_interval: number;
  journal_pruned_paths: string[];
  limits: Record<
    "tab_size" | "auto_backup_interval" | "terminal_fixed_width" | "terminal_scrollback_lines" | "journal_checkpoint_interval",
    [number, number]
  >;
}

/**
 * The open mindspace's settings, sent when asked for and after they are changed.
 */
export interface MindspaceSettingsMessage {
  type: "mindspace_settings";
  settings: MindspaceSettingsValues;
}

/** An entry in the mindspace's interaction log. */
export interface LogEntry {
  sequence: number;
  /** "info", "warn" or "error", as Humbug records it. */
  level: string;
  timestamp: string;
  content: string;
  /** The conversation the entry belongs to, or "". */
  conversation: string;
}

/**
 * A page of the mindspace's interaction log, newest first.
 */
export interface LogMessage {
  type: "log";
  /** The sequence number the page is before, or null for the newest entries. */
  before: number | null;
  entries: LogEntry[];
  has_older: boolean;
}

/** The tokens one model has used in the mindspace. */
export interface ModelUsage {
  provider: string;
  model: string;
  name: string;
  input_tokens: number;
  output_tokens: number;
  cache_write_tokens: number;
  cache_read_tokens: number;
}

/**
 * The tokens the mindspace's conversations have used, by model, most used first.
 */
export interface UsageMessage {
  type: "usage";
  models: ModelUsage[];
}

/**
 * How an action on an AI backend went, and the models fetched from it that can be removed.
 */
export interface BackendStatusMessage {
  type: "backend_status";
  backend: string;
  action: "test" | "update_models" | "fetched_models" | "remove_model" | "pull";
  state: "working" | "success" | "error";
  message: string;
  models: string[];
}

/**
 * The user's settings, sent when asked for and after they are changed.
 */
export interface UserSettingsMessage {
  type: "user_settings";
  settings: UserSettingsValues;
}

/**
 * A conversation, or a folder of them, with what is beneath it: a folder's contents, or the conversations delegated from a conversation.
 */
export interface ConversationNode {
  name: string;
  /** The path relative to the conversations folder, with "/" between names. */
  path: string;
  is_dir: boolean;
  children: ConversationNode[];
  /** Whether it is pinned, itself or by a folder it is in. */
  pinned: boolean;
  /** Whether it can be pinned: a folder, or a conversation not delegated from another. */
  can_pin: boolean;
}

/**
 * The mindspace's conversations, sent while the Conversations panel is shown and whenever they change.
 */
export interface ConversationsMessage {
  type: "conversations";
  /** The pinned conversations and folders, for the Pinned section. */
  pinned: ConversationNode[];
  tree: ConversationNode[];
}

/**
 * A request to confirm deleting a conversation or folder, naming the conversations that go with it and those that stay.
 */
export interface ConversationConfirmMessage {
  type: "conversation_confirm";
  /** What is being deleted: a conversation, or an empty folder of them. */
  kind: "conversation" | "folder";
  path: string;
  /** Conversations delegated from it, which are deleted with it. */
  also: string[];
  /** Conversations delegated from it that stay, because they were also delegated from another. */
  kept: string[];
}

/**
 * A file with uncommitted changes.
 */
export interface VCSFile {
  /** M, A, D, R, C, ? (untracked) or ! (unknown). */
  status: string;
  /** Relative to the mindspace, with "/" between names. */
  path: string;
  /** For a rename or copy, where it came from. */
  original_path: string | null;
}

/**
 * The mindspace's uncommitted changes, sent while the Version Control panel is shown and whenever they change.
 */
export interface VCSMessage {
  type: "vcs";
  /** False when the mindspace is not in a git repository. */
  available: boolean;
  files: VCSFile[];
}

/**
 * A change the change journal recorded.
 */
export interface JournalRow {
  sequence: number;
  path: string;
  operation: string;
  /** "human", "ai" or "unattributed". */
  actor: string;
  /** An ISO 8601 time. */
  timestamp: string;
  conversation: string;
  revertable: boolean;
  /** Whether the change replaced content the journal still keeps, to view or compare. */
  replaced: boolean;
  is_directory: boolean;
}

/**
 * Something in the trash.
 */
export interface TrashRow {
  /** Its name in the trash, which names it in a trash_action. */
  name: string;
  /** Its name before it was deleted. */
  title: string;
  /** The folder it was deleted from, relative to the mindspace, or null if that is not known. */
  location: string | null;
  deleted_at: string;
  is_dir: boolean;
  is_conversation: boolean;
  /** The opening of a conversation's first prompt, or "". */
  prompt: string;
}

/**
 * What is in the trash, newest first.
 */
export interface TrashMessage {
  type: "trash";
  entries: TrashRow[];
}

/**
 * One thing the Quick Switcher offers: a tab, conversation, file, file at a line, command or line.
 */
export interface QuickSwitcherEntry {
  /** What picking it does: "tab:", "conversation:", "file:", "file-line:", "command:" or "goto:" and what it names. */
  id: string;
  kind: string;
  title: string;
  /** The folder it is in, or a command's shortcut. */
  subtitle: string;
}

/**
 * A request to confirm replacing a file an editor is being saved as.
 */
export interface SaveAsConfirmMessage {
  type: "save_as_confirm";
  context_id: string;
  path: string;
}

/**
 * What the Quick Switcher offers for a query, best first.
 */
export interface QuickSwitcherResultsMessage {
  type: "quick_switcher_results";
  query: string;
  notice: string;
  entries: QuickSwitcherEntry[];
}

/**
 * A request to confirm deleting something in the trash forever, or emptying it.
 */
export interface TrashConfirmMessage {
  type: "trash_confirm";
  action: "delete" | "empty";
  /** The item's name in the trash, or "" for emptying it. */
  name: string;
  title: string;
}

/**
 * The newest recorded changes, newest first, sent while the Journal panel is shown and whenever they change.
 */
export interface JournalMessage {
  type: "journal";
  entries: JournalRow[];
  /** How many older changes are not sent. */
  older: number;
}

/**
 * A request to confirm a revert or restore, with how many changes it would undo.
 */
export interface JournalConfirmMessage {
  type: "journal_confirm";
  action: "revert" | "restore" | "forget_through" | "forget_all";
  sequence: number;
  path: string;
  count: number;
}

/**
 * What a revert or restore did.
 */
export interface JournalResultMessage {
  type: "journal_result";
  message: string;
}

/**
 * A match a search found in a file.
 */
export interface SearchMatch {
  /** The line, for a match in a file's text. */
  line: number | null;
  text: string;
  /** True when the file's name matched rather than its text. */
  is_path_match: boolean;
  /** The message, for a match in a conversation. */
  message_id: string | null;
}

/**
 * A file or conversation a search found matches in.
 */
export interface SearchGroup {
  kind: "file" | "conversation";
  /** A file's path relative to the mindspace, or a conversation's relative to the conversations folder. */
  path: string;
  /** The path to show. */
  label: string;
  matches: SearchMatch[];
}

/**
 * What a search found.
 */
export interface SearchResultsMessage {
  type: "search_results";
  request_id: number;
  results: SearchGroup[];
  /** True when the search stopped at its limit. */
  truncated: boolean;
  /** Why the query could not be searched for, or null. */
  problem: string | null;
}

/**
 * The mindspaces opened recently, most recent first.
 */
export interface MindspacesMessage {
  type: "mindspaces";
  recent: string[];
}

/**
 * A folder inside a folder, while the user looks for a mindspace.
 */
export interface BrowsedFolder {
  name: string;
  is_mindspace: boolean;
}

/**
 * The folders inside a folder, while the user looks for a mindspace.
 */
export interface FoldersBrowsedMessage {
  type: "folders_browsed";
  path: string;
  /** The folder above, or null at the top of the file system. */
  parent: string | null;
  is_mindspace: boolean;
  entries: BrowsedFolder[];
}

/**
 * A folder the user chose to open that is not a mindspace, to ask whether to make it one.
 */
export interface NotAMindspaceMessage {
  type: "not_a_mindspace";
  path: string;
}

/**
 * A request the server could not act on.
 */
export interface ErrorMessage {
  type: "error";
  message: string;
}

/**
 * An entry in a folder of the mindspace.
 */
export interface FolderEntry {
  name: string;
  is_dir: boolean;
}

/**
 * What a folder the Files panel shows holds, sent when it is listed and whenever it changes.
 */
export interface FolderMessage {
  type: "folder";
  /** The folder, relative to the mindspace, with "/" between names; "" is the mindspace itself. */
  path: string;
  entries: FolderEntry[];
  /** True if the folder no longer exists or cannot be read. */
  missing: boolean;
}

/**
 * A request to confirm deleting a file or folder, or a rename that changes a file's extension.
 */
export type FileConfirmMessage =
  | { type: "file_confirm"; action: "delete"; kind: "file" | "folder"; path: string; name: string }
  | {
      type: "file_confirm";
      action: "rename";
      path: string;
      name: string;
      old_extension: string;
      new_extension: string;
    }
  | { type: "file_confirm"; action: "move"; kind: "file" | "folder"; path: string; target: string; name: string };

/**
 * The mindspace's git branch and how many files have uncommitted changes, for the status bar.
 */
export interface GitSummaryMessage {
  type: "git_summary";
  available: boolean;
  branch: string;
  changes: number;
}

/**
 * A file attached to a conversation's next prompt.
 */
export interface Attachment {
  id: string;
  name: string;
  /** Its text's size in bytes. */
  size: number;
}

/**
 * The files attached to a conversation's next prompt, sent whenever they change.
 */
export interface AttachmentsMessage {
  type: "attachments";
  context_id: string;
  attachments: Attachment[];
}

/**
 * A request to ask the user before attaching a large file.
 */
/**
 * A request to confirm an action on a message that takes messages away: deleting from a prompt, or asking again for a reply.
 */
export interface MessageConfirmMessage {
  type: "message_confirm";
  context_id: string;
  message_id: string;
  action: "delete" | "regenerate";
  /** How many messages it would take away. */
  count: number;
}

/**
 * A prompt the user is editing, put back in its conversation's input.
 */
export interface ConversationEditMessage {
  type: "conversation_edit";
  context_id: string;
  message_id: string;
  text: string;
}

export interface AttachmentConfirmMessage {
  type: "attachment_confirm";
  context_id: string;
  path: string;
  name: string;
  size_kb: number;
}

/**
 * A request to ask the user before quitting, naming what quitting would lose.
 */
export interface ConfirmQuitMessage {
  type: "confirm_quit";
  /** The editors with unsaved changes. */
  unsaved: string[];
  /** The conversations that are responding. */
  responding: string[];
}

/**
 * A request to ask the user before a tab is closed.
 */
export interface ConfirmCloseMessage {
  type: "confirm_close";
  context_id: string;
  /** "unsaved" for an editor with unsaved changes, "busy" for a conversation that is responding. */
  reason: "unsaved" | "busy";
  title: string;
}

/**
 * The two versions a diff compares, each in Humbug's colours, or a message saying why there is no diff.
 */
export interface DiffMessage {
  type: "diff";
  context_id: string;
  language: string;
  old_text: string;
  new_text: string;
  old_colours: CodeSpan[][];
  new_colours: CodeSpan[][];
  message: string | null;
  /** The line of the new version to show first, or null to keep the place (or show the first change). */
  initial_line: number | null;
  /** Whether the mindspace's settings lay a diff out side by side rather than inline. */
  side_by_side: boolean;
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
  /** A code block's colours, one list of runs per line, when its language is one Humbug colours. */
  lines?: CodeSpan[][];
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
  /** The names of the files attached to a prompt. */
  attachments: string[];
  /** The Markdown a prompt, reply or reasoning was written in, for copying, saving and sharing it; "" for any other message. */
  text: string;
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
  /** Whether the turn failed and can be tried again. */
  can_retry: boolean;
  /** The name of the model the conversation uses. */
  model: string;
}

/**
 * A conversation's settings, as the window sends them back when the user changes them.
 */
export interface ConversationSettings {
  model: string;
  provider: string;
  temperature: number;
  reasoning: string;
  reasoning_effort: string | null;
}

/**
 * A model the user can choose for a conversation, and what it supports.
 */
export interface ModelChoice {
  model: string;
  provider: string;
  name: string;
  /** The reasoning it offers, in order: NO_REASONING, HIDDEN_REASONING, VISIBLE_REASONING. */
  reasoning: string[];
  /** Its reasoning effort levels, lowest first, or none. */
  efforts: string[];
  /** The efforts at which it takes a temperature; null stands for a model with no effort levels. */
  temperature: (string | null)[];
  context_window: number;
  max_output_tokens: number;
}

/**
 * A conversation's settings and the models that can be chosen, sent when the user opens its settings.
 */
export interface ConversationSettingsMessage {
  type: "conversation_settings";
  context_id: string;
  settings: ConversationSettings;
  models: ModelChoice[];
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

/**
 * An editor's text, sent when the window starts showing it.
 */
export interface EditorMessage {
  type: "editor";
  context_id: string;
  text: string;
  version: number;
  read_only: boolean;
  language: string;
  indent: string;
  line: number | null;
  column: number | null;
}

/**
 * An editor's text, changed on the server, as a new version.
 */
export interface EditorTextMessage {
  type: "editor_text";
  context_id: string;
  text: string;
  version: number;
}

/**
 * A request to move an editor's cursor and bring it into view.
 */
export interface EditorGotoMessage {
  type: "editor_goto";
  context_id: string;
  line: number;
  column: number;
}

/**
 * A search match to select in an editor, after moving to it.
 */
export interface EditorSelectMessage {
  type: "editor_select";
  context_id: string;
  line: number;
  /** Counted from 1, in characters. */
  column: number;
  /** In characters. */
  length: number;
}

/**
 * A run of characters in one colour: how many characters, and the style they are drawn in.
 */
export type CodeSpan = [number, number];

/**
 * The colours of the lines of an editor that changed.
 *
 * The window drops removed lines of the colours it holds, starting at start,
 * and puts lines in their place: one list of runs per line.  A reset first
 * drops every colour the window holds.
 */
export interface EditorHighlightMessage {
  type: "editor_highlight";
  context_id: string;
  reset: boolean;
  start: number;
  removed: number;
  lines: CodeSpan[][];
}

/**
 * A run of terminal characters that look the same: text, attribute bits, and
 * foreground and background colours as RGB numbers, or null for the default.
 */
export type TerminalSpan = [string, number, number | null, number | null];

/**
 * A frame of a terminal: the lines that have changed, and where the cursor is.
 *
 * Unless reset, the window first drops trim lines from the front of what it
 * holds, then makes its lines total long, then replaces the lines given.
 */
export interface TerminalMessage {
  type: "terminal";
  context_id: string;
  reset: boolean;
  trim: number;
  total: number;
  rows: number;
  cols: number;
  cursor: [number, number, boolean];
  reverse: boolean;
  title: string;
  lines: [number, TerminalSpan[]][];
}

export type ServerMessage =
  | LayoutMessage
  | TerminalMessage
  | EditorMessage
  | EditorTextMessage
  | EditorGotoMessage
  | EditorSelectMessage
  | EditorHighlightMessage
  | ConversationMessage
  | ConversationUpdateMessage
  | ConversationStateMessage
  | ConversationScrollMessage
  | ConversationSettingsMessage
  | ErrorMessage
  | FolderMessage
  | ConfirmCloseMessage
  | ConfirmQuitMessage
  | FileConfirmMessage
  | AttachmentsMessage
  | AttachmentConfirmMessage
  | MessageConfirmMessage
  | ConversationEditMessage
  | GitSummaryMessage
  | MindspacesMessage
  | ConversationsMessage
  | ConversationConfirmMessage
  | UserSettingsMessage
  | MindspaceSettingsMessage
  | BackendStatusMessage
  | LogMessage
  | UsageMessage
  | VCSMessage
  | JournalMessage
  | TrashMessage
  | TrashConfirmMessage
  | QuickSwitcherResultsMessage
  | SaveAsConfirmMessage
  | JournalConfirmMessage
  | JournalResultMessage
  | SearchResultsMessage
  | FoldersBrowsedMessage
  | NotAMindspaceMessage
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
    typeof value.file === "string" &&
    typeof value.conversation === "string" &&
    typeof value.title === "string" &&
    typeof value.is_modified === "boolean" &&
    typeof value.is_ephemeral === "boolean" &&
    (value.activity === "" || value.activity === "responding" || value.activity === "approval") &&
    typeof value.read_only === "boolean" &&
    Number.isInteger(value.column) &&
    Number.isInteger(value.position)
  );
}

function isLineNumber(value: unknown): value is number | null {
  return value === null || (Number.isInteger(value) && (value as number) > 0);
}

function isColourLines(value: unknown): value is CodeSpan[][] {
  return Array.isArray(value) && value.every((line) => Array.isArray(line) && line.every(isCodeSpan));
}

function parseDiff(value: Record<string, unknown>): DiffMessage | null {
  const { context_id, language, old_text, new_text, old_colours, new_colours, message, initial_line, side_by_side } = value;
  if (
    typeof context_id !== "string" ||
    typeof language !== "string" ||
    typeof old_text !== "string" ||
    typeof new_text !== "string" ||
    !isColourLines(old_colours) ||
    !isColourLines(new_colours) ||
    !(message === null || typeof message === "string") ||
    !isLineNumber(initial_line) ||
    typeof side_by_side !== "boolean"
  ) {
    return null;
  }

  return { type: "diff", context_id, language, old_text, new_text, old_colours, new_colours, message, initial_line, side_by_side };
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
    optional(value.lines, (lines) => Array.isArray(lines) && lines.every((line) => Array.isArray(line) && line.every(isCodeSpan))) &&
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
    typeof value.error === "boolean" &&
    isStringList(value.attachments) &&
    typeof value.text === "string"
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
  const { busy, approval, wait, can_retry, model } = value;
  if (
    typeof busy !== "boolean" ||
    typeof can_retry !== "boolean" ||
    typeof model !== "string" ||
    !(approval === null || isToolApproval(approval)) ||
    !(wait === null || (typeof wait === "number" && Number.isFinite(wait) && wait >= 0))
  ) {
    return null;
  }

  return { busy, approval, wait, can_retry, model };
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

function isFolderEntry(value: unknown): value is FolderEntry {
  return isRecord(value) && typeof value.name === "string" && value.name !== "" && typeof value.is_dir === "boolean";
}

function isTrashRow(value: unknown): value is TrashRow {
  return (
    isRecord(value) &&
    typeof value.name === "string" &&
    typeof value.title === "string" &&
    (value.location === null || typeof value.location === "string") &&
    typeof value.deleted_at === "string" &&
    typeof value.is_dir === "boolean" &&
    typeof value.is_conversation === "boolean" &&
    typeof value.prompt === "string"
  );
}

function isCount(value: unknown, least: number): boolean {
  return Number.isInteger(value) && (value as number) >= least;
}

function isBackendSettings(value: unknown): value is BackendSettings {
  return (
    isRecord(value) &&
    typeof value.id === "string" &&
    typeof value.enabled === "boolean" &&
    typeof value.has_key === "boolean" &&
    typeof value.url === "string" &&
    typeof value.default_url === "string"
  );
}

/** Whether a value is colours by role, then by mode, each `#rrggbb`. */
function isColours(value: unknown): value is Record<string, Record<string, string>> {
  return (
    isRecord(value) &&
    Object.values(value).every(
      (byMode) => isRecord(byMode) && Object.values(byMode).every((colour) => typeof colour === "string" && /^#[0-9a-fA-F]{6}$/.test(colour)),
    )
  );
}

function isUserSettings(value: unknown): value is UserSettingsValues {
  return (
    isRecord(value) &&
    typeof value.theme === "string" &&
    isStringList(value.themes) &&
    isColours(value.custom_colors) &&
    isRecord(value.saved_color_themes) &&
    Object.values(value.saved_color_themes).every(isColours) &&
    (value.active_custom_theme_name === null || typeof value.active_custom_theme_name === "string") &&
    typeof value.language === "string" &&
    isStringList(value.languages) &&
    (value.font_size === null || typeof value.font_size === "number") &&
    Array.isArray(value.font_sizes) &&
    value.font_sizes.length === 2 &&
    value.font_sizes.every((size) => typeof size === "number") &&
    typeof value.font_ligatures === "boolean" &&
    typeof value.check_for_updates === "boolean" &&
    typeof value.file_sort_order === "string" &&
    typeof value.allow_external_file_access === "boolean" &&
    typeof value.allow_external_http_access === "boolean" &&
    isStringList(value.external_file_allowlist) &&
    isStringList(value.external_file_denylist) &&
    isStringList(value.external_http_allowlist) &&
    isStringList(value.external_http_denylist) &&
    Array.isArray(value.backends) &&
    value.backends.every(isBackendSettings)
  );
}

function isToolSetting(value: unknown): value is ToolSetting {
  return (
    isRecord(value) &&
    typeof value.name === "string" &&
    typeof value.label === "string" &&
    typeof value.enabled === "boolean"
  );
}

function isRange(value: unknown): value is [number, number] {
  return Array.isArray(value) && value.length === 2 && value.every((end) => typeof end === "number") && value[0] <= value[1];
}

const MINDSPACE_FLAGS = [
  "soft_tabs",
  "auto_backup",
  "prompt_markers_visible",
  "diff_side_by_side",
  "terminal_fixed_width_enabled",
  "terminal_scrollback_enabled",
  "terminal_close_on_exit",
] as const;
const MINDSPACE_NUMBERS = [
  "tab_size",
  "auto_backup_interval",
  "terminal_fixed_width",
  "terminal_scrollback_lines",
  "journal_checkpoint_interval",
] as const;

function isMindspaceSettings(value: unknown): value is MindspaceSettingsValues {
  if (!isRecord(value) || !isRecord(value.ai) || !isRecord(value.limits)) {
    return false;
  }

  const limits = value.limits;
  return (
    isConversationSettings(value.ai.settings) &&
    Array.isArray(value.ai.models) &&
    value.ai.models.every(isModelChoice) &&
    Array.isArray(value.tools) &&
    value.tools.every(isToolSetting) &&
    MINDSPACE_FLAGS.every((name) => typeof value[name] === "boolean") &&
    MINDSPACE_NUMBERS.every((name) => typeof value[name] === "number" && isRange(limits[name])) &&
    isStringList(value.journal_pruned_paths)
  );
}

function isConversationNode(value: unknown): value is ConversationNode {
  return (
    isRecord(value) &&
    typeof value.name === "string" &&
    typeof value.path === "string" &&
    typeof value.is_dir === "boolean" &&
    typeof value.pinned === "boolean" &&
    typeof value.can_pin === "boolean" &&
    Array.isArray(value.children) &&
    value.children.every(isConversationNode)
  );
}

function isVCSFile(value: unknown): value is VCSFile {
  return (
    isRecord(value) &&
    typeof value.status === "string" &&
    typeof value.path === "string" &&
    (value.original_path === null || typeof value.original_path === "string")
  );
}

function isJournalRow(value: unknown): value is JournalRow {
  return (
    isRecord(value) &&
    Number.isInteger(value.sequence) &&
    typeof value.path === "string" &&
    typeof value.operation === "string" &&
    typeof value.actor === "string" &&
    typeof value.timestamp === "string" &&
    typeof value.conversation === "string" &&
    typeof value.revertable === "boolean" &&
    typeof value.replaced === "boolean" &&
    typeof value.is_directory === "boolean"
  );
}

function isSearchMatch(value: unknown): value is SearchMatch {
  return (
    isRecord(value) &&
    (value.line === null || Number.isInteger(value.line)) &&
    typeof value.text === "string" &&
    typeof value.is_path_match === "boolean" &&
    (value.message_id === null || typeof value.message_id === "string")
  );
}

function isSearchGroup(value: unknown): value is SearchGroup {
  return (
    isRecord(value) &&
    (value.kind === "file" || value.kind === "conversation") &&
    typeof value.path === "string" &&
    typeof value.label === "string" &&
    Array.isArray(value.matches) &&
    value.matches.every(isSearchMatch)
  );
}

function isBrowsedFolder(value: unknown): value is BrowsedFolder {
  return isRecord(value) && typeof value.name === "string" && typeof value.is_mindspace === "boolean";
}

function parseFoldersBrowsed(value: Record<string, unknown>): FoldersBrowsedMessage | null {
  const { path, parent, is_mindspace, entries } = value;
  if (
    typeof path !== "string" ||
    !(parent === null || typeof parent === "string") ||
    typeof is_mindspace !== "boolean" ||
    !Array.isArray(entries) ||
    !entries.every(isBrowsedFolder)
  ) {
    return null;
  }

  return {
    type: "folders_browsed",
    path,
    parent,
    is_mindspace,
    entries: entries.map(({ name, is_mindspace: mindspace }) => ({ name, is_mindspace: mindspace })),
  };
}

function parseFolder(value: Record<string, unknown>): FolderMessage | null {
  const { path, entries, missing } = value;
  if (typeof path !== "string" || typeof missing !== "boolean" || !Array.isArray(entries) || !entries.every(isFolderEntry)) {
    return null;
  }

  return { type: "folder", path, entries: entries.map(({ name, is_dir }) => ({ name, is_dir })), missing };
}

function isAttachment(value: unknown): value is Attachment {
  return isRecord(value) && typeof value.id === "string" && typeof value.name === "string" && Number.isInteger(value.size);
}

function isStringList(value: unknown): value is string[] {
  return Array.isArray(value) && value.every((item) => typeof item === "string");
}

function isModelChoice(value: unknown): value is ModelChoice {
  if (!isRecord(value)) {
    return false;
  }

  const { model, provider, name, reasoning, efforts, temperature, context_window, max_output_tokens } = value;
  return (
    typeof model === "string" &&
    typeof provider === "string" &&
    typeof name === "string" &&
    isStringList(reasoning) &&
    reasoning.length > 0 &&
    isStringList(efforts) &&
    Array.isArray(temperature) &&
    temperature.every((effort) => effort === null || typeof effort === "string") &&
    isVersion(context_window) &&
    isVersion(max_output_tokens)
  );
}

function isConversationSettings(value: unknown): value is ConversationSettings {
  if (!isRecord(value)) {
    return false;
  }

  const { model, provider, temperature, reasoning, reasoning_effort } = value;
  return (
    typeof model === "string" &&
    typeof provider === "string" &&
    typeof temperature === "number" &&
    typeof reasoning === "string" &&
    (reasoning_effort === null || typeof reasoning_effort === "string")
  );
}

function parseConversationSettings(value: Record<string, unknown>): ConversationSettingsMessage | null {
  const { context_id, settings, models } = value;
  if (
    typeof context_id !== "string" ||
    !isConversationSettings(settings) ||
    !Array.isArray(models) ||
    !models.every(isModelChoice)
  ) {
    return null;
  }

  return { type: "conversation_settings", context_id, settings, models };
}

function parseConversationScroll(value: Record<string, unknown>): ConversationScrollMessage | null {
  const { context_id, message_id } = value;
  if (typeof context_id !== "string" || typeof message_id !== "string") {
    return null;
  }

  return { type: "conversation_scroll", context_id, message_id };
}

/**
 * The highest style a run of code can be drawn in; style.css has a colour for each up to it.
 */
const MAX_SYNTAX_STYLE = 21;

function isVersion(value: unknown): value is number {
  return Number.isInteger(value) && (value as number) >= 0;
}

function isPosition(value: unknown): value is number {
  return Number.isInteger(value) && (value as number) >= 1;
}

function parseEditor(value: Record<string, unknown>): EditorMessage | null {
  const { context_id, text, version, read_only, language, indent, line, column } = value;
  if (
    typeof context_id !== "string" ||
    typeof text !== "string" ||
    !isVersion(version) ||
    typeof read_only !== "boolean" ||
    typeof language !== "string" ||
    typeof indent !== "string" ||
    !(line === null || isPosition(line)) ||
    !(column === null || isPosition(column))
  ) {
    return null;
  }

  return { type: "editor", context_id, text, version, read_only, language, indent, line, column };
}

function parseEditorText(value: Record<string, unknown>): EditorTextMessage | null {
  const { context_id, text, version } = value;
  if (typeof context_id !== "string" || typeof text !== "string" || !isVersion(version)) {
    return null;
  }

  return { type: "editor_text", context_id, text, version };
}

function isCodeSpan(value: unknown): value is CodeSpan {
  return (
    Array.isArray(value) &&
    value.length === 2 &&
    isPosition(value[0]) &&
    Number.isInteger(value[1]) &&
    value[1] >= 0 &&
    value[1] <= MAX_SYNTAX_STYLE
  );
}

function parseEditorHighlight(value: Record<string, unknown>): EditorHighlightMessage | null {
  const { context_id, reset, start, removed, lines } = value;
  if (
    typeof context_id !== "string" ||
    typeof reset !== "boolean" ||
    !isVersion(start) ||
    !isVersion(removed) ||
    !Array.isArray(lines) ||
    !lines.every((line) => Array.isArray(line) && line.every(isCodeSpan))
  ) {
    return null;
  }

  return { type: "editor_highlight", context_id, reset, start, removed, lines };
}

function parseEditorGoto(value: Record<string, unknown>): EditorGotoMessage | null {
  const { context_id, line, column } = value;
  if (typeof context_id !== "string" || !isPosition(line) || !isPosition(column)) {
    return null;
  }

  return { type: "editor_goto", context_id, line, column };
}

function isColour(value: unknown): value is number | null {
  return value === null || (Number.isInteger(value) && (value as number) >= 0 && (value as number) <= 0xffffff);
}

function isTerminalSpan(value: unknown): value is TerminalSpan {
  return (
    Array.isArray(value) &&
    value.length === 4 &&
    typeof value[0] === "string" &&
    Number.isInteger(value[1]) &&
    isColour(value[2]) &&
    isColour(value[3])
  );
}

function isTerminalLine(value: unknown): value is [number, TerminalSpan[]] {
  return (
    Array.isArray(value) &&
    value.length === 2 &&
    isVersion(value[0]) &&
    Array.isArray(value[1]) &&
    value[1].every(isTerminalSpan)
  );
}

function parseTerminal(value: Record<string, unknown>): TerminalMessage | null {
  const { context_id, reset, trim, total, rows, cols, cursor, reverse, title, lines } = value;
  if (
    typeof context_id !== "string" ||
    typeof reset !== "boolean" ||
    !isVersion(trim) ||
    !isVersion(total) ||
    !isPosition(rows) ||
    !isPosition(cols) ||
    !Array.isArray(cursor) ||
    cursor.length !== 3 ||
    !isVersion(cursor[0]) ||
    !isVersion(cursor[1]) ||
    typeof cursor[2] !== "boolean" ||
    typeof reverse !== "boolean" ||
    typeof title !== "string" ||
    !Array.isArray(lines) ||
    !lines.every((line) => isTerminalLine(line) && line[0] < total)
  ) {
    return null;
  }

  return {
    type: "terminal",
    context_id,
    reset,
    trim,
    total,
    rows,
    cols,
    cursor: [cursor[0], cursor[1], cursor[2]],
    reverse,
    title,
    lines,
  };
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

  if (value.type === "folder") {
    return parseFolder(value);
  }

  if (value.type === "mindspaces") {
    return isStringList(value.recent) ? { type: "mindspaces", recent: value.recent } : null;
  }

  if (value.type === "folders_browsed") {
    return parseFoldersBrowsed(value);
  }

  if (value.type === "conversations") {
    const { pinned, tree } = value;
    return Array.isArray(pinned) && pinned.every(isConversationNode) && Array.isArray(tree) && tree.every(isConversationNode)
      ? { type: "conversations", pinned, tree }
      : null;
  }

  if (value.type === "log") {
    const { before, entries, has_older } = value;
    if (
      !(before === null || Number.isInteger(before)) ||
      typeof has_older !== "boolean" ||
      !Array.isArray(entries) ||
      !entries.every(
        (entry) =>
          isRecord(entry) &&
          Number.isInteger(entry.sequence) &&
          typeof entry.level === "string" &&
          typeof entry.timestamp === "string" &&
          typeof entry.content === "string" &&
          typeof entry.conversation === "string",
      )
    ) {
      return null;
    }

    return { type: "log", before: before as number | null, entries: entries as LogEntry[], has_older };
  }

  if (value.type === "usage") {
    const counts = ["input_tokens", "output_tokens", "cache_write_tokens", "cache_read_tokens"];
    const { models } = value;
    if (
      !Array.isArray(models) ||
      !models.every(
        (model) =>
          isRecord(model) &&
          ["provider", "model", "name"].every((key) => typeof model[key] === "string") &&
          counts.every((key) => Number.isInteger(model[key]) && (model[key] as number) >= 0),
      )
    ) {
      return null;
    }

    return { type: "usage", models: models as ModelUsage[] };
  }

  if (value.type === "backend_status") {
    const { backend, action, state, message, models } = value;
    const actions: unknown[] = ["test", "update_models", "fetched_models", "remove_model", "pull"];
    if (
      typeof backend !== "string" ||
      !actions.includes(action) ||
      (state !== "working" && state !== "success" && state !== "error") ||
      typeof message !== "string" ||
      !isStringList(models)
    ) {
      return null;
    }

    return { type: "backend_status", backend, action: action as BackendStatusMessage["action"], state, message, models };
  }

  if (value.type === "mindspace_settings") {
    return isMindspaceSettings(value.settings) ? { type: "mindspace_settings", settings: value.settings } : null;
  }

  if (value.type === "user_settings") {
    return isUserSettings(value.settings) ? { type: "user_settings", settings: value.settings } : null;
  }

  if (value.type === "conversation_confirm") {
    const { kind, path, also, kept } = value;
    return (kind === "conversation" || kind === "folder") && typeof path === "string" && isStringList(also) && isStringList(kept)
      ? { type: "conversation_confirm", kind, path, also, kept }
      : null;
  }

  if (value.type === "vcs") {
    return typeof value.available === "boolean" && Array.isArray(value.files) && value.files.every(isVCSFile)
      ? { type: "vcs", available: value.available, files: value.files }
      : null;
  }

  if (value.type === "journal") {
    return Array.isArray(value.entries) && value.entries.every(isJournalRow) && Number.isInteger(value.older)
      ? { type: "journal", entries: value.entries, older: value.older as number }
      : null;
  }

  if (value.type === "trash") {
    return Array.isArray(value.entries) && value.entries.every(isTrashRow) ? { type: "trash", entries: value.entries } : null;
  }

  if (value.type === "save_as_confirm") {
    const { context_id, path } = value;
    return typeof context_id === "string" && typeof path === "string" ? { type: "save_as_confirm", context_id, path } : null;
  }

  if (value.type === "quick_switcher_results") {
    const { query, notice, entries } = value;
    const valid =
      typeof query === "string" &&
      typeof notice === "string" &&
      Array.isArray(entries) &&
      entries.every(
        (entry) =>
          isRecord(entry) &&
          typeof entry.id === "string" &&
          typeof entry.kind === "string" &&
          typeof entry.title === "string" &&
          typeof entry.subtitle === "string",
      );
    return valid
      ? {
          type: "quick_switcher_results",
          query,
          notice,
          entries: (entries as Record<string, string>[]).map(({ id, kind, title, subtitle }) => ({ id, kind, title, subtitle })),
        }
      : null;
  }

  if (value.type === "trash_confirm") {
    const { action, name, title } = value;
    return (action === "delete" || action === "empty") && typeof name === "string" && typeof title === "string"
      ? { type: "trash_confirm", action, name, title }
      : null;
  }

  if (value.type === "journal_confirm") {
    const { action, sequence, path, count } = value;
    return (action === "revert" || action === "restore" || action === "forget_through" || action === "forget_all") &&
      Number.isInteger(sequence) &&
      typeof path === "string" &&
      Number.isInteger(count)
      ? { type: "journal_confirm", action, sequence: sequence as number, path, count: count as number }
      : null;
  }

  if (value.type === "journal_result") {
    return typeof value.message === "string" ? { type: "journal_result", message: value.message } : null;
  }

  if (value.type === "search_results") {
    const { request_id, results, truncated, problem } = value;
    return Number.isInteger(request_id) &&
      Array.isArray(results) &&
      results.every(isSearchGroup) &&
      typeof truncated === "boolean" &&
      (problem === null || typeof problem === "string")
      ? { type: "search_results", request_id: request_id as number, results, truncated, problem }
      : null;
  }

  if (value.type === "not_a_mindspace") {
    return typeof value.path === "string" ? { type: "not_a_mindspace", path: value.path } : null;
  }

  if (value.type === "file_confirm") {
    const { action, kind, path, name, old_extension, new_extension, target } = value;
    if (typeof path !== "string" || typeof name !== "string") {
      return null;
    }

    if (action === "delete") {
      return kind === "file" || kind === "folder" ? { type: "file_confirm", action, kind, path, name } : null;
    }

    if (action === "move") {
      return (kind === "file" || kind === "folder") && typeof target === "string"
        ? { type: "file_confirm", action, kind, path, target, name }
        : null;
    }

    return action === "rename" && typeof old_extension === "string" && typeof new_extension === "string"
      ? { type: "file_confirm", action, path, name, old_extension, new_extension }
      : null;
  }

  if (value.type === "git_summary") {
    const { available, branch, changes } = value;
    return typeof available === "boolean" && typeof branch === "string" && Number.isInteger(changes) && (changes as number) >= 0
      ? { type: "git_summary", available, branch, changes: changes as number }
      : null;
  }

  if (value.type === "attachments") {
    const { context_id, attachments } = value;
    return typeof context_id === "string" && Array.isArray(attachments) && attachments.every(isAttachment)
      ? { type: "attachments", context_id, attachments }
      : null;
  }

  if (value.type === "message_confirm") {
    const { context_id, message_id, action, count } = value;
    return typeof context_id === "string" && typeof message_id === "string" && (action === "delete" || action === "regenerate") &&
      Number.isInteger(count) && (count as number) >= 0
      ? { type: "message_confirm", context_id, message_id, action, count: count as number }
      : null;
  }

  if (value.type === "conversation_edit") {
    const { context_id, message_id, text } = value;
    return typeof context_id === "string" && typeof message_id === "string" && typeof text === "string"
      ? { type: "conversation_edit", context_id, message_id, text }
      : null;
  }

  if (value.type === "attachment_confirm") {
    const { context_id, path, name, size_kb } = value;
    return typeof context_id === "string" && typeof path === "string" && typeof name === "string" && Number.isInteger(size_kb)
      ? { type: "attachment_confirm", context_id, path, name, size_kb: size_kb as number }
      : null;
  }

  if (value.type === "confirm_quit") {
    const { unsaved, responding } = value;
    return isStringList(unsaved) && isStringList(responding) ? { type: "confirm_quit", unsaved, responding } : null;
  }

  if (value.type === "confirm_close") {
    const { context_id, reason, title } = value;
    if (typeof context_id !== "string" || (reason !== "unsaved" && reason !== "busy") || typeof title !== "string") {
      return null;
    }

    return { type: "confirm_close", context_id, reason, title };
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

  if (value.type === "terminal") {
    return parseTerminal(value);
  }

  if (value.type === "editor") {
    return parseEditor(value);
  }

  if (value.type === "editor_text") {
    return parseEditorText(value);
  }

  if (value.type === "editor_highlight") {
    return parseEditorHighlight(value);
  }

  if (value.type === "editor_goto") {
    return parseEditorGoto(value);
  }

  if (value.type === "editor_select") {
    const { context_id, line, column, length } = value;
    return typeof context_id === "string" && isCount(line, 1) && isCount(column, 1) && isCount(length, 1)
      ? { type: "editor_select", context_id, line: line as number, column: column as number, length: length as number }
      : null;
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

  if (value.type === "conversation_settings") {
    return parseConversationSettings(value);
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

  const { mindspace, theme, palette, font_size, font_ligatures, language, prompt_markers, tour_due, version, contexts, focused_id, num_columns, current_by_column } = value;
  if (
    typeof mindspace !== "string" ||
    (theme !== "light" && theme !== "dark" && theme !== "system") ||
    !isRecord(palette) ||
    typeof palette.theme !== "string" ||
    !isColours(palette.custom) ||
    !(font_size === null || typeof font_size === "number") ||
    typeof font_ligatures !== "boolean" ||
    !LANGUAGES.some((known) => known === language) ||
    typeof prompt_markers !== "boolean" ||
    typeof tour_due !== "boolean" ||
    !Number.isInteger(version) ||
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
    mindspace,
    theme,
    palette: { theme: palette.theme, custom: palette.custom },
    font_size,
    font_ligatures,
    language: language as Language,
    prompt_markers,
    tour_due,
    version: version as number,
    contexts,
    focused_id,
    num_columns: num_columns as number,
    current_by_column: current_by_column as Record<string, string>,
  };
}
