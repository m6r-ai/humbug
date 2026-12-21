import { glide } from "./motion.ts";
import { IS_MAC, h } from "./dom.ts";
import { makeButton } from "./ui/button.ts";
import { icon } from "./ui/icons.ts";
import type { IconName } from "./ui/icons.ts";
import { renderNode } from "./preview.ts";
import type { PreviewActions } from "./preview.ts";
import type {
  Attachment,
  ConversationEntry,
  MarkdownNode,
  ConversationSettings,
  ConversationSettingsMessage,
  ConversationState,
  MessageSource,
  ToolApproval,
} from "./protocol.ts";
import { SettingsForm } from "./settings-form.ts";
import { openModal } from "./ui/modal.ts";
import type { Modal } from "./ui/modal.ts";
import { findMatches } from "./find.ts";
import { plural, t } from "./i18n.ts";
import type { FindOptions, FindResult } from "./find.ts";
import type { FindTarget } from "./find-bar.ts";
import { offsetOf, stepTo, visibleRange } from "./virtual-list.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { fileIconFor } from "./file-icons.ts";
import { PATH_DRAG_TYPE } from "./files.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";

/**
 * What a conversation asks of Humbug when the user acts on it.
 */
export interface ConversationActions {
  /** The backend's WebSocket address, which images are fetched relative to. */
  socketUrl: string;
  /** Follow a link in a message, which Humbug opens in the system's browser. */
  openLink(url: string): void;
  /** Send an action to the conversation: a prompt, an answer to a tool call, a file to attach, or a request to stop. */
  act(
    action: string,
    fields?: {
      text?: string;
      enabled?: boolean;
      settings?: ConversationSettings;
      all?: boolean;
      path?: string;
      attachment_id?: string;
      message_id?: string;
      edit_from?: string;
      confirmed?: boolean;
    },
  ): void;
  /** Save a message's Markdown in a file the user chooses: whether it was saved. */
  saveText(name: string, text: string): Promise<boolean>;
  /** Offer a message's text to the system's share menu, or null where the system has none. */
  share: ((text: string) => void) | null;
  /** Tell the user something went as they asked, in a notification. */
  confirm(message: string): void;
  /** Ask the user for a file to attach, with the system's file chooser: its path, or null if none was chosen. */
  chooseFile(): Promise<string | null>;
  /** Return where a file dragged in from the system is, or null if the window cannot tell. */
  pathOfFile(file: File): string | null;
}

/** Something the user can do with a message. */
export type MessageAction = "copy" | "copyText" | "edit" | "regenerate" | "fork" | "save" | "share" | "delete";

/**
 * Return what can be done with a message, in the order its menu lists them, and which of them its toolbar shows.
 *
 * A prompt is copied, edited, forked from and deleted from, as in the Qt
 * desktop; a reply is copied, asked for again and forked after; reasoning is
 * copied.  Each is saved as Markdown, and shared where the system can.
 */
export function messageActions(source: MessageSource, canShare: boolean): { all: MessageAction[]; shown: MessageAction[] } {
  const keeping: MessageAction[] = ["copy", "copyText", "save", ...(canShare ? (["share"] as MessageAction[]) : [])];
  if (source === "user") {
    return { all: ["copy", "copyText", "edit", "fork", "save", ...keeping.slice(3), "delete"], shown: ["copy", "edit", "fork"] };
  }

  if (source === "ai") {
    return { all: ["copy", "copyText", "regenerate", "fork", "save", ...keeping.slice(3)], shown: ["copy", "regenerate"] };
  }

  return source === "reasoning" ? { all: keeping, shown: ["copy"] } : { all: [], shown: [] };
}

/**
 * Return the name a message is offered to be saved as: its first words, or "message.md" if it has none.
 */
export function savedFileName(text: string): string {
  const words = text
    .replace(/[`*_#>\[\]()!~|]/g, " ")
    .split(/\s+/)
    .map((word) => word.replace(/[^\p{L}\p{N}-]/gu, "").toLowerCase())
    .filter((word) => word !== "");
  let name = "";
  for (const word of words) {
    if (name.length + word.length + 1 > 48) {
      break;
    }

    name = name === "" ? word : `${name}-${word}`;
  }

  return `${name || "message"}.md`;
}

/**
 * Return the text of a message's Markdown, as its prompt marker names it.
 */
export function markdownText(node: MarkdownNode): string {
  if (node.kind === "text" || node.kind === "inline_code") {
    return node.text ?? "";
  }

  if (node.kind === "code_block") {
    return `${node.text ?? ""}\n`;
  }

  if (node.kind === "line_break") {
    return "\n";
  }

  const text = node.children.map(markdownText).join("");
  return ["paragraph", "heading", "list_item", "table_row"].includes(node.kind) ? `${text}\n` : text;
}

/**
 * A prompt's marker beside a conversation: the prompt, and how far down the conversation it is, from 0 to 1.
 */
export interface PromptMarker {
  id: string;
  position: number;
  text: string;
}

/**
 * Return a marker for each of the user's prompts, placed where the prompt is in the conversation.
 *
 * @param entries The conversation's messages.
 * @param sizes Each message's height.
 */
export function promptMarkers(entries: ConversationEntry[], sizes: number[]): PromptMarker[] {
  const total = sizes.reduce((sum, height) => sum + height, 0);
  const markers: PromptMarker[] = [];
  let offset = 0;
  entries.forEach((entry, index) => {
    if (entry.shown && entry.source === "user") {
      const text = markdownText(entry.tree).split(/\s+/).filter(Boolean).join(" ");
      markers.push({ id: entry.id, position: total > 0 ? offset / total : 0, text: text.length > 180 ? `${text.slice(0, 180)}…` : text });
    }

    offset += sizes[index] ?? 0;
  });
  return markers;
}

/**
 * Return the prompt the user is reading: the last one that starts at or above the top of the view.
 *
 * @param entries The conversation's messages.
 * @param sizes Each message's height.
 * @param scrollTop How far the view is scrolled.
 */
export function currentPrompt(entries: ConversationEntry[], sizes: number[], scrollTop: number): string | null {
  let current: string | null = null;
  let offset = 0;
  for (let index = 0; index < entries.length; index++) {
    if (offset > scrollTop) {
      break;
    }

    if (entries[index].shown && entries[index].source === "user") {
      current = entries[index].id;
    }

    offset += sizes[index] ?? 0;
  }

  return current ?? entries.find((entry) => entry.shown && entry.source === "user")?.id ?? null;
}

/**
 * Return a size in bytes as the user reads it.
 */
export function sizeLabel(bytes: number): string {
  if (bytes < 1024) {
    return t("{count} B", { count: bytes });
  }

  return bytes < 1024 * 1024 ? t("{count} KB", { count: Math.round(bytes / 1024) }) : t("{count} MB", { count: (bytes / 1024 / 1024).toFixed(1) });
}

/**
 * Return the heading a message is shown under.
 */
export function messageLabel(entry: ConversationEntry): string {
  switch (entry.source) {
    case "user":
      return entry.user_name ? t("Prompt from {name}", { name: entry.user_name }) : t("You");

    case "user_queued":
      return t("You (queued)");

    case "ai":
      return entry.model ?? t("AI");

    case "reasoning":
      return entry.model ? t("{model} reasoning", { model: entry.model }) : t("Reasoning");

    case "tool_call":
      return t("Tool call");

    case "tool_result":
      return t("Tool result");

    case "system":
      return entry.error ? t("Error") : "Humbug";
  }
}

/**
 * Return a one-line description of a tool call waiting for approval.
 */
export function approvalTitle(approval: ToolApproval): string {
  const name = approval.operation ? `${approval.tool}.${approval.operation}` : approval.tool;
  return approval.destructive ? t("{name} wants to make a change that cannot be undone", { name }) : t("{name} needs your approval", { name });
}

/**
 * Return true if a scrolled element is showing its end, or near enough that new content should keep it there.
 */
export function isAtEnd(scrollTop: number, clientHeight: number, scrollHeight: number): boolean {
  return scrollHeight - scrollTop - clientHeight < 40;
}

const COLLAPSED_SOURCES: ReadonlySet<string> = new Set(["tool_call", "tool_result"]);

/** Return how each message action is named on its button, and in the message's menu, and drawn, in the window's language. */
function actionLooks(): Record<MessageAction, { label: string; menuLabel: string; glyph: IconName }> {
  return {
    copy: { label: t("Copy message"), menuLabel: t("Copy"), glyph: "copy" },
    copyText: { label: t("Copy as plain text"), menuLabel: t("Copy as Plain Text"), glyph: "copy" },
    edit: { label: t("Edit this prompt"), menuLabel: t("Edit"), glyph: "pencil" },
    regenerate: { label: t("Ask again for this reply"), menuLabel: t("Ask Again"), glyph: "refresh" },
    fork: { label: t("Fork the conversation here"), menuLabel: t("Fork Conversation Here"), glyph: "branch" },
    save: { label: t("Save as Markdown"), menuLabel: t("Save as Markdown…"), glyph: "download" },
    share: { label: t("Share"), menuLabel: t("Share…"), glyph: "share" },
    delete: { label: t("Delete this prompt and everything after it"), menuLabel: t("Delete From Here"), glyph: "trash" },
  };
}


/** The height a message is taken to have until it has been drawn and measured. */
const ESTIMATED_HEIGHT = 140;
const ESTIMATED_COLLAPSED_HEIGHT = 46;

/** The highlights a find in a conversation marks its matches with, as the window's find bar does. */
const MATCH_HIGHLIGHT = "find-match";
const CURRENT_HIGHLIGHT = "find-current";

/**
 * A find's match in a conversation: the message it is in, and where in that message's text.
 */
interface MessageMatch {
  entry: number;
  start: number;
  end: number;
}

/**
 * A conversation drawn in the window.
 *
 * The pane is drawn once and changed in place as messages arrive, so text the
 * user is typing, and their place in the conversation, survive every update.
 *
 * Only the messages in and near the view are in the page; the space of the
 * rest is held by a spacer above and one below, at the heights the messages
 * were measured at when last drawn, or an estimate until they have been.  The
 * browser's scroll anchoring keeps the user's place as estimates become
 * measurements.  Changes to messages, such as a response being streamed, are
 * gathered and drawn once a frame, and the view follows the end only while
 * the user is at it.
 *
 * Find searches every message, drawn or not, and draws a match's message
 * before showing it.
 *
 * Files are attached to the next prompt with the paperclip, or by dropping
 * them on the prompt from the Files panel or the system; the server reads and
 * keeps them, and says what is attached.  When the mindspace asks for them,
 * a marker for each prompt runs beside the conversation, as in the Qt desktop.
 */
export class ConversationPane implements FindTarget {
  readonly element: HTMLElement;
  readonly scroller: HTMLElement;
  private readonly list: HTMLElement;
  private readonly topSpacer: HTMLElement;
  private readonly bottomSpacer: HTMLElement;
  private entries: ConversationEntry[] = [];
  private readonly positions = new Map<string, number>();
  private readonly heights = new Map<string, number>();
  private readonly drawn = new Map<string, HTMLElement>();
  private readonly openDetails = new Set<string>();
  private readonly pending = new Map<string, ConversationEntry>();
  private readonly texts = new WeakMap<ConversationEntry, string>();
  private readonly resizes: ResizeObserver;
  private following = true;
  private target: string | null = null;
  private stopGlide: () => void = () => undefined;
  private frame: number | null = null;
  private found: MessageMatch[] = [];
  private current = -1;
  private readonly footer: HTMLElement;
  private readonly modelLabel: HTMLElement;
  private readonly input: HTMLTextAreaElement;
  private readonly sendButton: HTMLButtonElement;
  private readonly stopButton: HTMLButtonElement;
  private readonly markdownActions: PreviewActions;
  private readonly attachmentsRow: HTMLElement;
  private attachments: Attachment[] = [];
  private readonly markerRail: HTMLElement;
  private readonly markerButtons = new Map<string, HTMLElement>();
  private markerKey = "";
  private markersShown = false;
  private readonly jumpButton: HTMLButtonElement;
  private busy = false;
  /** The prompt being edited, which sending replaces with everything after it, or null. */
  private editing: string | null = null;
  private readonly editingBar: HTMLElement;

  private readonly actions: ConversationActions;

  constructor(entries: ConversationEntry[], state: ConversationState, actions: ConversationActions) {
    this.actions = actions;
    this.markdownActions = {
      socketUrl: actions.socketUrl,
      openLink: (url) => actions.openLink(url),
      scrollToAnchor: () => undefined,
    };
    this.element = document.createElement("div");
    this.element.className = "conversation";
    this.scroller = document.createElement("div");
    this.scroller.className = "conversation-scroller";
    this.list = document.createElement("div");
    this.list.className = "conversation-messages";
    this.topSpacer = document.createElement("div");
    this.topSpacer.className = "conversation-spacer";
    this.bottomSpacer = document.createElement("div");
    this.bottomSpacer.className = "conversation-spacer";
    this.list.append(this.topSpacer, this.bottomSpacer);
    this.scroller.append(this.list);
    this.scroller.addEventListener("scroll", () => {
      if (this.scroller.isConnected && this.scroller.clientHeight > 0) {
        this.following = isAtEnd(this.scroller.scrollTop, this.scroller.clientHeight, this.scroller.scrollHeight);
      }

      this.schedule();
    });
    this.markerRail = h("nav", { className: "prompt-markers", attributes: { "aria-label": t("Prompt Markers") } });
    this.markerRail.hidden = true;
    this.jumpButton = makeButton({ label: t("Jump to latest"), kind: "secondary", size: "sm", icon: "arrowDown", onClick: () => this.glideToEnd() });
    this.jumpButton.classList.add("conversation-jump");
    this.jumpButton.hidden = true;
    this.resizes = new ResizeObserver((records) => {
      let changed = false;
      for (const record of records) {
        const id = (record.target as HTMLElement).dataset.id;
        const height = (record.target as HTMLElement).offsetHeight;
        if (id !== undefined && height > 0 && this.heights.get(id) !== height) {
          this.heights.set(id, height);
          changed = true;
        }
      }

      if (changed) {
        this.schedule();
      }
    });
    new ResizeObserver(() => this.schedule()).observe(this.scroller);
    this.footer = document.createElement("div");
    this.footer.className = "conversation-footer";

    this.input = document.createElement("textarea");
    this.input.className = "conversation-input";
    this.input.rows = 3;
    this.input.placeholder = t("Ask anything, or describe what you want done");
    this.attachmentsRow = h("div", { className: "conversation-attachments", attributes: { "aria-label": t("Attached files") } });
    this.attachmentsRow.hidden = true;
    this.sendButton = makeButton({ label: t("Send"), kind: "primary", size: "sm", icon: "send", shortcut: IS_MAC ? "⌘Enter" : "Ctrl+Enter", onClick: () => this.submit() });
    this.stopButton = makeButton({ label: t("Stop"), kind: "secondary", size: "sm", icon: "stop", onClick: () => this.actions.act("cancel") });
    const buttons = h("div", { className: "conversation-buttons", children: [this.stopButton, this.sendButton] });

    this.modelLabel = h("span", { className: "conversation-model-name" });
    const modelRow = h("div", {
      className: "conversation-model",
      children: [
        h("span", { className: "conversation-model-chip", children: [icon("sparkle", 14), this.modelLabel] }),
        makeButton({ label: t("Settings"), kind: "ghost", size: "sm", icon: "settings", onClick: () => this.actions.act("get_settings") }),
        makeButton({ label: t("Attach a file"), kind: "ghost", size: "sm", icon: "paperclip", iconOnly: true, onClick: () => void this.chooseAttachment() }),
      ],
    });
    const hint = h("span", { className: "conversation-hint", text: t("{key} to send", { key: IS_MAC ? "⌘Enter" : "Ctrl+Enter" }) });
    const toolbar = h("div", { className: "conversation-toolbar", children: [modelRow, hint, buttons] });
    this.editingBar = h("div", {
      className: "conversation-editing",
      children: [
        icon("pencil", 14),
        h("span", { text: t("Editing a prompt. Sending it replaces it and everything after it.") }),
        makeButton({ label: t("Cancel"), kind: "ghost", size: "sm", onClick: () => this.cancelEdit() }),
      ],
    });
    this.editingBar.hidden = true;
    const composer = h("div", { className: "conversation-composer", children: [this.editingBar, this.attachmentsRow, this.input, toolbar] });
    this.acceptDrops(composer);
    // The prompt grows with what is written, up to the limit its style sets, and then scrolls.
    this.input.addEventListener("input", () => {
      this.input.style.height = "auto";
      this.input.style.height = `${this.input.scrollHeight}px`;
    });
    this.input.addEventListener("keydown", (event) => {
      if (event.key === "Escape" && this.editing !== null) {
        event.preventDefault();
        event.stopPropagation();
        this.cancelEdit();
      }
    });
    this.input.addEventListener("focus", () => composer.classList.add("focused"));
    this.input.addEventListener("blur", () => composer.classList.remove("focused"));
    const inputRow = h("div", { className: "conversation-input-row", children: [composer] });
    const view = h("div", { className: "conversation-view", children: [this.scroller, this.markerRail, this.jumpButton] });
    this.element.append(view, this.footer, inputRow);
    this.reset(entries, state);
  }

  /** Return the name of the model the conversation uses. */
  modelName(): string {
    return this.modelLabel.textContent ?? "";
  }

  /**
   * Show what the server says is attached to the next prompt.
   */
  setAttachments(attachments: Attachment[]): void {
    this.attachments = attachments;
    this.attachmentsRow.hidden = attachments.length === 0;
    this.attachmentsRow.replaceChildren(
      ...attachments.map((attachment) =>
        h("span", {
          className: "conversation-attachment",
          attributes: { title: attachment.name },
          children: [
            fileIcon(fileIconFor(attachment.name), 14),
            h("span", { className: "conversation-attachment-name", text: attachment.name }),
            h("span", { className: "conversation-attachment-size", text: sizeLabel(attachment.size) }),
            makeButton({
              label: t("Remove {name}", { name: attachment.name }),
              kind: "ghost",
              size: "sm",
              icon: "close",
              iconOnly: true,
              onClick: () => this.actions.act("detach", { attachment_id: attachment.id }),
            }),
          ],
        }),
      ),
    );
  }

  /**
   * Show or hide the marker for each prompt beside the conversation.
   */
  setPromptMarkers(shown: boolean): void {
    this.markersShown = shown;
    this.markerRail.hidden = !shown;
    this.element.classList.toggle("with-prompt-markers", shown);
    this.markerKey = "";
    this.schedule();
  }

  /** Ask the user for a file, with the system's chooser, and attach it to the next prompt. */
  private async chooseAttachment(): Promise<void> {
    const path = await this.actions.chooseFile();
    if (path !== null) {
      this.actions.act("attach", { path });
    }

    this.input.focus();
  }

  /**
   * Attach what is dropped on the prompt: files from the Files panel, or from the system.
   */
  private acceptDrops(target: HTMLElement): void {
    const accepts = (event: DragEvent): boolean =>
      event.dataTransfer !== null && (event.dataTransfer.types.includes(PATH_DRAG_TYPE) || event.dataTransfer.types.includes("Files"));
    target.addEventListener("dragover", (event) => {
      if (accepts(event)) {
        event.preventDefault();
        event.dataTransfer!.dropEffect = "copy";
        target.classList.add("drop-target");
      }
    });
    target.addEventListener("dragleave", (event) => {
      if (!(event.relatedTarget instanceof Node) || !target.contains(event.relatedTarget)) {
        target.classList.remove("drop-target");
      }
    });
    target.addEventListener("drop", (event) => {
      target.classList.remove("drop-target");
      if (!accepts(event)) {
        return;
      }

      event.preventDefault();
      const dragged = event.dataTransfer!.getData(PATH_DRAG_TYPE);
      const paths = dragged !== ""
        ? [dragged]
        : [...event.dataTransfer!.files].map((file) => this.actions.pathOfFile(file)).filter((path): path is string => path !== null && path !== "");
      for (const path of paths) {
        this.actions.act("attach", { path });
      }

      this.input.focus();
    });
  }

  /** Draw a marker for each prompt, where it is in the conversation, and mark the one being read. */
  private drawMarkers(sizes: number[]): void {
    if (!this.markersShown) {
      return;
    }

    const markers = promptMarkers(this.entries, sizes);
    const key = markers.map((marker) => `${marker.id}:${marker.position.toFixed(4)}:${marker.text.length}`).join("|");
    if (key !== this.markerKey) {
      this.markerKey = key;
      this.markerButtons.clear();
      this.markerRail.replaceChildren(
        ...markers.map((marker) => {
          const button = h("button", {
            className: "prompt-marker",
            attributes: { type: "button", title: marker.text, "aria-label": marker.text || t("Prompt") },
          });
          button.style.insetBlockStart = `${(marker.position * 100).toFixed(3)}%`;
          button.addEventListener("click", () => this.glideToMessage(marker.id));
          this.markerButtons.set(marker.id, button);
          return button;
        }),
      );
    }

    const current = currentPrompt(this.entries, sizes, this.scroller.scrollTop);
    for (const [id, button] of this.markerButtons) {
      button.classList.toggle("active", id === current);
    }
  }

  /**
   * Draw the whole conversation again, as the server sent it, keeping the prompt being written.
   */
  reset(entries: ConversationEntry[], state: ConversationState): void {
    for (const node of this.drawn.values()) {
      this.resizes.unobserve(node);
      node.remove();
    }

    this.drawn.clear();
    this.pending.clear();
    this.entries = [...entries];
    this.positions.clear();
    this.entries.forEach((entry, index) => this.positions.set(entry.id, index));
    if (this.editing !== null && !this.positions.has(this.editing)) {
      this.endEdit();
    }

    this.layout();
    this.setState(state);
  }

  /**
   * Put a prompt back in the input to be changed, with the files attached to it, which the server sends.
   *
   * Nothing is taken from the conversation until the edit is sent: the prompt
   * and what follows it are only marked as what sending would replace.
   */
  beginEdit(messageId: string, text: string): void {
    this.editing = messageId;
    this.editingBar.hidden = false;
    this.input.value = text;
    this.input.dispatchEvent(new Event("input"));
    this.markEditing();
    this.input.focus();
    this.input.setSelectionRange(text.length, text.length);
  }

  /** Stop editing a prompt, leaving the conversation as it is and the input empty. */
  cancelEdit(): void {
    if (this.editing === null) {
      return;
    }

    this.actions.act("cancel_edit");
    this.endEdit();
    this.input.value = "";
    this.input.style.height = "";
    this.input.focus();
  }

  private endEdit(): void {
    this.editing = null;
    this.editingBar.hidden = true;
    this.markEditing();
  }

  /** Mark the prompt being edited, and the messages after it that sending the edit would replace. */
  private markEditing(): void {
    const from = this.editing === null ? undefined : this.positions.get(this.editing);
    for (const [id, node] of this.drawn) {
      const index = this.positions.get(id) ?? -1;
      node.classList.toggle("being-edited", from !== undefined && index === from);
      node.classList.toggle("pending-removal", from !== undefined && index > from);
    }
  }

  /**
   * Show the conversation's settings for the user to change.
   */
  showSettings(message: ConversationSettingsMessage): void {
    let modal: Modal | null = null;
    const footer = document.createElement("div");
    footer.className = "hb-modal-buttons";
    const form = new SettingsForm(message, {
      apply: (settings, all) => this.actions.act("set_settings", { settings, all }),
      close: () => modal?.close(),
      footer,
    });
    modal = openModal({ title: t("Conversation Settings"), icon: "sparkle", body: form.element, footer: [footer], onClose: () => this.input.focus() });
  }

  /**
   * Add a message, or change one already shown, keeping the end in view if it was.
   */
  update(entry: ConversationEntry): void {
    this.pending.set(entry.id, entry);
    this.schedule();
  }

  /**
   * Show the state of the turn: whether it is in progress, and what it waits on the user for.
   */
  setState(state: ConversationState): void {
    const following = this.following;
    this.busy = state.busy;
    this.stopButton.hidden = !state.busy;
    this.modelLabel.textContent = state.model;
    const sendLabel = this.sendButton.querySelector(".hb-button-label");
    if (sendLabel !== null) {
      sendLabel.textContent = state.busy ? t("Queue") : t("Send");
    }

    this.footer.replaceChildren();
    if (state.approval !== null) {
      this.footer.append(this.drawApproval(state.approval));
    }

    if (state.wait !== null) {
      const wait = document.createElement("div");
      wait.className = "conversation-wait";
      wait.append(
        icon("journal", 14),
        h("span", { text: plural(Math.round(state.wait), "A tool is waiting for {count} second.", "A tool is waiting for {count} seconds.") }),
        makeButton({ label: t("Stop waiting"), kind: "secondary", size: "sm", onClick: () => this.actions.act("interrupt_wait") }),
      );
      this.footer.append(wait);
    }

    if (state.can_retry) {
      const retry = document.createElement("div");
      retry.className = "conversation-retry";
      retry.append(
        icon("error", 14),
        h("span", { text: t("The request failed.") }),
        makeButton({ label: t("Retry"), kind: "secondary", size: "sm", onClick: () => this.actions.act("retry") }),
      );
      this.footer.append(retry);
    }

    if (state.busy && state.approval === null && state.wait === null) {
      const working = document.createElement("div");
      working.className = "conversation-working";
      working.append(h("span", { className: "conversation-dots", children: [h("span"), h("span"), h("span")] }), h("span", { text: t("Working…") }));
      this.footer.append(working);
    }

    if (following) {
      this.scrollToEnd();
    }
  }

  /**
   * Bring a message into view.
   */
  scrollToMessage(messageId: string): void {
    const index = this.positions.get(messageId);
    if (index === undefined) {
      return;
    }

    this.stopGlide();
    this.following = false;
    this.target = messageId;
    this.scroller.scrollTop = offsetOf(this.sizes(), index);
    this.layout();
  }

  /**
   * Scroll smoothly to a message, then settle on its start exactly, since messages drawn on the way are measured.
   *
   * With reduced motion asked for, the message is shown at once.
   */
  glideToMessage(messageId: string): void {
    const index = this.positions.get(messageId);
    if (index === undefined) {
      return;
    }

    this.following = false;
    this.target = null;
    this.stopGlide();
    // Once there, the message is in view; scrolling to it then corrects only what measuring moved.
    this.stopGlide = glide(this.scroller, offsetOf(this.sizes(), index), () => this.scrollToMessage(messageId));
  }

  /**
   * Scroll smoothly to the end of the conversation, then keep showing it as messages arrive.
   */
  glideToEnd(): void {
    this.following = false;
    this.target = null;
    this.stopGlide();
    const end = this.sizes().reduce((sum, height) => sum + height, 0);
    this.stopGlide = glide(this.scroller, Math.max(0, end - this.scroller.clientHeight), () => this.scrollToEnd());
  }

  /**
   * Bring the start of the next or previous message to the top of the view.
   */
  stepMessage(direction: 1 | -1): void {
    const index = stepTo(this.sizes(), this.scroller.scrollTop, direction);
    if (index !== null) {
      this.glideToMessage(this.entries[index].id);
    }
  }

  /**
   * Show the end of the conversation, and keep showing it as messages arrive.
   */
  scrollToEnd(): void {
    this.stopGlide();
    this.following = true;
    this.target = null;
    this.layout();
  }

  /** Find a query in every message, marking the matches in those drawn. */
  search(query: string, options: FindOptions): FindResult {
    this.flush();
    const starts: number[] = [];
    let text = "";
    this.entries.forEach((entry, index) => {
      starts[index] = text.length;
      text += `${entry.shown ? this.textOf(entry) : ""}\n`;
    });
    const result = findMatches(text, query, options);
    this.found = [];
    const matches: [number, number][] = [];
    let entry = 0;
    for (const [start, end] of result.matches) {
      while (entry + 1 < this.entries.length && starts[entry + 1] <= start) {
        entry++;
      }

      // A match that runs from one message into the next is not one the user can be shown.
      const messageEnd = starts[entry] + this.textOf(this.entries[entry]).length;
      if (end <= messageEnd) {
        this.found.push({ entry, start: start - starts[entry], end: end - starts[entry] });
        matches.push([start, end]);
      }
    }

    this.current = -1;
    this.drawFindMarks();
    return { matches, problem: result.problem };
  }

  /** Return where a find starts from: the start of the match last shown, or the top of the view. */
  position(): number {
    if (this.current !== -1) {
      return this.matchStart(this.current);
    }

    const { first } = visibleRange(this.sizes(), this.scroller.scrollTop, 0);
    let offset = 0;
    for (let index = 0; index < first && index < this.entries.length; index++) {
      offset += (this.entries[index].shown ? this.textOf(this.entries[index]).length : 0) + 1;
    }

    return offset;
  }

  /** Make a match the current one: draw its message, and bring the match into the middle of the view. */
  show(index: number): void {
    this.current = index;
    const from = this.scroller.scrollTop;
    this.placeMatch(index);
    const to = this.scroller.scrollTop;
    if (Math.abs(to - from) >= 1) {
      // Where the match goes is found by drawing it there; the view then glides there from where it was.
      this.scroller.scrollTop = from;
      this.stopGlide = glide(this.scroller, to, () => this.placeMatch(index));
    }
  }

  /** Draw a match's message, and put the match in the middle of the view at once. */
  private placeMatch(index: number): void {
    const match = this.found[index];
    const entry = this.entries[match.entry];
    this.scrollToMessage(entry.id);
    const range = this.rangeOf(match);
    this.drawFindMarks();
    if (range !== null) {
      const box = range.getBoundingClientRect();
      const view = this.scroller.getBoundingClientRect();
      this.scroller.scrollTop += box.top - view.top - this.scroller.clientHeight / 2;
    }
  }

  /** Stop marking a find's matches. */
  clear(): void {
    this.found = [];
    this.current = -1;
    if (canHighlight()) {
      CSS.highlights.delete(MATCH_HIGHLIGHT);
      CSS.highlights.delete(CURRENT_HIGHLIGHT);
    }
  }

  private matchStart(index: number): number {
    const match = this.found[index];
    let offset = 0;
    for (let each = 0; each < match.entry; each++) {
      offset += (this.entries[each].shown ? this.textOf(this.entries[each]).length : 0) + 1;
    }

    return offset + match.start;
  }

  /**
   * Return a message's text as find searches it: what its drawing shows, without buttons' labels.
   */
  private textOf(entry: ConversationEntry): string {
    let text = this.texts.get(entry);
    if (text === undefined) {
      text = textNodes(this.drawMessage(entry))
        .map((node) => node.data)
        .join("");
      this.texts.set(entry, text);
    }

    return text;
  }

  /** Return a match's place in the page, if its message is drawn. */
  private rangeOf(match: MessageMatch): Range | null {
    const node = this.drawn.get(this.entries[match.entry].id);
    if (node === undefined) {
      return null;
    }

    const nodes = textNodes(node);
    const range = document.createRange();
    let offset = 0;
    let started = false;
    for (const text of nodes) {
      const next = offset + text.data.length;
      if (!started && match.start < next) {
        range.setStart(text, match.start - offset);
        started = true;
      }

      if (started && match.end <= next) {
        range.setEnd(text, match.end - offset);
        return range;
      }

      offset = next;
    }

    return null;
  }

  private drawFindMarks(): void {
    if (!canHighlight()) {
      return;
    }

    const ranges: Range[] = [];
    let current: Range | null = null;
    this.found.forEach((match, index) => {
      if (this.drawn.has(this.entries[match.entry].id)) {
        const range = this.rangeOf(match);
        if (range !== null) {
          ranges.push(range);
          current = index === this.current ? range : current;
        }
      }
    });
    if (this.found.length === 0) {
      return;
    }

    CSS.highlights.set(MATCH_HIGHLIGHT, new Highlight(...ranges));
    if (current !== null) {
      CSS.highlights.set(CURRENT_HIGHLIGHT, new Highlight(current));
    } else {
      CSS.highlights.delete(CURRENT_HIGHLIGHT);
    }
  }

  /** Return each message's height: measured, estimated, or 0 for one that is not shown. */
  private sizes(): number[] {
    return this.entries.map((entry) => {
      if (!entry.shown) {
        return 0;
      }

      return this.heights.get(entry.id) ?? (COLLAPSED_SOURCES.has(entry.source) ? ESTIMATED_COLLAPSED_HEIGHT : ESTIMATED_HEIGHT);
    });
  }

  private schedule(): void {
    if (this.frame === null) {
      this.frame = requestAnimationFrame(() => {
        this.frame = null;
        this.layout();
      });
    }
  }

  /** Take the message changes gathered since the last frame. */
  private flush(): void {
    for (const entry of this.pending.values()) {
      const index = this.positions.get(entry.id);
      if (index === undefined) {
        this.positions.set(entry.id, this.entries.length);
        this.entries.push(entry);
      } else {
        this.entries[index] = entry;
        const node = this.drawn.get(entry.id);
        if (node !== undefined) {
          node.replaceChildren(this.drawMessage(entry));
        }
      }
    }

    this.pending.clear();
  }

  /**
   * Draw the messages in and near the view, and only those, then hold the user's place or the end.
   */
  private layout(): void {
    this.flush();
    if (!this.scroller.isConnected || this.scroller.clientHeight === 0) {
      return;
    }

    for (let pass = 0; pass < 3; pass++) {
      const sizes = this.sizes();
      if (this.following) {
        this.scroller.scrollTop = sizes.reduce((sum, height) => sum + height, 0);
      } else if (this.target !== null) {
        const index = this.positions.get(this.target);
        if (index !== undefined) {
          this.scroller.scrollTop = offsetOf(sizes, index);
        }
      }

      const range = visibleRange(sizes, this.scroller.scrollTop, this.scroller.clientHeight);
      this.draw(range.first, range.end);
      this.topSpacer.style.height = `${range.before}px`;
      this.bottomSpacer.style.height = `${range.after}px`;

      // Drawing measures what it drew; a measurement that differs from its estimate moves what follows it.
      let settled = true;
      for (const [id, node] of this.drawn) {
        const height = node.offsetHeight;
        if (height > 0 && this.heights.get(id) !== height) {
          this.heights.set(id, height);
          settled = false;
        }
      }

      if (settled) {
        break;
      }
    }

    if (this.following) {
      this.scroller.scrollTop = this.scroller.scrollHeight;
    } else if (this.target !== null) {
      const node = this.drawn.get(this.target);
      if (node !== undefined) {
        this.scroller.scrollTop += node.getBoundingClientRect().top - this.scroller.getBoundingClientRect().top;
      }

      this.target = null;
    }

    this.jumpButton.hidden = this.following || isAtEnd(this.scroller.scrollTop, this.scroller.clientHeight, this.scroller.scrollHeight);
    this.drawMarkers(this.sizes());
    this.drawFindMarks();
  }

  /** Put the messages from first to before end in the page, in order, and take the others out. */
  private draw(first: number, end: number): void {
    const wanted = new Set<string>();
    for (let index = first; index < end; index++) {
      if (this.entries[index].shown) {
        wanted.add(this.entries[index].id);
      }
    }

    for (const [id, node] of this.drawn) {
      if (!wanted.has(id)) {
        this.resizes.unobserve(node);
        node.remove();
        this.drawn.delete(id);
      }
    }

    let before: Element = this.topSpacer;
    for (let index = first; index < end; index++) {
      const entry = this.entries[index];
      if (!entry.shown) {
        continue;
      }

      let node = this.drawn.get(entry.id);
      if (node === undefined) {
        node = document.createElement("div");
        node.className = "message-slot";
        node.dataset.id = entry.id;
        node.append(this.drawMessage(entry));
        this.drawn.set(entry.id, node);
        if (this.editing !== null) {
          const from = this.positions.get(this.editing) ?? Infinity;
          node.classList.toggle("being-edited", index === from);
          node.classList.toggle("pending-removal", index > from);
        }

        this.resizes.observe(node);
      }

      if (before.nextSibling !== node) {
        before.after(node);
      }

      before = node;
    }
  }

  /**
   * Send the prompt written in the input, if there is one.
   */
  submit(): void {
    const text = this.input.value.trim();
    if (text === "" && this.attachments.length === 0) {
      return;
    }

    if (this.editing !== null) {
      this.actions.act("submit", { text, edit_from: this.editing });
      this.endEdit();
    } else {
      this.actions.act("submit", { text });
    }

    this.input.value = "";
    this.input.style.height = "";
    this.scrollToEnd();
  }

  private drawMessage(entry: ConversationEntry): HTMLElement {
    const node = document.createElement("article");
    node.className = `message message-${entry.source}`;
    node.hidden = !entry.shown;
    if (entry.error) {
      node.classList.add("message-error");
    }

    if (!entry.completed) {
      node.classList.add("message-streaming");
    }

    const header = document.createElement("header");
    header.className = "message-header";
    header.append(messageAvatar(entry), h("span", { className: "message-author", text: messageLabel(entry) }));
    const body = document.createElement("div");
    body.className = "message-body markdown";
    body.append(renderNode(entry.tree, this.markdownActions));
    addCodeCopyButtons(body);
    if (entry.attachments.length > 0) {
      body.append(
        h("div", {
          className: "message-attachments",
          children: entry.attachments.map((name) =>
            h("span", { className: "conversation-attachment", children: [fileIcon(fileIconFor(name), 14), h("span", { className: "conversation-attachment-name", text: name })] }),
          ),
        }),
      );
    }

    const { all, shown } = messageActions(entry.source, this.actions.share !== null);
    if (all.length > 0 && entry.completed) {
      const more = makeButton({ label: t("More actions"), kind: "ghost", size: "sm", icon: "more", iconOnly: true, onClick: () => undefined });
      more.addEventListener("click", (event) => {
        const box = more.getBoundingClientRect();
        showMenu(new MouseEvent("click", { clientX: box.left, clientY: box.bottom + 4 }), this.messageMenu(entry, all, null));
        event.stopPropagation();
      });
      header.append(
        h("span", {
          className: "message-actions",
          children: [
            ...shown.map((action) => {
              const { label, glyph } = actionLooks()[action];
              const button = makeButton({ label, kind: "ghost", size: "sm", icon: glyph, iconOnly: true, onClick: () => this.runAction(entry, action) });
              button.disabled = action === "regenerate" && this.busy;
              return button;
            }),
            more,
          ],
        }),
      );
      node.addEventListener("contextmenu", (event) => {
        const selection = window.getSelection();
        const selected = selection !== null && !selection.isCollapsed && node.contains(selection.anchorNode) ? selection.toString() : null;
        showMenu(event, this.messageMenu(entry, all, selected));
      });
    }
    if (COLLAPSED_SOURCES.has(entry.source)) {
      const details = document.createElement("details");
      // An open tool call stays open when it is drawn again.
      details.open = this.openDetails.has(entry.id);
      details.addEventListener("toggle", () => {
        if (details.open) {
          this.openDetails.add(entry.id);
        } else {
          this.openDetails.delete(entry.id);
        }
      });
      const summary = document.createElement("summary");
      summary.append(header);
      details.append(summary, body);
      node.append(details);
    } else {
      node.append(header, body);
    }

    return node;
  }

  /** Return a message's menu: what can be done with it, and copying what is selected in it, if anything is. */
  private messageMenu(entry: ConversationEntry, actions: MessageAction[], selected: string | null): (MenuItem | "separator")[] {
    const items: (MenuItem | "separator")[] = [];
    if (selected !== null && selected.trim() !== "") {
      items.push({ label: t("Copy Selection"), action: () => void this.copyText(selected) }, "separator");
    }

    actions.forEach((action, index) => {
      // Deleting stands apart from the rest, and so does what keeps or shares a message.
      if (index > 0 && (action === "delete" || action === "save")) {
        items.push("separator");
      }

      items.push({
        label: actionLooks()[action].menuLabel,
        action: action === "regenerate" && this.busy ? null : () => this.runAction(entry, action),
      });
    });
    return items;
  }

  /** Put text on the clipboard, saying so. */
  private async copyText(text: string): Promise<void> {
    await navigator.clipboard.writeText(text);
    this.actions.confirm(t("Copied."));
  }

  /** Do something with a message. */
  private runAction(entry: ConversationEntry, action: MessageAction): void {
    const text = entry.text !== "" ? entry.text : markdownText(entry.tree).trim();
    switch (action) {
      case "copy":
        void this.copyText(text);
        return;

      case "copyText":
        void this.copyText(markdownText(entry.tree).trim());
        return;

      case "save":
        void this.actions.saveText(savedFileName(text), text).then((saved) => {
          if (saved) {
            this.actions.confirm(t("Message saved."));
          }
        });
        return;

      case "share":
        this.actions.share?.(text);
        return;

      default:
        this.actions.act(action, { message_id: entry.id });
    }
  }

  private drawApproval(approval: ToolApproval): HTMLElement {
    const panel = document.createElement("div");
    panel.className = approval.destructive ? "approval destructive" : "approval";
    const title = document.createElement("div");
    title.className = "approval-title";
    title.append(icon(approval.destructive ? "warning" : "info", 16), h("span", { text: approvalTitle(approval) }));
    const reason = document.createElement("div");
    reason.className = "approval-reason";
    reason.textContent = approval.reason;
    panel.append(title, reason);
    if (approval.context) {
      const context = document.createElement("pre");
      context.className = "approval-context";
      context.textContent = approval.context;
      panel.append(context);
    }

    const buttons = document.createElement("div");
    buttons.className = "approval-buttons";
    buttons.append(
      makeButton({ label: t("Approve"), kind: approval.destructive ? "danger" : "primary", size: "sm", icon: "check", onClick: () => this.actions.act("approve") }),
      makeButton({
        label: t("Reject"),
        kind: "secondary",
        size: "sm",
        onClick: () => {
          this.actions.act("reject", { text: this.input.value.trim() });
          this.input.value = "";
          this.input.style.height = "";
        },
      }),
      makeButton({ label: t("I'm not sure"), kind: "ghost", size: "sm", onClick: () => this.actions.act("unsure") }),
    );
    if (approval.file_change) {
      buttons.append(
        makeButton({
          label: t("Approve all file changes this turn"),
          kind: "ghost",
          size: "sm",
          onClick: () => {
            this.actions.act("auto_approve", { enabled: true });
            this.actions.act("approve");
          },
        }),
      );
    }

    panel.append(buttons);
    const hint = document.createElement("div");
    hint.className = "approval-hint";
    hint.textContent = t("To say why you are rejecting it, write the reason in the prompt box before pressing Reject.");
    panel.append(hint);
    return panel;
  }
}

const AVATAR_ICONS: Record<ConversationEntry["source"], IconName> = {
  user: "conversations",
  user_queued: "conversations",
  ai: "sparkle",
  reasoning: "sparkle",
  tool_call: "terminal",
  tool_result: "check",
  system: "info",
};

/**
 * Return the mark beside a message's author: who or what wrote it.
 */
function messageAvatar(entry: ConversationEntry): HTMLElement {
  const name = entry.source === "system" && entry.error ? "error" : AVATAR_ICONS[entry.source];
  return h("span", { className: "message-avatar", attributes: { "aria-hidden": "true" }, children: [icon(name, 14)] });
}

/**
 * Give each code block in a message a button that copies its code.
 */
function addCodeCopyButtons(body: HTMLElement): void {
  for (const block of body.querySelectorAll("pre")) {
    const code = block.querySelector("code");
    if (code === null) {
      continue;
    }

    const copy = makeButton({ label: t("Copy code"), kind: "ghost", size: "sm", icon: "copy", iconOnly: true, onClick: () => void navigator.clipboard.writeText(code.textContent ?? "") });
    copy.classList.add("code-copy");
    block.classList.add("with-copy");
    block.append(copy);
  }
}

/**
 * Return whether the browser can mark text without changing the page.
 */
function canHighlight(): boolean {
  return typeof Highlight !== "undefined" && typeof CSS !== "undefined" && "highlights" in CSS;
}

/**
 * Return the text in an element that find searches: all of it but buttons' labels.
 */
function textNodes(root: HTMLElement): Text[] {
  const nodes: Text[] = [];
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, {
    acceptNode: (node) => (node.parentElement?.closest("button, select, option") ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT),
  });
  for (let node = walker.nextNode(); node !== null; node = walker.nextNode()) {
    nodes.push(node as Text);
  }

  return nodes;
}
