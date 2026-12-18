import { button } from "./dom.ts";
import { renderNode } from "./preview.ts";
import type { PreviewActions } from "./preview.ts";
import type {
  ConversationEntry,
  ConversationSettings,
  ConversationSettingsMessage,
  ConversationState,
  ToolApproval,
} from "./protocol.ts";
import { SettingsForm } from "./settings-form.ts";

/**
 * What a conversation asks of Humbug when the user acts on it.
 */
export interface ConversationActions {
  /** The backend's WebSocket address, which images are fetched relative to. */
  socketUrl: string;
  /** Follow a link in a message, which Humbug opens in the system's browser. */
  openLink(url: string): void;
  /** Send an action to the conversation: a prompt, an answer to a tool call, or a request to stop. */
  act(action: string, fields?: { text?: string; enabled?: boolean; settings?: ConversationSettings; all?: boolean }): void;
}

/**
 * Return the heading a message is shown under.
 */
export function messageLabel(entry: ConversationEntry): string {
  switch (entry.source) {
    case "user":
      return entry.user_name ? `Prompt from ${entry.user_name}` : "You";

    case "user_queued":
      return "You (queued)";

    case "ai":
      return entry.model ?? "AI";

    case "reasoning":
      return entry.model ? `${entry.model} reasoning` : "Reasoning";

    case "tool_call":
      return "Tool call";

    case "tool_result":
      return "Tool result";

    case "system":
      return entry.error ? "Error" : "Humbug";
  }
}

/**
 * Return a one-line description of a tool call waiting for approval.
 */
export function approvalTitle(approval: ToolApproval): string {
  const name = approval.operation ? `${approval.tool}.${approval.operation}` : approval.tool;
  return approval.destructive ? `${name} wants to make a change that cannot be undone` : `${name} needs your approval`;
}

/**
 * Return true if a scrolled element is showing its end, or near enough that new content should keep it there.
 */
export function isAtEnd(scrollTop: number, clientHeight: number, scrollHeight: number): boolean {
  return scrollHeight - scrollTop - clientHeight < 40;
}

const COLLAPSED_SOURCES: ReadonlySet<string> = new Set(["tool_call", "tool_result"]);

/**
 * A conversation drawn in the window.
 *
 * The pane is drawn once and changed in place as messages arrive, so text the
 * user is typing, and their place in the conversation, survive every update.
 */
export class ConversationPane {
  readonly element: HTMLElement;
  readonly scroller: HTMLElement;
  private readonly list: HTMLElement;
  private readonly footer: HTMLElement;
  private readonly settingsPanel: HTMLElement;
  private readonly modelLabel: HTMLElement;
  private readonly input: HTMLTextAreaElement;
  private readonly sendButton: HTMLButtonElement;
  private readonly stopButton: HTMLButtonElement;
  private readonly messages = new Map<string, HTMLElement>();
  private readonly markdownActions: PreviewActions;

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
    this.scroller.append(this.list);
    this.footer = document.createElement("div");
    this.footer.className = "conversation-footer";

    this.input = document.createElement("textarea");
    this.input.className = "conversation-input";
    this.input.rows = 3;
    this.input.placeholder = "Write a prompt. Press Ctrl+Enter or ⌘+Enter to send.";
    this.input.addEventListener("keydown", (event) => {
      if (event.key === "Enter" && (event.ctrlKey || event.metaKey)) {
        event.preventDefault();
        this.send();
      }
    });
    this.sendButton = button("Send", "primary", () => this.send());
    this.stopButton = button("Stop", "", () => this.actions.act("cancel"));
    const inputRow = document.createElement("div");
    inputRow.className = "conversation-input-row";
    const buttons = document.createElement("div");
    buttons.className = "conversation-buttons";
    buttons.append(this.sendButton, this.stopButton);
    inputRow.append(this.input, buttons);

    this.settingsPanel = document.createElement("div");
    this.settingsPanel.className = "conversation-settings";
    const modelRow = document.createElement("div");
    modelRow.className = "conversation-model";
    this.modelLabel = document.createElement("span");
    modelRow.append(this.modelLabel, button("Settings", "", () => this.actions.act("get_settings")));
    this.element.append(this.scroller, this.footer, this.settingsPanel, modelRow, inputRow);
    this.reset(entries, state);
  }

  /**
   * Draw the whole conversation again, as the server sent it, keeping the prompt being written.
   */
  reset(entries: ConversationEntry[], state: ConversationState): void {
    this.list.replaceChildren();
    this.messages.clear();
    for (const entry of entries) {
      this.update(entry);
    }

    this.setState(state);
  }

  /**
   * Show the conversation's settings for the user to change.
   */
  showSettings(message: ConversationSettingsMessage): void {
    const form = new SettingsForm(message, {
      apply: (settings, all) => this.actions.act("set_settings", { settings, all }),
      close: () => {
        this.settingsPanel.replaceChildren();
        this.input.focus();
      },
    });
    this.settingsPanel.replaceChildren(form.element);
  }

  /**
   * Add a message, or change one already shown, keeping the end in view if it was.
   */
  update(entry: ConversationEntry): void {
    const following = this.isFollowing();
    const drawn = this.drawMessage(entry);
    const existing = this.messages.get(entry.id);
    if (existing === undefined) {
      this.list.append(drawn);
    } else {
      // An open tool call stays open when it is redrawn.
      const wasOpen = existing.querySelector("details")?.open;
      existing.replaceWith(drawn);
      const details = drawn.querySelector("details");
      if (details && wasOpen !== undefined) {
        details.open = wasOpen;
      }
    }

    this.messages.set(entry.id, drawn);
    if (following) {
      this.scrollToEnd();
    }
  }

  /**
   * Show the state of the turn: whether it is in progress, and what it waits on the user for.
   */
  setState(state: ConversationState): void {
    const following = this.isFollowing();
    this.stopButton.hidden = !state.busy;
    this.modelLabel.textContent = state.model;
    this.sendButton.textContent = state.busy ? "Queue" : "Send";
    this.footer.replaceChildren();
    if (state.approval !== null) {
      this.footer.append(this.drawApproval(state.approval));
    }

    if (state.wait !== null) {
      const wait = document.createElement("div");
      wait.className = "conversation-wait";
      wait.append(
        document.createTextNode(`A tool is waiting for ${Math.round(state.wait)} seconds. `),
        button("Stop waiting", "", () => this.actions.act("interrupt_wait")),
      );
      this.footer.append(wait);
    }

    if (state.can_retry) {
      const retry = document.createElement("div");
      retry.className = "conversation-retry";
      retry.append(
        document.createTextNode("The request failed. "),
        button("Retry", "", () => this.actions.act("retry")),
      );
      this.footer.append(retry);
    }

    if (state.busy && state.approval === null && state.wait === null) {
      const working = document.createElement("div");
      working.className = "conversation-working";
      working.textContent = "Working…";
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
    const target = this.messages.get(messageId);
    if (target !== undefined) {
      this.scroller.scrollTop = target.offsetTop - this.list.offsetTop;
    }
  }

  /**
   * Show the end of the conversation.
   */
  scrollToEnd(): void {
    this.scroller.scrollTop = this.scroller.scrollHeight;
  }

  private isFollowing(): boolean {
    return (
      !this.scroller.isConnected ||
      isAtEnd(this.scroller.scrollTop, this.scroller.clientHeight, this.scroller.scrollHeight)
    );
  }

  private send(): void {
    const text = this.input.value.trim();
    if (text === "") {
      return;
    }

    this.actions.act("submit", { text });
    this.input.value = "";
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
    header.textContent = messageLabel(entry);
    const body = document.createElement("div");
    body.className = "message-body markdown";
    body.append(renderNode(entry.tree, this.markdownActions));
    if (COLLAPSED_SOURCES.has(entry.source)) {
      const details = document.createElement("details");
      const summary = document.createElement("summary");
      summary.append(header);
      details.append(summary, body);
      node.append(details);
    } else {
      node.append(header, body);
    }

    return node;
  }

  private drawApproval(approval: ToolApproval): HTMLElement {
    const panel = document.createElement("div");
    panel.className = approval.destructive ? "approval destructive" : "approval";
    const title = document.createElement("div");
    title.className = "approval-title";
    title.textContent = approvalTitle(approval);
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
      button("Approve", "primary", () => this.actions.act("approve")),
      button("Reject", "", () => {
        this.actions.act("reject", { text: this.input.value.trim() });
        this.input.value = "";
      }),
      button("I'm not sure", "", () => this.actions.act("unsure")),
    );
    if (approval.file_change) {
      buttons.append(
        button("Approve all file changes this turn", "", () => {
          this.actions.act("auto_approve", { enabled: true });
          this.actions.act("approve");
        }),
      );
    }

    panel.append(buttons);
    const hint = document.createElement("div");
    hint.className = "approval-hint";
    hint.textContent = "To say why you are rejecting it, write the reason in the prompt box before pressing Reject.";
    panel.append(hint);
    return panel;
  }
}
