import { lastAtOrBefore } from "./address.ts";
import { confirmClose } from "./confirm.ts";
import { ConversationPane } from "./conversation.ts";
import { EditorPane } from "./editor.ts";
import { TerminalPane } from "./terminal.ts";
import { firstChangeRow, rowForLine } from "./diff.ts";
import { button } from "./dom.ts";
import { FilesPanel } from "./files-panel.ts";
import { showMenu } from "./menu.ts";
import type { MenuItem } from "./menu.ts";
import { tabMoves } from "./tab-moves.ts";
import { arrangeColumns, contextsToShow } from "./layout.ts";
import type { Column } from "./layout.ts";
import { normalizeAnchor, renderPreview } from "./preview.ts";
import { parseServerMessage } from "./protocol.ts";
import type {
  ContextSummary,
  ConversationMessage,
  DiffMessage,
  DiffRow,
  EditorMessage,
  LayoutMessage,
  PreviewMessage,
  TerminalMessage,
} from "./protocol.ts";

declare global {
  interface Window {
    /** The backend's address, with its token, set by the window before the page loads. */
    __HUMBUG_UI_URL__?: string;
  }
}

type Placement = "top" | "center" | "bottom";

/**
 * A context's content as the server last sent it, and the element that draws it.
 *
 * The element is kept while the context is open, so switching tabs keeps its
 * place.  Taking an element out of the page loses its scroll position, so the
 * position is noted before each redraw and put back after, unless a scroll is
 * waiting to be made, which waits until the element is in the page.
 */
interface ContentView {
  element: HTMLElement;
  scroller: HTMLElement;
  scrollTop: number;
  pending: (() => void) | null;
  rows: DiffRow[];
}

const app = document.querySelector<HTMLDivElement>("#app")!;
const picked = new Map<number, string>();
const views = new Map<string, ContentView>();
const conversations = new Map<string, ConversationPane>();
const editors = new Map<string, EditorPane>();
const terminals = new Map<string, TerminalPane>();
let layout: LayoutMessage | null = null;
let socket: WebSocket | null = null;
let socketUrl = "";
let shownIds = "";
let errorTimer: number | undefined;

const filesPanel = new FilesPanel({
  listFolders: (paths) => send({ type: "list_folders", paths }),
  open: (path, contextType, ephemeral) => send({ type: "open_path", path, context_type: contextType, ephemeral }),
});
const workspace = document.createElement("div");
workspace.className = "workspace";
const notice = document.createElement("div");
notice.className = "notice";
notice.setAttribute("role", "alert");

function element<K extends keyof HTMLElementTagNameMap>(tag: K, className: string, text?: string): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  node.className = className;
  if (text !== undefined) {
    node.textContent = text;
  }

  return node;
}

function showStatus(text: string): void {
  app.replaceChildren(element("div", "status", text));
}

/**
 * Show the window's parts: the sidebar, with its actions and the Files panel, beside the columns of tabs.
 */
function showWorkspace(): void {
  const sidebar = element("div", "sidebar");
  const actions = element("div", "sidebar-actions");
  actions.append(
    button("New Conversation", "", () => send({ type: "new_tab", context_type: "conversation" })),
    button("New Terminal", "", () => send({ type: "new_tab", context_type: "terminal" })),
  );
  sidebar.append(actions, filesPanel.element);
  app.replaceChildren(sidebar, workspace, notice);
}

/**
 * Tell the user something Humbug could not do, for a few seconds.
 */
function showError(text: string): void {
  notice.textContent = text;
  notice.classList.add("shown");
  window.clearTimeout(errorTimer);
  errorTimer = window.setTimeout(() => notice.classList.remove("shown"), 6000);
}

function closeTab(contextId: string): void {
  send({ type: "close_tab", context_id: contextId });
}

function tabMenu(tab: ContextSummary, column: Column, columnCount: number): MenuItem[] {
  const moves = tabMoves(column.index, columnCount, column.tabs.length);
  const move = (target: number | null): (() => void) | null =>
    target === null ? null : () => send({ type: "move_tab", context_id: tab.context_id, column: target });
  const items: MenuItem[] = [
    { label: "Move to Column on the Left", action: move(moves.left) },
    { label: "Move to Column on the Right", action: move(moves.right) },
    { label: "Move to New Column", action: move(moves.newColumn) },
  ];
  if (tab.is_ephemeral) {
    items.push({ label: "Keep Open", action: () => send({ type: "keep_tab", context_id: tab.context_id }) });
  }

  items.push({ label: "Close", action: () => closeTab(tab.context_id) });
  return items;
}

function send(message: object): void {
  if (socket !== null && socket.readyState === WebSocket.OPEN) {
    socket.send(JSON.stringify(message));
  }
}

function tabLabel(tab: ContextSummary): string {
  return tab.is_modified ? `${tab.title} ●` : tab.title;
}

function lineNumber(line: number | null): string {
  return line === null ? "" : String(line);
}

/**
 * Scroll a view so that one of its elements sits at the top, centre or bottom.
 */
function scrollToElement(container: HTMLElement, target: Element, placement: Placement): void {
  const offset = target.getBoundingClientRect().top - container.getBoundingClientRect().top + container.scrollTop;
  const height = target.getBoundingClientRect().height;
  const room = container.clientHeight - height;
  const top = placement === "top" ? offset : placement === "bottom" ? offset - room : offset - room / 2;
  container.scrollTop = Math.max(0, top);
}

/**
 * Make a scroll now if the view is in the page, or when it next is.
 */
function scrollWhenShown(view: ContentView, scroll: () => void): void {
  view.pending = scroll;
  if (view.scroller.isConnected) {
    scroll();
    view.pending = null;
  }
}

/**
 * Keep a context's new content, holding the place of what it replaces.
 *
 * The first content to arrive is scrolled by first instead.
 */
function keepView(contextId: string, view: ContentView, first: () => void): void {
  const previous = views.get(contextId);
  if (previous === undefined) {
    view.pending = first;
  } else {
    view.scrollTop = previous.scroller.isConnected ? previous.scroller.scrollTop : previous.scrollTop;
    view.pending = previous.pending;
  }

  views.set(contextId, view);
  render();
}

function renderDiffRows(message: DiffMessage): HTMLElement {
  const container = element("div", "diff");
  if (message.message !== null) {
    container.classList.add("diff-message");
    container.textContent = message.message;
    return container;
  }

  const grid = element("div", "diff-grid");
  for (const [type, leftText, rightText, leftLine, rightLine] of message.rows) {
    const row = element("div", `diff-row ${type}`);
    const leftEmpty = type === "added";
    const rightEmpty = type === "removed";
    row.append(
      element("span", "diff-line-number", lineNumber(leftLine)),
      element("span", leftEmpty ? "diff-text left empty" : "diff-text left", leftText),
      element("span", "diff-line-number", lineNumber(rightLine)),
      element("span", rightEmpty ? "diff-text right empty" : "diff-text right", rightText),
    );
    grid.append(row);
  }

  container.append(grid);
  return container;
}

function scrollToDiffRow(view: ContentView, index: number): void {
  // A row is laid out by the grid and has no box of its own, so its first cell
  // gives its position within the diff.
  const cell = view.element.firstElementChild?.children[index]?.firstElementChild;
  if (cell) {
    scrollToElement(view.element, cell, "center");
  }
}

function onDiff(message: DiffMessage): void {
  const element = renderDiffRows(message);
  const view: ContentView = { element, scroller: element, scrollTop: 0, pending: null, rows: message.rows };

  // A diff opens at the line it was opened at, or at its first change.
  const row = message.initial_line !== null ? rowForLine(message.rows, message.initial_line) : firstChangeRow(message.rows);
  keepView(message.context_id, view, () => scrollToDiffRow(view, row));
}

function scrollPreviewToLine(view: ContentView, line: number): void {
  const source = view.element.querySelector("[data-source]");
  if (source === null) {
    return;
  }

  // Lines in the content are 0-based; lines asked for are 1-based.
  const lined = [...source.querySelectorAll<HTMLElement>("[data-line]")];
  const index = lastAtOrBefore(lined.map((node) => Number(node.dataset.line)), line - 1);
  scrollToElement(view.element, lined[Math.max(index, 0)] ?? source, "center");
}

function scrollPreviewToAnchor(contextId: string, anchor: string): void {
  const view = views.get(contextId);
  const heading =
    view?.element.querySelector(`[data-anchor="${CSS.escape(anchor)}"]`) ??
    view?.element.querySelector(`[data-anchor="${CSS.escape(normalizeAnchor(anchor))}"]`);
  if (view !== undefined && heading) {
    scrollToElement(view.element, heading, "top");
  }
}

function onPreview(message: PreviewMessage): void {
  const contextId = message.context_id;
  const element = renderPreview(message, {
    socketUrl,
    openLink: (url) => send({ type: "open_link", context_id: contextId, url }),
    scrollToAnchor: (anchor) => scrollPreviewToAnchor(contextId, anchor),
  });
  const view: ContentView = {
    element,
    scroller: element,
    scrollTop: 0,
    pending: null,
    rows: [],
  };

  // A preview opens at the line it was opened at, or at the top.
  const line = message.initial_line;
  keepView(contextId, view, () => (line !== null ? scrollPreviewToLine(view, line) : undefined));
}

function scrollPreviewToBlock(contextId: string, block: number, placement: Placement): void {
  const view = views.get(contextId);
  const target = view?.element.querySelector(`[data-block="${block}"]`);
  if (view !== undefined && target) {
    scrollWhenShown(view, () => scrollToElement(view.element, target, placement));
  }
}

function onEditor(message: EditorMessage): void {
  const contextId = message.context_id;
  const existing = editors.get(contextId);
  if (existing !== undefined) {
    // Shown again: the pane, its cursor and its place in the text are kept.
    existing.replaceText(message.text, message.version);
    return;
  }

  const pane = new EditorPane(message, { send });
  editors.set(contextId, pane);
  const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null, rows: [] };
  const { line, column } = message;
  keepView(contextId, view, () => (line !== null ? pane.goto(line, column ?? 1) : undefined));
}

function onTerminal(message: TerminalMessage): void {
  const contextId = message.context_id;
  let pane = terminals.get(contextId);
  if (pane === undefined) {
    pane = new TerminalPane(contextId, { send });
    terminals.set(contextId, pane);
    const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null, rows: [] };
    const created = pane;
    keepView(contextId, view, () => {
      created.scroller.scrollTop = created.scroller.scrollHeight;
      created.focus();
    });
  }

  pane.apply(message);
}

function onConversation(message: ConversationMessage): void {
  const contextId = message.context_id;
  const existing = conversations.get(contextId);
  if (existing !== undefined) {
    // Shown again: the pane, and the prompt being written in it, are kept.
    existing.reset(message.messages, message);
    return;
  }

  const pane = new ConversationPane(message.messages, message, {
    socketUrl,
    openLink: (url) => send({ type: "open_link", context_id: contextId, url }),
    act: (action, fields) => send({ type: "conversation_action", context_id: contextId, action, ...fields }),
  });
  conversations.set(contextId, pane);
  const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null, rows: [] };

  // A conversation opens at its end, where the next prompt goes.
  keepView(contextId, view, () => pane.scrollToEnd());
}

function renderTabContent(tab: ContextSummary): HTMLElement {
  const view = views.get(tab.context_id);
  if (view !== undefined) {
    return view.element;
  }

  const content = element("div", "tab-content");
  content.append(element("div", "tab-content-title", tab.title));
  if (tab.path) {
    content.append(element("div", "tab-content-path", tab.path));
  }

  const shown = ["conversation", "diff", "editor", "preview", "terminal"].includes(tab.context_type);
  const note = shown ? "Loading…" : `This window cannot show ${tab.context_type} tabs yet.`;
  content.append(element("div", "tab-content-note", note));
  return content;
}

function renderColumn(column: Column, columnCount: number): HTMLElement {
  const node = element("section", "column");
  const bar = element("div", "tab-bar");
  bar.setAttribute("role", "tablist");
  for (const tab of column.tabs) {
    const active = tab.context_id === column.visibleId;
    const item = element("div", active ? "tab-item active" : "tab-item");
    const label = element("button", "tab", tabLabel(tab));
    label.type = "button";
    label.title = tab.path || tab.title;
    label.setAttribute("role", "tab");
    label.setAttribute("aria-selected", String(active));
    if (tab.is_ephemeral) {
      label.classList.add("ephemeral");
    }

    label.addEventListener("click", () => {
      picked.set(column.index, tab.context_id);
      send({ type: "focus_tab", context_id: tab.context_id });
      render();
    });
    label.addEventListener("dblclick", () => {
      if (tab.is_ephemeral) {
        send({ type: "keep_tab", context_id: tab.context_id });
      }
    });
    item.addEventListener("auxclick", (event) => {
      if (event.button === 1) {
        closeTab(tab.context_id);
      }
    });
    item.addEventListener("contextmenu", (event) => showMenu(event, tabMenu(tab, column, columnCount)));
    const close = button("×", "tab-close", () => closeTab(tab.context_id));
    close.title = `Close ${tab.title}`;
    close.setAttribute("aria-label", `Close ${tab.title}`);
    item.append(label, close);
    bar.append(item);
  }

  node.append(bar);
  const visible = column.tabs.find((tab) => tab.context_id === column.visibleId);
  node.append(visible ? renderTabContent(visible) : element("div", "empty-column", "No tabs open"));
  return node;
}

function render(): void {
  if (layout === null) {
    return;
  }

  for (const view of views.values()) {
    if (view.scroller.isConnected) {
      view.scrollTop = view.scroller.scrollTop;
    }
  }

  const columns = arrangeColumns(layout, picked);
  const main = element("main", "columns");
  main.append(...columns.map((column) => renderColumn(column, columns.length)));
  workspace.replaceChildren(main);
  for (const view of views.values()) {
    if (!view.scroller.isConnected) {
      continue;
    }

    view.scroller.scrollTop = view.scrollTop;
    if (view.pending !== null) {
      view.pending();
      view.pending = null;
    }
  }

  const visibleIds = columns.flatMap((column) => (column.visibleId === null ? [] : [column.visibleId]));
  if (visibleIds.join("\n") !== shownIds) {
    // An editor that stops being shown can no longer take edits, so any it has not sent go first.
    for (const pane of editors.values()) {
      pane.sendEdit();
    }

    shownIds = visibleIds.join("\n");
    send({ type: "show", context_ids: visibleIds });
  }
}

function onLayout(message: LayoutMessage): void {
  const previous = layout;
  layout = message;
  const open = new Set(message.contexts.map((context) => context.context_id));
  for (const id of [...views.keys()]) {
    if (!open.has(id)) {
      views.delete(id);
      conversations.delete(id);
      editors.delete(id);
      terminals.delete(id);
    }
  }

  for (const context of contextsToShow(previous, message)) {
    picked.set(context.column, context.context_id);
  }

  render();
}

function connect(url: string): void {
  showStatus("Connecting to Humbug…");
  socketUrl = url;
  socket = new WebSocket(url);
  socket.addEventListener("message", (event: MessageEvent) => {
    const message = typeof event.data === "string" ? parseServerMessage(event.data) : null;
    if (message === null) {
      console.warn("Ignored a message from Humbug that this window does not understand");
      return;
    }

    switch (message.type) {
      case "error":
        console.warn(`Humbug reported an error: ${message.message}`);
        showError(message.message);
        return;

      case "layout":
        if (layout === null) {
          showWorkspace();
        }

        onLayout(message);
        return;

      case "folder":
        filesPanel.receive(message);
        return;

      case "confirm_close": {
        const contextId = message.context_id;
        confirmClose(message, (choice) => {
          if (choice !== null) {
            send({ type: "close_tab", context_id: contextId, confirmed: choice });
          }
        });
        return;
      }

      case "diff":
        onDiff(message);
        return;

      case "diff_scroll": {
        const view = views.get(message.context_id);
        if (view !== undefined) {
          const row = rowForLine(view.rows, message.line);
          scrollWhenShown(view, () => scrollToDiffRow(view, row));
        }

        return;
      }

      case "preview":
        onPreview(message);
        return;

      case "preview_scroll_line": {
        const view = views.get(message.context_id);
        if (view !== undefined) {
          const line = message.line;
          scrollWhenShown(view, () => scrollPreviewToLine(view, line));
        }

        return;
      }

      case "terminal":
        onTerminal(message);
        return;

      case "editor":
        onEditor(message);
        return;

      case "editor_text":
        editors.get(message.context_id)?.replaceText(message.text, message.version);
        return;

      case "editor_highlight":
        editors.get(message.context_id)?.highlight(message);
        return;

      case "editor_goto": {
        const view = views.get(message.context_id);
        const pane = editors.get(message.context_id);
        if (view !== undefined && pane !== undefined) {
          const { line, column } = message;
          scrollWhenShown(view, () => pane.goto(line, column));
        }

        return;
      }

      case "conversation":
        onConversation(message);
        return;

      case "conversation_settings":
        conversations.get(message.context_id)?.showSettings(message);
        return;

      case "conversation_message":
        conversations.get(message.context_id)?.update(message.message);
        return;

      case "conversation_state":
        conversations.get(message.context_id)?.setState(message);
        return;

      case "conversation_scroll": {
        const view = views.get(message.context_id);
        const pane = conversations.get(message.context_id);
        if (view !== undefined && pane !== undefined) {
          const messageId = message.message_id;
          scrollWhenShown(view, () => pane.scrollToMessage(messageId));
        }

        return;
      }

      case "preview_scroll_block":
        scrollPreviewToBlock(message.context_id, message.block, message.viewport);
        return;
    }
  });
  socket.addEventListener("open", () => filesPanel.start());
  socket.addEventListener("close", () => {
    layout = null;
    socket = null;
    showStatus("Humbug has stopped. Close this window and run python -m ui to start it again.");
  });
}

const url = window.__HUMBUG_UI_URL__;
if (url === undefined) {
  showStatus("This window was not started by Humbug. Run python -m ui to open it.");
} else {
  connect(url);
}
