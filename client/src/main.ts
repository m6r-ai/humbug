import { glide, playEntrance } from "./motion.ts";
import { activities, activityNotices } from "./notices.ts";
import type { ActivityNotice } from "./notices.ts";
import { Tour, tourSteps } from "./tour.ts";
import { lastAtOrBefore } from "./address.ts";
import { ask, askText, confirmClose } from "./confirm.ts";
import type { Choice } from "./confirm.ts";
import { ConversationPane } from "./conversation.ts";
import { EditorPane } from "./editor.ts";
import { applyEditorTheme, setEditorFont } from "./monaco.ts";
import { ColourPicker } from "./colour-picker.ts";
import { MindspaceReports } from "./reports.ts";
import { lightnessOf, tokenColours } from "./palette.ts";
import type { WindowPalette } from "./palette.ts";
import { FindBar, TextFindTarget } from "./find-bar.ts";
import type { FindTarget } from "./find-bar.ts";
import { TerminalPane } from "./terminal.ts";
import { DiffPane } from "./diff-pane.ts";
import { IS_MAC, h } from "./dom.ts";
import { ConversationsPanel } from "./conversations-panel.ts";
import { FilesPanel } from "./files-panel.ts";
import type { FilesPanelActions } from "./files-panel.ts";
import { JournalPanel } from "./journal-panel.ts";
import { SearchPanel } from "./search-panel.ts";
import { VCSPanel } from "./vcs-panel.ts";
import { showMenu } from "./menu.ts";
import { Notifications } from "./ui/notifications.ts";
import { makeButton } from "./ui/button.ts";
import { humbugLogo } from "./ui/logo.ts";
import { openModal } from "./ui/modal.ts";
import { icon } from "./ui/icons.ts";
import type { IconName } from "./ui/icons.ts";
import { makeSash } from "./ui/sash.ts";
import { StatusBar } from "./workbench/status-bar.ts";
import { TitleBar } from "./workbench/title-bar.ts";
import { TabHistory } from "./tab-history.ts";
import { tabHints } from "./tab-labels.ts";
import { tabScroll } from "./tab-scroll.ts";
import { chooseLanguage, isRightToLeft, language, plural, t } from "./i18n.ts";
import { tabCards } from "./tab-cards.ts";
import type { TabCard } from "./tab-cards.ts";
import { TabViews } from "./tab-views.ts";
import type { TabViewMode } from "./tab-views.ts";
import { fileIconFor } from "./file-icons.ts";
import { fileIcon } from "./ui/file-icon.ts";
import { SIDEBAR_DEFAULT, clampSidebar, dragBoundary, sharesFor } from "./workbench/sizes.ts";
import type { MenuItem } from "./menu.ts";
import { breadcrumbs } from "./files.ts";
import { showShortcutSheet } from "./shortcut-sheet.ts";
import { arrangements, tabDropPosition, tabMoves } from "./tab-moves.ts";
import { arrangeColumns, contextsToShow } from "./layout.ts";
import type { Column } from "./layout.ts";
import { MindspacePicker, folderName } from "./picker.ts";
import { normalizeAnchor, renderPreview } from "./preview.ts";
import { resolveTheme } from "./theme.ts";
import { TrashPanel } from "./trash-panel.ts";
import { COMMANDS, CommandRunner, commandFor, commandLabel, shortcutLabel } from "./commands.ts";
import { QuickSwitcher } from "./quick-switcher.ts";
import type { SwitcherPurpose } from "./quick-switcher.ts";
import type { QuickSwitcherEntry } from "./protocol.ts";
import { SettingsDialog } from "./settings-dialog.ts";
import type { SettingsSection } from "./settings-dialog.ts";
import { parseServerMessage } from "./protocol.ts";
import type {
  ContextSummary,
  ConversationMessage,
  DiffMessage,
  EditorMessage,
  LayoutMessage,
  PreviewMessage,
  WindowTheme,
  TerminalMessage,
  UserSettingsValues,
} from "./protocol.ts";

declare global {
  interface Window {
    /** The backend's address, with its token, set by the window before the page loads. */
    __HUMBUG_UI_URL__?: string;
    /** A picture of an area of the window, as a data URL, which the window's shell takes; absent outside it. */
    __humbugCapture?: (area: { x: number; y: number; width: number; height: number }) => Promise<unknown>;
    /** Tell the window's shell which language its menu bar is in; absent outside it. */
    __humbugLanguage?: (chosen: string) => void;
    /** Tell the window's shell which mindspaces were opened recently, for its menu bar; absent outside it. */
    __humbugRecentMindspaces?: (paths: string[]) => void;
    /** Ask the system to choose a folder, giving its path, or null if the user cancelled; absent outside the window's shell. */
    __humbugChooseFolder?: () => Promise<unknown>;
    /** Ask the system to choose a file, giving its path, or null if the user cancelled; absent outside the window's shell. */
    __humbugChooseFile?: () => Promise<unknown>;
    /** Where a file dragged in from the system is; absent outside the window's shell. */
    __humbugPathOfFile?: (file: File) => unknown;
    /** Save text in a file the user chooses, giving whether it was saved; absent outside the window's shell. */
    __humbugSaveText?: (name: string, text: string) => Promise<unknown>;
    /** Offer text to the system's share menu; absent outside the window's shell. */
    __humbugShare?: (text: string) => Promise<unknown>;
    /** Show a desktop notification about a tab; absent outside the window's shell. */
    __humbugNotify?: (title: string, body: string, contextId: string) => Promise<unknown>;
    /** Be told the tab of each desktop notification the user clicks; absent outside the window's shell. */
    __humbugOnNoticeClicked?: (clicked: (contextId: string) => void) => void;
  }
}

/** What the window's shell reports when the user chooses a recent mindspace from its menu bar, followed by its path. */
const RECENT_MINDSPACE_COMMAND = "openRecentMindspace:";

/** The mindspaces Humbug last said were opened recently, most recent first, leaving out the open one. */
let recentMindspaces: string[] = [];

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
}

const app = document.querySelector<HTMLDivElement>("#app")!;
const picked = new Map<number, string>();
const views = new Map<string, ContentView>();
const findBar = new FindBar(() => {
  const view = findReturn === null ? undefined : views.get(findReturn);
  findReturn = null;
  view?.scroller.focus({ preventScroll: true });
});
let findReturn: string | null = null;
let switcherReturn: HTMLElement | null = null;
const quickSwitcher = new QuickSwitcher({
  query: (query, fresh, purpose) => {
    const tab = focusedTab();
    send({
      type: "quick_switcher",
      query,
      fresh,
      files_only: purpose !== "any",
      goto_line: tab !== undefined && editors.has(tab.context_id),
      commands: COMMANDS.filter(({ id }) => id !== "quickSwitcher" && commandAction(id) !== null).map((command) => ({
        id: command.id,
        title: commandLabel(command),
        shortcut: shortcutLabel(command, IS_MAC),
      })),
    });
  },
  pick: pickFromSwitcher,
  closed: () => {
    if (switcherReturn !== null && switcherReturn.isConnected) {
      switcherReturn.focus({ preventScroll: true });
    }

    switcherReturn = null;
  },
});
const conversations = new Map<string, ConversationPane>();
const editors = new Map<string, EditorPane>();
const diffs = new Map<string, DiffPane>();
const terminals = new Map<string, TerminalPane>();
let layout: LayoutMessage | null = null;
let socket: WebSocket | null = null;
let socketUrl = "";
/** Whether the page is reloading to draw itself in another language. */
let reloading = false;
/** How many times in a row the page has failed to connect, while the server lets the last connection go. */
let failedConnections = 0;

// The page is drawn in the language it last was, from the start, and the
// menu bar is told; a different one chosen since is taken from the layout.
document.documentElement.lang = language().toLowerCase();
document.documentElement.dir = isRightToLeft() ? "rtl" : "ltr";
window.__humbugLanguage?.(language());

/**
 * Draw the window again in the language the user chose: hand over any edits, let the server go, and reload.
 */
function reloadInLanguage(): void {
  for (const pane of editors.values()) {
    pane.sendEdit();
  }

  reloading = true;
  if (socket === null) {
    location.reload();
    return;
  }

  socket.close();
}
let shownIds = "";
/** The tabs the columns showed when they were last drawn, or null before they first are, when nothing fades in. */
let previouslyShown: Set<string> | null = null;
let columnsDrawn = false;

/** The folders each file tree shows, which Humbug is asked for together, since it keeps one set listed. */
const listedFolders = { files: [] as string[], preview: [] as string[] };

/** Return where a file dragged in from the system is, as the window's shell tells it, or null outside the shell. */
function pathOfFile(file: File): string | null {
  const path = window.__humbugPathOfFile?.(file);
  return typeof path === "string" && path !== "" ? path : null;
}

/** What each conversation was doing in the last layout, to see which have finished or come to wait since. */
let conversationActivity = new Map<string, string>();

/** Whether the tour has been offered since the window opened, which happens once even if the user leaves it. */
let tourOffered = false;

/** Tell the user, with a desktop notification, that a conversation has finished or waits for them. */
function notifyOf(notice: ActivityNotice): void {
  const body = notice.kind === "approval" ? t("A tool call is waiting for your approval.") : t("The reply is ready.");
  void window.__humbugNotify?.(notice.title, body, notice.contextId);
}

// Clicking a notification brings its conversation forward.
window.__humbugOnNoticeClicked?.((contextId) => goTo(contextId));

/** Show the tour, from its first step, and tell Humbug when the user finishes or skips it. */
function startTour(): void {
  if (document.querySelector(".hb-tour") !== null) {
    return;
  }

  const panelBefore = panelIndex;
  const hiddenBefore = sidebarHidden;
  new Tour(tourSteps(IS_MAC ? "⌘Enter" : "Ctrl+Enter"), {
    showConversations: () => {
      setSidebarHidden(false);
      showPanel(PANELS.findIndex((panel) => panel.element === conversationsPanel.element));
    },
    done: (status) => {
      showPanel(panelBefore);
      if (hiddenBefore) {
        setSidebarHidden(true);
      }

      send({ type: "tour_done", status });
    },
  }).start();
}

/** Return the actions of a file tree, the Files or the Preview panel. */
function fileTreeActions(tree: keyof typeof listedFolders): FilesPanelActions {
  return {
    listFolders: (paths) => {
      listedFolders[tree] = paths;
      send({ type: "list_folders", paths: [...new Set([...listedFolders.files, ...listedFolders.preview])] });
    },
    open: (path, contextType, ephemeral) => send({ type: "open_path", path, context_type: contextType, ephemeral }),
    openDiff: (path) => send({ type: "open_diff", path, ephemeral: false }),
    act: (action, path, name) => send({ type: "file_action", action, path, name }),
    move: (path, target) => send({ type: "file_action", action: "move", path, target }),
    copyIn: (paths, folder) => send({ type: "file_action", action: "copy_in", path: folder, sources: paths }),
    pathOfFile,
  };
}

const filesPanel = new FilesPanel(fileTreeActions("files"));
const previewPanel = new FilesPanel(fileTreeActions("preview"), "preview");
const conversationsPanel = new ConversationsPanel({
  open: (path, ephemeral, contextType) => send({ type: "open_conversation", path, ephemeral, context_type: contextType ?? "conversation" }),
  act: (action, path, fields = {}) => send({ type: "conversation_file_action", action, path, ...fields }),
});
const vcsPanel = new VCSPanel({
  openDiff: (path, ephemeral) => send({ type: "open_diff", path, ephemeral }),
  openFile: (path, contextType) => send({ type: "open_path", path, context_type: contextType, ephemeral: false }),
  act: (action, path) => send({ type: "file_action", action, path }),
});
const journalPanel = new JournalPanel({
  act: (action, sequence) => send({ type: "journal_action", action, sequence }),
});
const trashPanel = new TrashPanel({
  act: (action, name, ephemeral = false) => send({ type: "trash_action", action, name, ephemeral }),
});
const searchPanel = new SearchPanel({
  search: (requestId, query, options) => send({ type: "search", request_id: requestId, query, ...options }),
  open: (group, match, ephemeral, query, options) =>
    send({
      type: "open_search_result",
      kind: group.kind,
      path: group.path,
      line: match.line,
      message_id: match.message_id,
      ephemeral,
      query,
      ...options,
    }),
});

/** A button in the sidebar's header for the panel shown, as the Qt desktop's panels have. */
interface PanelAction {
  label: string;
  icon: IconName;
  run: () => void;
}

/**
 * The sidebar's panels: each one's name, what it shows, the name Humbug keeps it current by, if it does, and its header's buttons.
 */
const PANELS: { label: string; icon: IconName; element: HTMLElement; server: string | null; actions: PanelAction[] }[] = [
  {
    label: t("Files"),
    icon: "files",
    element: filesPanel.element,
    server: null,
    actions: [
      { label: t("New Folder"), icon: "newFolder", run: () => filesPanel.makeNew("new_folder") },
      { label: t("New File"), icon: "newFile", run: () => filesPanel.makeNew("new_file") },
    ],
  },
  {
    label: t("Conversations"),
    icon: "conversations",
    element: conversationsPanel.element,
    server: "conversations",
    actions: [
      { label: t("New Folder"), icon: "newFolder", run: () => conversationsPanel.makeNew("new_folder") },
      { label: t("New Conversation"), icon: "newConversation", run: () => conversationsPanel.makeNew("new_conversation") },
    ],
  },
  {
    label: t("Preview"),
    icon: "preview",
    element: previewPanel.element,
    server: null,
    actions: [
      { label: t("New Folder"), icon: "newFolder", run: () => previewPanel.makeNew("new_folder") },
      { label: t("New File"), icon: "newFile", run: () => previewPanel.makeNew("new_file") },
    ],
  },
  { label: t("Version Control"), icon: "branch", element: vcsPanel.element, server: "vcs", actions: [] },
  { label: t("Journal"), icon: "journal", element: journalPanel.element, server: "journal", actions: [] },
  { label: t("Trash"), icon: "trash", element: trashPanel.element, server: "trash", actions: [] },
  { label: t("Search"), icon: "search", element: searchPanel.element, server: null, actions: [] },
];
let panelIndex = 0;
const panelHost = element("div", "panel-host");
panelHost.id = "hb-panel-host";
panelHost.setAttribute("role", "tabpanel");
const panelTitle = element("div", "hb-sidebar-title");
const sidebarMindspace = element("span", "hb-sidebar-mindspace");
const sidebar = element("aside", "sidebar hb-sidebar");
sidebar.append(
  element("header", "hb-sidebar-header hb-chrome"),
  panelHost,
);
const panelActions = element("div", "hb-sidebar-actions");
sidebar.firstElementChild?.append(panelTitle, sidebarMindspace, panelActions);
const rail = element("nav", "hb-rail hb-chrome");
rail.setAttribute("aria-label", t("Sidebar panels"));
const railTabs = element("div", "hb-rail-tabs");
railTabs.setAttribute("role", "tablist");
railTabs.setAttribute("aria-orientation", "vertical");
const railButtons = PANELS.map((panel, index) => {
  const tab = element("button", "hb-rail-tab");
  tab.type = "button";
  tab.title = panel.label;
  tab.setAttribute("role", "tab");
  tab.setAttribute("aria-label", panel.label);
  tab.setAttribute("aria-controls", panelHost.id);
  tab.append(icon(panel.icon, 22));
  tab.addEventListener("click", () => {
    if (index === panelIndex && !sidebarHidden) {
      setSidebarHidden(true);
    } else {
      showPanel(index);
    }
  });
  tab.addEventListener("keydown", (event) => {
    const step = event.key === "ArrowDown" ? 1 : event.key === "ArrowUp" ? -1 : 0;
    if (step !== 0) {
      event.preventDefault();
      const next = (index + step + PANELS.length) % PANELS.length;
      railButtons[next].focus();
    }
  });
  return tab;
});
railTabs.append(...railButtons);
const settingsButton = makeButton({ label: t("Settings"), icon: "settings", iconOnly: true, kind: "ghost", onClick: () => showSettings() });
settingsButton.classList.add("hb-rail-action", "hb-rail-settings");
const overviewButton = makeButton({
  label: t("Tab Overview"), icon: "overview", iconOnly: true, kind: "ghost", onClick: () => commandAction("tabOverview")?.(),
});
const carouselButton = makeButton({
  label: t("Tab Carousel"), icon: "carousel", iconOnly: true, kind: "ghost", onClick: () => commandAction("tabCarousel")?.(),
});
overviewButton.classList.add("hb-rail-action");
carouselButton.classList.add("hb-rail-action");
rail.append(railTabs, element("div", "hb-rail-spacer"), overviewButton, carouselButton, settingsButton);

const SIDEBAR_WIDTH_KEY = "humbug.sidebar.width";
const SIDEBAR_HIDDEN_KEY = "humbug.sidebar.hidden";
let sidebarWidth = clampSidebar(Number(localStorage.getItem(SIDEBAR_WIDTH_KEY) ?? SIDEBAR_DEFAULT) || SIDEBAR_DEFAULT, window.innerWidth);
let sidebarHidden = localStorage.getItem(SIDEBAR_HIDDEN_KEY) === "true";
let dragStartWidth = sidebarWidth;
const sidebarSash = makeSash({
  label: t("Resize the sidebar"),
  start: () => (dragStartWidth = sidebarWidth),
  drag: (delta) => {
    sidebarWidth = clampSidebar(dragStartWidth + delta, window.innerWidth);
    sidebar.style.width = `${sidebarWidth}px`;
  },
  end: () => localStorage.setItem(SIDEBAR_WIDTH_KEY, String(sidebarWidth)),
  reset: () => {
    sidebarWidth = SIDEBAR_DEFAULT;
    sidebar.style.width = `${sidebarWidth}px`;
    localStorage.setItem(SIDEBAR_WIDTH_KEY, String(sidebarWidth));
  },
});
sidebarSash.classList.add("hb-sash-sidebar");
sidebar.style.width = `${sidebarWidth}px`;

/**
 * Hide the sidebar, giving its width to the columns, or show it again.
 */
function setSidebarHidden(hidden: boolean): void {
  sidebarHidden = hidden;
  localStorage.setItem(SIDEBAR_HIDDEN_KEY, String(hidden));
  sidebar.hidden = hidden;
  sidebarSash.hidden = hidden;
  drawRail();
}

function drawRail(): void {
  railButtons.forEach((tab, index) => {
    const selected = index === panelIndex && !sidebarHidden;
    tab.classList.toggle("active", selected);
    tab.setAttribute("aria-selected", String(selected));
    tab.tabIndex = index === panelIndex ? 0 : -1;
  });
}

/**
 * Show one of the sidebar's panels, and tell Humbug which one to keep current.
 */
function showPanel(index: number): void {
  const changed = panelIndex !== index;
  panelIndex = index;
  const panel = PANELS[index];
  panelHost.replaceChildren(panel.element);
  if (changed) {
    playEntrance(panelHost);
  }

  panelHost.setAttribute("aria-label", panel.label);
  panelTitle.textContent = panel.label;
  panelActions.replaceChildren(
    ...panel.actions.map((action) =>
      makeButton({ label: action.label, icon: action.icon, iconOnly: true, kind: "ghost", size: "sm", onClick: action.run }),
    ),
  );
  if (sidebarHidden) {
    setSidebarHidden(false);
  } else {
    drawRail();
  }

  send({ type: "panel", name: panel.server });
  if (panel.element === searchPanel.element) {
    searchPanel.focus();
  }
}

/** How many saves of settings Humbug has still to answer; the last answer says they were saved. */
let savingSettings = 0;
/** Whether the colour picker opens when the user's settings next arrive. */
let pickerWaiting = false;

/** Open the colour picker once Humbug has sent the user's settings as they are now. */
function customiseColours(): void {
  pickerWaiting = true;
  send({ type: "get_user_settings" });
}

/** Open the colour picker, drawing the window in the colours chosen until they are kept or put back. */
function openColourPicker(userSettings: UserSettingsValues): void {
  new ColourPicker(userSettings, {
    preview: (chosen) => {
      palette = chosen;
      theme = lightnessOf(chosen.theme, chosen.custom);
      applyTheme();
    },
    save: (colours) => {
      savingSettings += 1;
      send({ type: "set_colours", colours });
    },
  }).open();
}

const settingsDialog = new SettingsDialog({
  customiseColours,
  backend: (action, backend, details) => send({ type: "backend_action", action, backend, ...details }),
  saveUser: (settings) => {
    savingSettings += 1;
    send({ type: "set_user_settings", settings });
  },
  saveMindspace: (settings) => {
    savingSettings += 1;
    send({ type: "set_mindspace_settings", settings });
  },
});

/**
 * Open the settings dialog at a page, asking Humbug for the settings it shows.
 */
function showSettings(section: SettingsSection = "display"): void {
  const hasMindspace = layout !== null && layout.mindspace !== "";
  settingsDialog.open(section, hasMindspace);
  send({ type: "get_user_settings" });
  if (hasMindspace) {
    send({ type: "get_mindspace_settings" });
  }
}

/**
 * Note that Humbug answered a save of settings, saying so once the last is answered.
 */
function settingsSaved(): void {
  if (savingSettings > 0) {
    savingSettings -= 1;
    if (savingSettings === 0) {
      notifications.show("success", t("Settings saved."));
    }
  }
}

const picker = new MindspacePicker(
  {
    listMindspaces: () => send({ type: "list_mindspaces" }),
    browse: (path) => send({ type: "browse_folders", path }),
    open: (path) => {
      if (!pickingForNewWindow) {
        send({ type: "open_mindspace", path });
        return;
      }

      // The new window opens the mindspace; this one goes back to its own.
      send({ type: "open_in_new_window", path });
      picker.close();
      titleBar.showControls(layout !== null && layout.mindspace !== "");
    },
    settings: () => showSettings(),
    chooseFolder: window.__humbugChooseFolder === undefined ? null : chooseFolder,
  },
  // The picker can only be cancelled over an open mindspace, which is still there behind it.
  () => titleBar.showControls(true),
);
const systemLight = window.matchMedia("(prefers-color-scheme: light)");
let theme: WindowTheme = "system";
/** The user's theme and custom colours, which the tokens are drawn from over the window's own. */
let palette: WindowPalette = { theme: "SYSTEM", custom: {} };
/** The colour tokens the palette last gave a colour, so a change of palette can take them back. */
let paletteTokens: string[] = [];
/** The window's own text sizes, at its own font size of 13, which the user's font size scales. */
const TEXT_SIZES: [string, number][] = [
  ["--hb-text-xs", 11],
  ["--hb-text-sm", 12],
  ["--hb-text-md", 13],
  ["--hb-text-lg", 15],
  ["--hb-text-xl", 18],
  ["--hb-text-2xl", 24],
];
const workspace = document.createElement("div");
workspace.className = "workspace";
const statusBar = new StatusBar({
  showChanges: () => {
    setSidebarHidden(false);
    showPanel(PANELS.findIndex((panel) => panel.element === vcsPanel.element));
  },
  showConversationSettings: () => commandAction("conversationSettings")?.(),
  chooseMindspace: () => showPicker(),
});
const tabHistory = new TabHistory();
const titleBar = new TitleBar(
  {
    back: () => goTo(tabHistory.back()),
    forward: () => goTo(tabHistory.forward()),
    search: () => commandAction("quickSwitcher")?.(),
    newConversation: () => commandAction("newConversation")?.(),
    showActivity: (anchor) => showBelow(anchor, conversationsAtWork()),
    showConversationMenu: (anchor) => showBelow(anchor, conversationCommands()),
  },
  IS_MAC,
  shortcutLabel(COMMANDS.find(({ id }) => id === "quickSwitcher")!, IS_MAC),
);
document.body.prepend(titleBar.element);
const notifications = new Notifications();
document.body.append(notifications.element);

/** Focus a tab Back or Forward named. */
function goTo(contextId: string | null): void {
  if (contextId !== null) {
    send({ type: "focus_tab", context_id: contextId });
  }
}

/** Open a menu under a title bar button. */
function showBelow(anchor: HTMLElement, items: (MenuItem | "separator")[]): void {
  const box = anchor.getBoundingClientRect();
  // The menu lines up with the button's start, which is its right side in Arabic.
  showMenu(new MouseEvent("click", { clientX: isRightToLeft() ? box.right : box.left, clientY: box.bottom + 4 }), items);
}

/** The conversations responding or waiting for an approval, each focused when chosen. */
function conversationsAtWork(): MenuItem[] {
  return (layout?.contexts ?? [])
    .filter((context) => context.activity !== "")
    .map((context) => ({
      label: context.activity === "approval"
        ? t("{title} — Waiting for approval", { title: context.title })
        : t("{title} — Responding", { title: context.title }),
      action: () => goTo(context.context_id),
    }));
}

/** What the title bar's conversation menu offers, each only when it can be done. */
function conversationCommands(): (MenuItem | "separator")[] {
  const command = (id: string, label: string): MenuItem => ({ label, action: commandAction(id) });
  const conversations = PANELS.findIndex((panel) => panel.element === conversationsPanel.element);
  return [
    command("newConversation", t("New Conversation")),
    command("openConversation", t("Open Conversation…")),
    command("conversationSettings", t("Conversation Settings…")),
    "separator",
    { label: t("Show Conversations"), action: layout !== null && layout.mindspace !== "" ? () => showPanel(conversations) : null },
    command("tokenUsage", t("Token Usage")),
  ];
}

/** Show the title bar's state from a layout: the mindspace, Back and Forward, and the conversations at work. */
function drawTitleBar(message: LayoutMessage): void {
  titleBar.setMindspace(message.mindspace === "" ? null : folderName(message.mindspace));
  tabHistory.update(message.focused_id, new Set(message.contexts.map((context) => context.context_id)));
  titleBar.setNavigation(tabHistory.canGoBack(), tabHistory.canGoForward());
  const count = (activity: string): number => message.contexts.filter((context) => context.activity === activity).length;
  titleBar.setActivity(count("responding"), count("approval"));
}
// A failure nothing else caught is shown, rather than leaving the window silently broken.
window.addEventListener("error", (event) => notifications.show("error", event.message));
window.addEventListener("unhandledrejection", (event) =>
  notifications.show("error", event.reason instanceof Error ? event.reason.message : String(event.reason)),
);

function element<K extends keyof HTMLElementTagNameMap>(tag: K, className: string, text?: string): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  node.className = className;
  if (text !== undefined) {
    node.textContent = text;
  }

  return node;
}

function showStatus(text: string): void {
  titleBar.showControls(false);
  app.replaceChildren(element("div", "status", text));
}

/**
 * Draw the window light or dark as the theme says, in the palette's colours where it gives them.
 *
 * A palette's colours are set on the page's root over the tokens' own, and
 * taken back when the palette no longer gives them.
 */
function applyTheme(): void {
  const shown = resolveTheme(theme, systemLight.matches);
  const root = document.documentElement;
  root.dataset.theme = shown;
  for (const token of paletteTokens) {
    root.style.removeProperty(token);
  }

  const colours = tokenColours(palette, shown);
  for (const [token, colour] of Object.entries(colours)) {
    root.style.setProperty(token, colour);
  }

  paletteTokens = Object.keys(colours);
  applyEditorTheme(shown === "light");
}

/** Draw the window's text, and its editors', at the user's font size, or the window's own when they have none. */
function applyFont(size: number | null, ligatures: boolean): void {
  const scale = size === null ? 1 : size / 13;
  for (const [token, pixels] of TEXT_SIZES) {
    if (size === null) {
      document.documentElement.style.removeProperty(token);
    } else {
      document.documentElement.style.setProperty(token, `${Math.round(pixels * scale * 2) / 2}px`);
    }
  }

  document.documentElement.style.setProperty("--hb-code-ligatures", ligatures ? "normal" : "none");
  setEditorFont(Math.round(13 * scale * 2) / 2, ligatures);
}

systemLight.addEventListener("change", applyTheme);
applyTheme();

/**
 * Show the mindspace picker, in place of the open mindspace if there is one.
 */
const reports = new MindspaceReports({
  getLog: (before) => send({ type: "get_log", before }),
  getUsage: () => send({ type: "get_usage" }),
  resetUsage: () => send({ type: "reset_usage" }),
});

/** Whether the picker is choosing a mindspace to open in a new window. */
let pickingForNewWindow = false;

/**
 * Ask the system to choose a folder, giving its path, or null if the user cancelled or the shell sent something else.
 */
async function chooseFolder(): Promise<string | null> {
  const chosen = await window.__humbugChooseFolder?.();
  return typeof chosen === "string" && chosen !== "" ? chosen : null;
}

/**
 * Open the mindspace picker in a modal: over the open mindspace, or, with none open, over Humbug's mark.
 */
function showPicker(newWindow = false): void {
  pickingForNewWindow = newWindow;
  titleBar.showControls(false);
  const open = layout !== null && layout.mindspace !== "";
  if (!open) {
    app.replaceChildren(h("div", { className: "picker-backdrop", children: [humbugLogo(120)] }));
  }

  picker.start(open, newWindow);
}

/**
 * Forget everything shown of the mindspace that was open.
 */
function forgetMindspace(): void {
  layout = null;
  picked.clear();
  views.clear();
  conversations.clear();
  for (const pane of editors.values()) {
    pane.dispose();
  }

  editors.clear();
  for (const pane of diffs.values()) {
    pane.dispose();
  }

  diffs.clear();
  terminals.clear();
  shownIds = "";
}

/**
 * Show the window's parts: the sidebar, with the mindspace's name and its panels, beside the columns of tabs.
 */
function showWorkspace(mindspace: string): void {
  sidebarMindspace.textContent = folderName(mindspace);
  sidebarMindspace.title = mindspace;
  statusBar.setMindspace(mindspace);
  sidebar.hidden = sidebarHidden;
  sidebarSash.hidden = sidebarHidden;
  const body = element("div", "hb-workbench-body");
  body.append(rail, sidebar, sidebarSash, workspace);
  app.replaceChildren(body, statusBar.element);
  titleBar.showControls(true);
  showPanel(panelIndex);
  if (sidebarHidden) {
    setSidebarHidden(true);
  }
}

const TAB_ICONS: Record<string, IconName> = {
  conversation: "conversations",
  editor: "editor",
  terminal: "terminal",
  preview: "preview",
  diff: "diff",
};

/**
 * Show the focused tab in the status bar: its kind, where it is, and whether it has unsaved changes or cannot be changed.
 */
function drawFocusedStatus(): void {
  const tab = focusedTab();
  // The Files panel marks the file of the focused tab, if it shows a file there.
  filesPanel.setActive(tab !== undefined && FILE_TABS.has(tab.context_type) && tab.file !== "" ? tab.file : null);
  previewPanel.setActive(tab !== undefined && tab.context_type === "preview" && tab.file !== "" ? tab.file : null);
  conversationsPanel.setActive(tab !== undefined && tab.conversation !== "" ? tab.conversation : null);
  statusBar.setModel(tab !== undefined ? (conversations.get(tab.context_id)?.modelName() ?? null) : null);
  if (tab === undefined) {
    statusBar.setFocused(null, "", "");
    return;
  }

  const root = layout?.mindspace ?? "";
  const where = tab.path !== "" && root !== "" && tab.path.startsWith(root) ? tab.path.slice(root.length).replace(/^[\\/]/, "") : tab.title;
  const state = tab.read_only ? t("Read-only") : tab.is_modified ? t("Unsaved changes") : "";
  statusBar.setFocused(TAB_ICONS[tab.context_type] ?? "editor", where, state);
}

/** The kinds of tab that show a file of the mindspace, which the Files panel marks. */
const FILE_TABS = new Set(["editor", "preview", "diff"]);

/**
 * Return the focused tab, if the open mindspace's tabs are shown.
 */
function focusedTab(): ContextSummary | undefined {
  if (layout === null || !workspace.isConnected) {
    return undefined;
  }

  return layout.contexts.find((context) => context.context_id === layout?.focused_id);
}

/**
 * Return what a command does now, or null if it cannot be done now.
 */
function commandAction(id: string): (() => void) | null {
  const open = layout !== null && layout.mindspace !== "";
  const showing = open && workspace.isConnected;
  const tab = focusedTab();
  // Over the tab views, a command that acts on a tab is not run, as the user cannot see the tab it would act on.
  if (tabViews.isOpen() && !TAB_VIEWS_COMMANDS.has(id) && !id.startsWith("theme:")) {
    return null;
  }

  switch (id) {
    case "tabOverview":
    case "tabCarousel":
      return showing && layout !== null && layout.contexts.length > 0
        ? () => showTabViews(id === "tabOverview" ? "overview" : "carousel")
        : null;

    case "settings":
      return () => showSettings();

    case "mindspaceSettings":
      return open ? () => showSettings("model") : null;

    case "conversationSettings": {
      const pane = tab !== undefined ? conversations.get(tab.context_id) : undefined;
      return pane !== undefined && tab !== undefined
        ? () => send({ type: "conversation_action", context_id: tab.context_id, action: "get_settings" })
        : null;
    }

    case "about":
      return showAbout;

    case "takeTour":
      return layout?.mindspace ? () => startTour() : null;

    case "customiseColours":
      return customiseColours;

    // The picker makes a folder that is not yet a mindspace one, after asking.
    case "openMindspace":
    case "newMindspace":
    case "recentMindspaces":
      return () => showPicker();

    case "openInNewWindow":
      return () => showPicker(true);

    case "mindspaceLog":
      return showing ? () => reports.showLog() : null;

    case "tokenUsage":
      return showing ? () => reports.showUsage() : null;

    case "showAllColumns":
      return showing && columnShares.length > 1 ? showAllColumns : null;

    case "promptMarkers":
      return open && layout !== null ? () => send({ type: "set_prompt_markers", visible: !layout?.prompt_markers }) : null;

    case "toggleSidebar":
      return showing ? () => setSidebarHidden(!sidebarHidden) : null;

    case "focusMode":
      return showing || document.body.classList.contains("focus-mode") ? toggleFocusMode : null;

    case "keyboardShortcuts":
      return showShortcutSheet;

    case "nextMessage":
    case "previousMessage": {
      const pane = tab !== undefined ? conversations.get(tab.context_id) : undefined;
      return pane !== undefined ? () => pane.stepMessage(id === "nextMessage" ? 1 : -1) : null;
    }

    case "closeMindspace":
      return open ? () => send({ type: "close_mindspace" }) : null;

    case "newConversation":
    case "newTerminal": {
      const contextType = id === "newConversation" ? "conversation" : "terminal";
      return showing ? () => send({ type: "new_tab", context_type: contextType }) : null;
    }

    case "save": {
      const pane = tab !== undefined && !tab.read_only ? editors.get(tab.context_id) : undefined;
      if (pane === undefined || tab === undefined) {
        return null;
      }

      // A file with no name yet is saved as one, as the Qt desktop does.
      return tab.path === "" ? () => askSaveAs(tab.context_id, tab.path, tab.title) : () => pane.save();
    }

    case "closeTab":
      return tab !== undefined ? () => closeTab(tab.context_id) : null;

    case "quickSwitcher":
    case "openFile":
    case "openConversation":
    case "openDiff": {
      const purposes: Record<string, [SwitcherPurpose, string]> = {
        quickSwitcher: ["any", ""],
        openFile: ["file", ""],
        openConversation: ["any", "@"],
        openDiff: ["diff", ""],
      };
      const [purpose, text] = purposes[id];
      return showing ? () => openSwitcher(purpose, text) : null;
    }

    case "newFile":
      return showing ? () => send({ type: "new_tab", context_type: "editor" }) : null;

    case "openPreview":
      return showing ? () => send({ type: "open_path", path: "", context_type: "preview", ephemeral: false }) : null;

    case "saveAs": {
      const pane = tab !== undefined && !tab.read_only ? editors.get(tab.context_id) : undefined;
      return pane !== undefined && tab !== undefined ? () => askSaveAs(tab.context_id, tab.path, tab.title) : null;
    }

    case "searchMindspace": {
      const index = PANELS.findIndex((panel) => panel.element === searchPanel.element);
      return showing ? () => showPanel(index) : null;
    }

    case "quit":
      return socket !== null && socket.readyState === WebSocket.OPEN ? requestQuit : null;

    case "find":
    case "findReplace": {
      // An editor has its own find; other tabs use the find bar, over the text they show.
      const editor = tab === undefined ? undefined : editors.get(tab.context_id);
      if (editor !== undefined) {
        return () => editor.find(id === "findReplace");
      }

      // A conversation searches all its messages, including those it has not drawn.
      const shown = tab !== undefined && views.has(tab.context_id) && id === "find";
      const conversation = tab === undefined ? undefined : conversations.get(tab.context_id);
      const target = !shown || tab === undefined ? null : (conversation ?? new TextFindTarget(() => views.get(tab.context_id)));
      return target === null || tab === undefined ? null : () => openFind(tab.context_id, target);
    }

    case "gotoLine": {
      const pane = tab !== undefined ? editors.get(tab.context_id) : undefined;
      return pane !== undefined ? () => pane.askLine() : null;
    }

    case "submitMessage": {
      const pane = tab !== undefined ? conversations.get(tab.context_id) : undefined;
      return pane !== undefined ? () => pane.submit() : null;
    }

    case "moveTabLeft":
    case "moveTabRight": {
      if (tab === undefined || layout === null) {
        return null;
      }

      const inColumn = layout.contexts.filter((context) => context.column === tab.column).length;
      const moves = tabMoves(tab.column, layout.num_columns, inColumn);
      const target = id === "moveTabLeft" ? moves.left : (moves.right ?? moves.newColumn);
      return target === null ? null : () => send({ type: "move_tab", context_id: tab.context_id, column: target });
    }

    default: {
      const action = ARRANGEMENTS[id];
      if (action !== undefined) {
        if (tab === undefined || layout === null || !showing) {
          return null;
        }

        const column = layout.contexts.filter((context) => context.column === tab.column);
        const position = column.findIndex((context) => context.context_id === tab.context_id);
        return arrangements(tab.column, layout.num_columns, position, column.length).has(action)
          ? () => send({ type: "arrange_tab", context_id: tab.context_id, action })
          : null;
      }

      return id.startsWith("theme:") ? () => send({ type: "set_theme", theme: id.slice("theme:".length) }) : null;
    }
  }
}

/** The View menu's commands that rearrange tabs and columns, and the name Humbug knows each by. */
const ARRANGEMENTS: Record<string, string> = {
  splitColumnLeft: "split_left",
  splitColumnRight: "split_right",
  mergeColumnLeft: "merge_left",
  mergeColumnRight: "merge_right",
  swapColumnLeft: "swap_left",
  swapColumnRight: "swap_right",
  moveTabEarlier: "move_left",
  moveTabLater: "move_right",
  moveTabToStart: "move_start",
  moveTabToEnd: "move_end",
};

/**
 * Give every column the same width.
 */
function showAllColumns(): void {
  columnShares = columnShares.map(() => 1);
  render();
}

/**
 * Show what Humbug is: its logo, its version, and where it is made.
 */
function showAbout(): void {
  const version = layout !== null ? ` v${layout.version}` : "";
  const link = h("a", { className: "about-link", text: "github.com/m6r-ai/humbug" }) as HTMLAnchorElement;
  link.href = "#";
  link.addEventListener("click", (event) => {
    event.preventDefault();
    send({ type: "open_link", url: "https://github.com/m6r-ai/humbug" });
  });
  const body = h("div", {
    className: "about",
    children: [
      humbugLogo(96),
      h("div", { className: "about-name", text: `Humbug${version}` }),
      h("p", { className: "about-text", text: t("A platform for humans and AI to work together.") }),
      link,
    ],
  });
  const close = makeButton({ label: t("Close"), kind: "primary", onClick: () => modal.close() });
  const modal = openModal({ title: t("About Humbug"), body, footer: [close] });
  close.focus();
}

/**
 * Open the find bar on a tab, looking for the text selected in it if there is one on a single line.
 */
function openFind(contextId: string, target: FindTarget): void {
  const selected = window.getSelection()?.toString() ?? "";
  findReturn = contextId;
  findBar.open(contextId, target, selected.includes("\n") ? "" : selected);
  render();
  findBar.focus();
}

/**
 * Open the Quick Switcher, remembering what to give the keyboard back to when it closes.
 */
function openSwitcher(purpose: SwitcherPurpose, text: string): void {
  const active = document.activeElement;
  switcherReturn = active instanceof HTMLElement && !quickSwitcher.isOpen() ? active : switcherReturn;
  quickSwitcher.open(purpose, text);
}

/**
 * Ask for the file, in the mindspace, to save an editor as, and ask Humbug to save it there.
 */
function askSaveAs(contextId: string, path: string, title: string): void {
  const root = layout?.mindspace ?? "";
  const relative = path !== "" && root !== "" && path.startsWith(root + "/") ? path.slice(root.length + 1) : `${title}.txt`;
  const editor = editors.get(contextId);
  editor?.sendEdit();
  askText(t("Save as (a path in the mindspace):"), relative, t("Save"), (answer) => {
    if (answer !== null && answer.trim() !== "") {
      send({ type: "editor_save_as", context_id: contextId, path: answer.trim() });
    }

    editor?.focus();
  });
}

/**
 * Do what the user picked in the Quick Switcher: run a command or go to a line here, or ask Humbug to open the rest.
 */
function pickFromSwitcher(entry: QuickSwitcherEntry, purpose: SwitcherPurpose): void {
  const [kind, value] = [entry.id.slice(0, entry.id.indexOf(":")), entry.id.slice(entry.id.indexOf(":") + 1)];
  if (kind === "command") {
    commandAction(value)?.();
    return;
  }

  if (kind === "goto") {
    const tab = focusedTab();
    const pane = tab !== undefined ? editors.get(tab.context_id) : undefined;
    if (pane !== undefined) {
      pane.goto(Math.min(Number(value), pane.lineCount()), 1);
      pane.focus();
    }

    return;
  }

  switcherReturn = null;
  send({ type: "quick_switcher_pick", id: entry.id, as_diff: purpose === "diff" });
}

/**
 * Ask Humbug to quit, sending any edits not yet sent first, so it knows what is unsaved.
 */
function requestQuit(): void {
  for (const pane of editors.values()) {
    pane.sendEdit();
  }

  send({ type: "quit" });
}

declare global {
  interface Window {
    /** Called by the window's shell when the user closes the window or quits: true if Humbug was asked. */
    __humbugQuitRequested?: () => boolean;
    /** Called by the window's shell when the user chooses a command from the menu bar. */
    __humbugCommand?: (id: string) => void;
  }
}

window.__humbugCommand = (id: string): void => {
  // Only a mindspace Humbug said was recent is opened, whatever the shell sends.
  if (id.startsWith(RECENT_MINDSPACE_COMMAND)) {
    const path = id.slice(RECENT_MINDSPACE_COMMAND.length);
    if (recentMindspaces.includes(path)) {
      send({ type: "open_mindspace", path });
    }

    return;
  }

  if (runner.isNewChoice(id, performance.now())) {
    commandAction(id)?.();
  }
};

window.__humbugQuitRequested = (): boolean => {
  if (socket === null || socket.readyState !== WebSocket.OPEN) {
    return false;
  }

  // A quit the page's own shortcut has just asked for is not asked again.
  if (runner.isNewChoice("quit", performance.now())) {
    requestQuit();
  }

  return true;
};

const runner = new CommandRunner();

// The window's shortcuts come before any tab's own keys, as the Qt desktop's
// do, but a shortcut for something that cannot be done now is left to the tab.
document.addEventListener(
  "keydown",
  (event) => {
    if (event.isComposing) {
      return;
    }

    const command = commandFor(event, IS_MAC);
    const action = command === undefined ? null : commandAction(command.id);
    if (command !== undefined && action !== null) {
      event.preventDefault();
      event.stopPropagation();
      runner.ranShortcut(command.id, performance.now());
      action();
    }
  },
  true,
);

/**
 * Tell the user something Humbug could not do, for a few seconds.
 */
function showError(text: string, error = true): void {
  notifications.show(error ? "error" : "info", text);
}

function closeTab(contextId: string): void {
  send({ type: "close_tab", context_id: contextId });
}

function tabMenu(tab: ContextSummary, column: Column, columnCount: number): MenuItem[] {
  const moves = tabMoves(column.index, columnCount, column.tabs.length);
  const move = (target: number | null): (() => void) | null =>
    target === null ? null : () => send({ type: "move_tab", context_id: tab.context_id, column: target });
  const items: MenuItem[] = [
    { label: t("Move to Column on the Left"), action: move(moves.left) },
    { label: t("Move to Column on the Right"), action: move(moves.right) },
    { label: t("Move to New Column"), action: move(moves.newColumn) },
  ];
  if (tab.is_ephemeral) {
    items.push({ label: t("Keep Open"), action: () => send({ type: "keep_tab", context_id: tab.context_id }) });
  }

  const position = column.tabs.findIndex((each) => each.context_id === tab.context_id);
  const others = column.tabs.filter((each) => each.context_id !== tab.context_id);
  const after = column.tabs.slice(position + 1);
  items.push(
    { label: t("Copy Path"), action: tab.path !== "" ? () => void navigator.clipboard.writeText(tab.path) : null },
    { label: t("Reveal in Files"), action: tab.file !== "" ? () => revealInFiles(tab) : null },
    { label: t("Close"), action: () => closeTab(tab.context_id) },
    { label: t("Close Others"), action: others.length > 0 ? () => others.forEach((each) => closeTab(each.context_id)) : null },
    { label: t("Close Tabs to the Right"), action: after.length > 0 ? () => after.forEach((each) => closeTab(each.context_id)) : null },
  );
  return items;
}

/**
 * Draw the path from the mindspace to a tab's file, each folder of which shows itself in the Files panel.
 */
function breadcrumbBar(file: string): HTMLElement {
  const crumbs = breadcrumbs(file, folderName(layout?.mindspace ?? ""));
  const bar = h("nav", { className: "breadcrumbs", attributes: { "aria-label": t("Path") } });
  crumbs.forEach((crumb, index) => {
    if (index > 0) {
      bar.append(h("span", { className: "breadcrumb-separator", attributes: { "aria-hidden": "true" }, children: [icon("chevronRight", 12)] }));
    }

    const last = index === crumbs.length - 1;
    const step = h("button", {
      className: last ? "breadcrumb current" : "breadcrumb",
      attributes: { type: "button", title: crumb.path || crumb.name },
      children: [last ? fileIcon(fileIconFor(crumb.name), 14) : null, h("span", { text: crumb.name })],
    });
    if (last) {
      step.setAttribute("aria-current", "page");
    }

    step.addEventListener("click", () => {
      setSidebarHidden(false);
      showPanel(PANELS.findIndex((panel) => panel.element === filesPanel.element));
      filesPanel.reveal(crumb.path);
    });
    bar.append(step);
  });
  return bar;
}

/**
 * Hide everything but the tabs, or show it all again: the activity rail, the sidebar, the status bar, and the title bar where it is not the window's own.
 */
function toggleFocusMode(): void {
  const entering = document.body.classList.toggle("focus-mode");
  if (entering) {
    const command = COMMANDS.find((each) => each.id === "focusMode");
    notifications.show("info", t("Focus mode. Press {key} to leave it.", { key: command !== undefined ? shortcutLabel(command, IS_MAC) : "" }));
  }

  render();
}

/**
 * Show a tab's file in the Files panel, focusing the tab, which opens the folders the file is in.
 */
function revealInFiles(tab: ContextSummary): void {
  picked.set(tab.column, tab.context_id);
  send({ type: "focus_tab", context_id: tab.context_id });
  setSidebarHidden(false);
  showPanel(PANELS.findIndex((panel) => panel.element === filesPanel.element));
  filesPanel.setActive(tab.file);
  render();
}

/** The type a dragged tab is carried as, holding its context's ID. */
const TAB_DRAG_TYPE = "application/x-humbug-tab";

/**
 * Let a tab be dragged, along its row to another place or to another column.
 */
function dragTab(item: HTMLElement, tab: ContextSummary, column: Column, index: number): void {
  item.draggable = true;
  item.addEventListener("dragstart", (event) => {
    event.dataTransfer?.setData(TAB_DRAG_TYPE, tab.context_id);
    if (event.dataTransfer !== null) {
      event.dataTransfer.effectAllowed = "move";
    }

    item.classList.add("dragging");
  });
  item.addEventListener("dragend", () => item.classList.remove("dragging"));
  const along = (event: DragEvent): number => {
    const box = item.getBoundingClientRect();
    return isRightToLeft() ? box.right - event.clientX : event.clientX - box.left;
  };
  item.addEventListener("dragover", (event) => {
    if (!event.dataTransfer?.types.includes(TAB_DRAG_TYPE)) {
      return;
    }

    event.preventDefault();
    event.stopPropagation();
    const before = tabDropPosition(index, along(event), item.getBoundingClientRect().width) === index;
    item.classList.toggle("drop-before", before);
    item.classList.toggle("drop-after", !before);
  });
  item.addEventListener("dragleave", () => item.classList.remove("drop-before", "drop-after"));
  item.addEventListener("drop", (event) => {
    item.classList.remove("drop-before", "drop-after");
    const dragged = event.dataTransfer?.getData(TAB_DRAG_TYPE);
    if (dragged) {
      event.preventDefault();
      event.stopPropagation();
      const position = tabDropPosition(index, along(event), item.getBoundingClientRect().width);
      send({ type: "move_tab", context_id: dragged, column: column.index, position });
    }
  });
}

/**
 * Let a tab be dropped anywhere else on a column, which puts it after the column's last tab.
 */
function dropTabsOn(node: HTMLElement, column: Column): void {
  node.addEventListener("dragover", (event) => {
    if (event.dataTransfer?.types.includes(TAB_DRAG_TYPE)) {
      event.preventDefault();
      node.classList.add("tab-drop-target");
    }
  });
  node.addEventListener("dragleave", (event) => {
    if (!(event.relatedTarget instanceof Node) || !node.contains(event.relatedTarget)) {
      node.classList.remove("tab-drop-target");
    }
  });
  node.addEventListener("drop", (event) => {
    node.classList.remove("tab-drop-target");
    const dragged = event.dataTransfer?.getData(TAB_DRAG_TYPE);
    if (dragged) {
      event.preventDefault();
      send({ type: "move_tab", context_id: dragged, column: column.index });
    }
  });
}

/**
 * Show every tab of a column in a menu, to choose one from, when they do not all fit in its row.
 */
function listTabs(button: HTMLElement, column: Column): void {
  const box = button.getBoundingClientRect();
  const hints = tabHints(layout?.contexts ?? []);
  showMenu(
    new MouseEvent("click", { clientX: isRightToLeft() ? box.right : box.left, clientY: box.bottom + 4 }),
    column.tabs.map((tab) => {
      const hint = hints.get(tab.context_id);
      return {
        label: `${tab.context_id === column.visibleId ? "• " : ""}${tab.title}${hint !== undefined ? ` — ${hint}` : ""}${tab.is_modified ? " ●" : ""}`,
        action: () => {
          picked.set(column.index, tab.context_id);
          send({ type: "focus_tab", context_id: tab.context_id });
          render();
        },
      };
    }),
  );
}

function send(message: object): void {
  if (socket !== null && socket.readyState === WebSocket.OPEN) {
    socket.send(JSON.stringify(message));
  }
}

/**
 * Return the icon a tab is drawn with: an editor's file's own, by its name, or the kind of tab it is.
 */
function tabIcon(tab: ContextSummary): SVGSVGElement {
  return tab.context_type === "editor" && tab.path !== ""
    ? fileIcon(fileIconFor(tab.title), 14)
    : icon(TAB_ICONS[tab.context_type] ?? "editor", 14);
}

/**
 * Scroll a view so that one of its elements sits at the top, centre or bottom, gliding there if `smooth`.
 */
function scrollToElement(container: HTMLElement, target: Element, placement: Placement, smooth = false): void {
  const offset = target.getBoundingClientRect().top - container.getBoundingClientRect().top + container.scrollTop;
  const height = target.getBoundingClientRect().height;
  const room = container.clientHeight - height;
  const top = Math.max(0, placement === "top" ? offset : placement === "bottom" ? offset - room : offset - room / 2);
  if (smooth) {
    glide(container, top);
  } else {
    container.scrollTop = top;
  }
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

function onDiff(message: DiffMessage): void {
  const contextId = message.context_id;
  const existing = diffs.get(contextId);
  if (existing !== undefined) {
    // Sent again, as the file changed or the tab was shown again: the pane and its place are kept.
    existing.show(message);
    return;
  }

  const pane = new DiffPane(message);
  diffs.set(contextId, pane);
  keepView(contextId, { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null }, () => undefined);
}

function scrollPreviewToLine(view: ContentView, line: number, smooth = false): void {
  const source = view.element.querySelector("[data-source]");
  if (source === null) {
    return;
  }

  // Lines in the content are 0-based; lines asked for are 1-based.
  const lined = [...source.querySelectorAll<HTMLElement>("[data-line]")];
  const index = lastAtOrBefore(lined.map((node) => Number(node.dataset.line)), line - 1);
  scrollToElement(view.element, lined[Math.max(index, 0)] ?? source, "center", smooth);
}

function scrollPreviewToAnchor(contextId: string, anchor: string): void {
  const view = views.get(contextId);
  const heading =
    view?.element.querySelector(`[data-anchor="${CSS.escape(anchor)}"]`) ??
    view?.element.querySelector(`[data-anchor="${CSS.escape(normalizeAnchor(anchor))}"]`);
  if (view !== undefined && heading) {
    scrollToElement(view.element, heading, "top", true);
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
  };

  // A preview opens at the line it was opened at, or at the top.
  const line = message.initial_line;
  keepView(contextId, view, () => (line !== null ? scrollPreviewToLine(view, line) : undefined));
}

function scrollPreviewToBlock(contextId: string, block: number, placement: Placement): void {
  const view = views.get(contextId);
  const target = view?.element.querySelector(`[data-block="${block}"]`);
  if (view !== undefined && target) {
    scrollWhenShown(view, () => scrollToElement(view.element, target, placement, true));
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
  const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null };
  const { line, column } = message;
  keepView(contextId, view, () => (line !== null ? pane.goto(line, column ?? 1) : undefined));
}

function onTerminal(message: TerminalMessage): void {
  const contextId = message.context_id;
  let pane = terminals.get(contextId);
  if (pane === undefined) {
    pane = new TerminalPane(contextId, { send });
    terminals.set(contextId, pane);
    const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null };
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
    chooseFile: async () => {
      const chosen = await window.__humbugChooseFile?.();
      return typeof chosen === "string" && chosen !== "" ? chosen : null;
    },
    pathOfFile,
    saveText: async (name, text) => (await window.__humbugSaveText?.(name, text)) === true,
    // Only macOS has a share menu the shell can show.
    share: IS_MAC && window.__humbugShare !== undefined ? (text) => void window.__humbugShare?.(text) : null,
    confirm: (text) => notifications.show("success", text),
  });
  pane.setPromptMarkers(layout?.prompt_markers ?? false);
  conversations.set(contextId, pane);
  const view: ContentView = { element: pane.element, scroller: pane.scroller, scrollTop: 0, pending: null };

  // A conversation opens at its end, where the next prompt goes.
  keepView(contextId, view, () => pane.scrollToEnd());
  if (contextId === layout?.focused_id) {
    drawFocusedStatus();
  }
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
  const note = shown ? t("Loading…") : t("This window cannot show {kind} tabs yet.", { kind: tab.context_type });
  content.append(element("div", "tab-content-note", note));
  return content;
}

/** What brings each tab row's scroll arrows up to date, by the row. */
const tabRowUpdates = new WeakMap<Element, () => void>();

/** Watches the tab rows' sizes, since a row that is narrowed may come to need its arrows. */
const tabRowSizes = new ResizeObserver((entries) => entries.forEach((entry) => tabRowUpdates.get(entry.target)?.()));

/**
 * Scroll a row of tabs most of its width towards its start (-1) or its end (1), whichever way the line runs.
 */
function scrollTabs(bar: HTMLElement, towards: -1 | 1): void {
  const distance = Math.max(bar.clientWidth * 0.7, 80) * towards;
  bar.scrollBy({ left: isRightToLeft() ? -distance : distance, behavior: "smooth" });
}

/**
 * Put a row of tabs between arrows that scroll it, shown only when its tabs do not all fit.
 */
function tabRow(bar: HTMLElement, column: Column): HTMLElement {
  const back = makeButton({ label: t("Scroll the tabs back"), kind: "ghost", size: "sm", icon: "chevronLeft", iconOnly: true, onClick: () => scrollTabs(bar, -1) });
  const forward = makeButton({ label: t("Scroll the tabs forward"), kind: "ghost", size: "sm", icon: "chevronRight", iconOnly: true, onClick: () => scrollTabs(bar, 1) });
  const all: HTMLButtonElement = makeButton({ label: t("Show all tabs"), kind: "ghost", size: "sm", icon: "chevronDown", iconOnly: true, onClick: () => listTabs(all, column) });
  for (const arrow of [back, forward, all]) {
    arrow.classList.add("tab-scroll");
    // The arrows are for the pointer; the keyboard moves through the tabs themselves.
    arrow.tabIndex = -1;
  }

  const row = h("div", { className: "tab-header", children: [back, bar, forward, all] });
  const update = (): void => {
    const state = tabScroll(Math.abs(bar.scrollLeft), bar.clientWidth, bar.scrollWidth);
    row.classList.toggle("overflowing", state.overflowing);
    back.disabled = !state.back;
    forward.disabled = !state.forward;
  };
  bar.addEventListener("scroll", update, { passive: true });
  tabRowUpdates.set(bar, update);
  tabRowSizes.observe(bar);
  requestAnimationFrame(update);
  return row;
}

function renderColumn(column: Column, columnCount: number): HTMLElement {
  const node = element("section", "column");
  const bar = element("div", "tab-bar");
  bar.setAttribute("role", "tablist");
  // A mouse wheel that only scrolls up and down moves along the tabs instead,
  // towards the end of the line as it scrolls down, whichever way the line runs.
  bar.addEventListener("wheel", (event) => {
    if (event.deltaX === 0 && event.deltaY !== 0 && bar.scrollWidth > bar.clientWidth) {
      bar.scrollLeft += isRightToLeft() ? -event.deltaY : event.deltaY;
      event.preventDefault();
    }
  }, { passive: false });
  const hints = tabHints(layout?.contexts ?? []);
  let shown: HTMLElement | null = null;
  for (const [index, tab] of column.tabs.entries()) {
    const active = tab.context_id === column.visibleId;
    const item = element("div", ["tab-item", active ? "active" : "", tab.is_modified ? "modified" : ""].filter((name) => name !== "").join(" "));
    if (active) {
      shown = item;
    }

    const label = element("button", "tab");
    label.type = "button";
    label.append(tabIcon(tab), h("span", { className: "tab-title", text: tab.title }));
    const hint = hints.get(tab.context_id);
    if (hint !== undefined) {
      label.append(h("span", { className: "tab-hint", text: hint }));
    }

    label.title = [tab.path || tab.title, tab.is_modified ? t("Unsaved changes") : "", tab.is_ephemeral ? t("Preview: opening another file replaces it") : ""]
      .filter((line) => line !== "")
      .join("\n");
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
    const close = makeButton({
      label: tab.is_modified ? t("Close {title} (unsaved changes)", { title: tab.title }) : t("Close {title}", { title: tab.title }),
      kind: "ghost",
      size: "sm",
      icon: "close",
      iconOnly: true,
      onClick: () => closeTab(tab.context_id),
    });
    close.classList.add("tab-close");
    item.append(label, close);
    dragTab(item, tab, column, index);
    bar.append(item);
  }

  // The shown tab is scrolled into the bar once the bar is in the page.
  requestAnimationFrame(() => shown?.scrollIntoView({ block: "nearest", inline: "nearest", behavior: "smooth" }));

  // Working in a tab's content makes it the focused tab, so the window's
  // commands act on the tab the user is working in.
  const report = (event: Event): void => {
    if (!bar.contains(event.target as Node)) {
      reportFocus(column.visibleId);
    }
  };
  node.addEventListener("pointerdown", report);
  node.addEventListener("focusin", report);
  dropTabsOn(node, column);
  node.append(tabRow(bar, column));
  if (column.visibleId !== null && findBar.contextId() === column.visibleId) {
    node.append(findBar.element);
  }

  const visible = column.tabs.find((tab) => tab.context_id === column.visibleId);
  if (visible !== undefined && FILE_TABS.has(visible.context_type) && visible.file !== "") {
    node.append(breadcrumbBar(visible.file));
  }

  const content = visible ? renderTabContent(visible) : emptyColumn();
  if (visible) {
    shownContent.set(visible.context_id, content);
    // A tab newly shown in a column fades in; one redrawn where it already was stays still.
    if (previouslyShown !== null && !previouslyShown.has(visible.context_id)) {
      playEntrance(content);
      shown?.classList.add("just-shown");
    }
  }

  node.append(content);
  return node;
}

/** The commands an empty column offers, as ways to start. */
const STARTING_COMMANDS = ["newConversation", "quickSwitcher", "newFile", "newTerminal", "searchMindspace"];

/**
 * Return what an empty column shows: Humbug's mark and the commands that open something, with their shortcuts.
 */
function emptyColumn(): HTMLElement {
  const actions = COMMANDS.filter((command) => STARTING_COMMANDS.includes(command.id))
    .sort((a, b) => STARTING_COMMANDS.indexOf(a.id) - STARTING_COMMANDS.indexOf(b.id))
    .map((command) => {
      const row = h("button", {
        className: "empty-action",
        attributes: { type: "button" },
        children: [h("span", { text: commandLabel(command).replace(/…$/, "") }), h("kbd", { text: shortcutLabel(command, IS_MAC) })],
      });
      row.addEventListener("click", () => commandAction(command.id)?.());
      return row;
    });
  return h("div", {
    className: "empty-column",
    children: [
      humbugLogo(112),
      h("div", { className: "empty-brand", text: "Humbug" }),
      h("div", { className: "empty-title", text: t("No tabs are open. Start with one of these:") }),
      h("div", { className: "empty-actions", children: actions }),
    ],
  });
}

/**
 * Make a tab the focused one, if it is not already.
 */
function reportFocus(contextId: string | null): void {
  if (layout !== null && contextId !== null && layout.focused_id !== contextId) {
    layout.focused_id = contextId;
    send({ type: "focus_tab", context_id: contextId });
    drawFocusedStatus();
  }
}

let columnShares: number[] = [];

/**
 * Make the boundary between two columns, which the user drags to share the width between them.
 */
function columnSash(nodes: HTMLElement[], boundary: number): HTMLElement {
  let startShares = columnShares;
  let total = 0;
  return makeSash({
    label: t("Resize columns {first} and {second}", { first: boundary + 1, second: boundary + 2 }),
    start: () => {
      startShares = columnShares;
      total = nodes.reduce((sum, node) => sum + node.getBoundingClientRect().width, 0);
    },
    drag: (delta) => {
      columnShares = dragBoundary(startShares, boundary, delta, total);
      nodes.forEach((node, index) => (node.style.flexGrow = String(columnShares[index])));
    },
    end: () => undefined,
    reset: () => {
      columnShares = columnShares.map(() => 1);
      nodes.forEach((node) => (node.style.flexGrow = "1"));
    },
  });
}

function render(): void {
  if (layout === null) {
    return;
  }

  // The columns are drawn again, which takes the keyboard focus from what
  // the user was typing in; it is given back once they are.
  const active = document.activeElement;
  const typingIn = active instanceof HTMLElement && workspace.contains(active) ? active : null;

  for (const view of views.values()) {
    if (view.scroller.isConnected) {
      view.scrollTop = view.scroller.scrollTop;
    }
  }

  const columns = arrangeColumns(layout, picked);
  previouslyShown = columnsDrawn ? new Set(shownIds.split("\n")) : null;
  columnsDrawn = true;
  const main = element("main", "columns");
  columnShares = sharesFor(columnShares, columns.length);
  // The rows drawn before are gone, so their sizes need watching no longer.
  tabRowSizes.disconnect();
  const nodes = columns.map((column) => renderColumn(column, columns.length));
  nodes.forEach((node, index) => {
    node.style.flexGrow = String(columnShares[index]);
    if (index > 0) {
      main.append(columnSash(nodes, index - 1));
    }

    main.append(node);
  });
  workspace.replaceChildren(main);
  if (typingIn !== null && typingIn.isConnected && document.activeElement !== typingIn) {
    typingIn.focus({ preventScroll: true });
  }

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

  schedulePictures();
}

/** The commands that can be run over the tab views, as none of them acts on a tab. */
const TAB_VIEWS_COMMANDS = new Set(["tabOverview", "tabCarousel", "settings", "about", "customiseColours"]);

/** The element each shown tab's content is drawn in, for taking its picture. */
const shownContent = new Map<string, HTMLElement>();

/** The picture of each tab as it last looked, for the tab views' cards. */
const pictures = new Map<string, string>();
let pictureTimer = 0;

/**
 * Take pictures of the shown tabs once the window has been still for a moment, as the Qt desktop keeps its thumbnails.
 */
function schedulePictures(): void {
  window.clearTimeout(pictureTimer);
  pictureTimer = window.setTimeout(() => void takePictures(), 700);
}

/**
 * Take a picture of each tab that is shown, unless something covers the columns.
 */
async function takePictures(): Promise<void> {
  const capture = window.__humbugCapture;
  if (capture === undefined || tabViews.isOpen() || document.querySelector("dialog[open], .hb-menu, .quick-switcher-overlay") !== null) {
    return;
  }

  const shown = [...shownContent].filter(([, content]) => content.isConnected);
  shownContent.clear();
  for (const [contextId, content] of shown) {
    shownContent.set(contextId, content);
    const { x, y, width, height } = content.getBoundingClientRect();
    if (width < 1 || height < 1) {
      continue;
    }

    try {
      const picture = await capture({ x, y, width, height });
      if (typeof picture === "string" && picture.startsWith("data:image/png;base64,")) {
        pictures.set(contextId, picture);
      }
    } catch {
      // A picture that cannot be taken leaves the card with its icon instead.
    }
  }
}

/** The overview and the carousel of the open tabs. */
const tabViews = new TabViews({
  focus: (contextId) => {
    picked.clear();
    send({ type: "focus_tab", context_id: contextId });
  },
  close: (contextId) => closeTab(contextId),
  iconFor: (card: TabCard) => card.contextType === "editor" ? fileIcon(fileIconFor(card.title), 16) : icon(TAB_ICONS[card.contextType] ?? "editor", 16),
  pictureOf: (contextId) => pictures.get(contextId),
});

/**
 * Show the open tabs as an overview or a carousel, with a fresh picture of the tabs on screen.
 */
function showTabViews(mode: TabViewMode): void {
  if (layout === null) {
    return;
  }

  const opening = !tabViews.isOpen();
  window.clearTimeout(pictureTimer);
  const show = (): void => tabViews.toggle(mode, tabCards(layout?.contexts ?? [], layout?.focused_id ?? null));
  if (opening) {
    void takePictures().then(show);
  } else {
    show();
  }
}

function onLayout(message: LayoutMessage): void {
  const previous = layout;
  layout = message;
  // A conversation that finishes, or comes to wait for an approval, while the user is elsewhere is told about.
  const notices = previous !== null && previous.mindspace === message.mindspace ? activityNotices(conversationActivity, message.contexts) : [];
  conversationActivity = activities(message.contexts);
  if (!document.hasFocus()) {
    notices.forEach(notifyOf);
  }

  const open = new Set(message.contexts.map((context) => context.context_id));
  for (const contextId of [...pictures.keys()]) {
    if (!open.has(contextId)) {
      pictures.delete(contextId);
    }
  }

  tabViews.update(tabCards(message.contexts, message.focused_id));
  const finding = findBar.contextId();
  if (finding !== null && !open.has(finding)) {
    findReturn = null;
    findBar.close();
  }

  for (const id of [...views.keys()]) {
    if (!open.has(id)) {
      views.delete(id);
      conversations.delete(id);
      editors.get(id)?.dispose();
      editors.delete(id);
      diffs.get(id)?.dispose();
      diffs.delete(id);
      terminals.delete(id);
    }
  }

  for (const context of contextsToShow(previous, message)) {
    picked.set(context.column, context.context_id);
  }

  if (previous?.prompt_markers !== message.prompt_markers) {
    for (const pane of conversations.values()) {
      pane.setPromptMarkers(message.prompt_markers);
    }
  }

  render();
}

function connect(url: string): void {
  showStatus(t("Connecting to Humbug…"));
  socketUrl = url;
  socket = new WebSocket(url);
  let connected = false;
  socket.addEventListener("open", () => {
    connected = true;
    failedConnections = 0;
  });
  socket.addEventListener("message", (event: MessageEvent) => {
    const message = typeof event.data === "string" ? parseServerMessage(event.data) : null;
    if (message === null) {
      console.warn("Ignored a message from Humbug that this window does not understand");
      return;
    }

    switch (message.type) {
      case "error":
        savingSettings = 0;
        console.warn(`Humbug reported an error: ${message.message}`);
        showError(message.message);
        return;

      case "layout":
        if (chooseLanguage(message.language)) {
          reloadInLanguage();
          return;
        }

        drawTitleBar(message);
        // Pictures of the tabs taken in other colours no longer show them as they look.
        if (message.theme !== theme || JSON.stringify(message.palette) !== JSON.stringify(palette)) {
          pictures.clear();
        }

        theme = message.theme;
        palette = message.palette;
        applyTheme();
        applyFont(message.font_size, message.font_ligatures);
        if (message.mindspace === "") {
          forgetMindspace();
          layout = message;
          // A layout sent again while the picker is open leaves what the user has typed or browsed to.
          if (!picker.isOpen()) {
            showPicker();
          }

          return;
        }

        if (layout === null || layout.mindspace !== message.mindspace) {
          forgetMindspace();
          conversationsPanel.reset();
          vcsPanel.reset();
          journalPanel.reset();
          trashPanel.reset();
          searchPanel.reset();
          // Humbug sends the branch once it finds the new mindspace's repository, if it has one.
          statusBar.setGit(false, "", 0);
          picker.close();
          showWorkspace(message.mindspace);
          // The open mindspace is left out of the recent ones, so the menu bar's list changes with it.
          send({ type: "list_mindspaces" });
          const name = message.mindspace.split(/[\\/]/).filter((part) => part !== "").pop() ?? message.mindspace;
          filesPanel.start(name);
          previewPanel.start(name);
        }

        onLayout(message);
        drawFocusedStatus();
        if (message.tour_due && !tourOffered) {
          tourOffered = true;
          // The tour waits for the window to settle into the mindspace before it starts.
          window.setTimeout(() => {
            if (!document.querySelector("dialog[open], .hb-tour")) {
              startTour();
            }
          }, 600);
        }

        return;

      case "mindspaces":
        recentMindspaces = message.recent;
        picker.showRecent(message);
        window.__humbugRecentMindspaces?.(message.recent);
        return;

      case "user_settings":
        if (pickerWaiting) {
          pickerWaiting = false;
          openColourPicker(message.settings);
        }

        settingsDialog.showUser(message.settings);
        settingsSaved();
        return;

      case "mindspace_settings":
        settingsDialog.showMindspace(message.settings);
        settingsSaved();
        return;

      case "backend_status":
        settingsDialog.backendStatus(message);
        return;

      case "log":
        reports.receiveLog(message);
        return;

      case "usage":
        reports.receiveUsage(message);
        return;

      case "conversations":
        conversationsPanel.receive(message);
        return;

      case "conversation_confirm": {
        const { kind, path, also, kept } = message;
        const name = path.split("/").pop() ?? path;
        const lines = [
          kind === "folder"
            ? t("Delete the empty folder \"{name}\"? It moves to the trash, and the Trash panel can restore it.", { name })
            : t(
              "Delete the conversation \"{name}\"? It moves to the trash, and the Trash panel can restore it. Its tab closes if it is open.",
              { name: name.replace(/\.conv$/, "") },
            ),
        ];
        if (also.length > 0) {
          lines.push(t("These conversations delegated from it go too: {names}.", { names: also.join(", ") }));
        }

        if (kept.length > 0) {
          lines.push(t("These stay, as they were also delegated from another: {names}.", { names: kept.join(", ") }));
        }

        ask(lines.join("\n\n"), [[t("Delete"), "delete", true], [t("Cancel"), null, false]], (choice) => {
          if (choice !== null) {
            send({ type: "conversation_file_action", action: "delete", path, confirmed: true });
          }
        });
        return;
      }

      case "vcs":
        vcsPanel.receive(message);
        return;

      case "journal":
        journalPanel.receive(message);
        return;

      case "journal_confirm": {
        const { action, sequence, path, count } = message;
        const changes = plural(count, "{count} change", "{count} changes");
        const [question, label] = {
          revert: [t("Revert {path}? This undoes {changes} made together.", { path, changes }), t("Revert")],
          restore: [
            t("Restore every file to how it was just after this change to {path}? This undoes the {changes} made since.", { path, changes }),
            t("Restore"),
          ],
          forget_through: [
            t(
              "Forget this change to {path} and every change before it ({changes})? Those changes can no longer be reverted, and any content held only by the journal is deleted. This cannot be undone.",
              { path, changes },
            ),
            t("Forget"),
          ],
          forget_all: [
            t(
              "Forget every recorded change ({changes})? Those changes can no longer be reverted, and any content held only by the journal is deleted. This cannot be undone.",
              { changes },
            ),
            t("Forget"),
          ],
        }[action];
        ask(question, [[label, action, true], [t("Cancel"), null, false]], (choice) => {
          if (choice !== null) {
            send({ type: "journal_action", action, sequence, confirmed: true });
          }
        });
        return;
      }

      case "trash":
        trashPanel.receive(message);
        return;

      case "quick_switcher_results":
        quickSwitcher.receive(message);
        return;

      case "save_as_confirm": {
        const { context_id: contextId, path } = message;
        ask(
          t("{path} already exists. Replace it?", { path }),
          [[t("Replace"), "replace", true], [t("Cancel"), null, false]],
          (choice) => {
            if (choice !== null) {
              send({ type: "editor_save_as", context_id: contextId, path, confirmed: true });
            }
          },
        );
        return;
      }

      case "file_confirm": {
        if (message.action === "delete") {
          const { kind, path, name } = message;
          ask(
            kind === "folder"
              ? t("Delete the empty folder \"{name}\"? The deletion is recorded in the journal, so the Journal panel can undo it.", { name })
              : t(
                "Delete the file \"{name}\"? Its tab closes, without saving, if it is open. The deletion is recorded in the journal, so the Journal panel can undo it.",
                { name },
              ),
            [[t("Delete"), "delete", true], [t("Cancel"), null, false]],
            (choice) => {
              if (choice !== null) {
                send({ type: "file_action", action: "delete", path, confirmed: true });
              }
            },
          );
        } else if (message.action === "move") {
          const { kind, path, target, name } = message;
          ask(
            `${kind === "folder" ? t("Are you sure you want to move the folder '{name}'?", { name }) : t("Are you sure you want to move the file '{name}'?", { name })}\n\n${t("From:")} ${path}\n\n${t("To:")} ${target || folderName(layout?.mindspace ?? "")}`,
            [[t("Move"), "move", true], [t("Cancel"), null, false]],
            (choice) => {
              if (choice !== null) {
                send({ type: "file_action", action: "move", path, target, confirmed: true });
              }
            },
          );
        } else {
          const { path, name, old_extension: from, new_extension: to } = message;
          ask(
            t("You are changing the file extension from '{from}' to '{to}'. Rename anyway?", {
              from: from || t("none"),
              to: to || t("none"),
            }),
            [[t("Rename"), "rename", true], [t("Cancel"), null, false]],
            (choice) => {
              if (choice !== null) {
                send({ type: "file_action", action: "rename", path, name, confirmed: true });
              }
            },
          );
        }

        return;
      }

      case "confirm_quit": {
        const { unsaved, responding } = message;
        const lines = [t("Quit Humbug?")];
        if (unsaved.length > 0) {
          lines.push(t("Unsaved changes: {names}.", { names: unsaved.join(", ") }));
        }

        if (responding.length > 0) {
          lines.push(t("Still responding, and will be stopped: {names}.", { names: responding.join(", ") }));
        }

        const choices: Choice[] =
          unsaved.length > 0
            ? [[t("Save and Quit"), "save", true], [t("Quit Without Saving"), "discard", false], [t("Cancel"), null, false]]
            : [[t("Quit"), "discard", true], [t("Cancel"), null, false]];
        ask(lines.join("\n\n"), choices, (choice) => {
          if (choice !== null) {
            send({ type: "quit", choice });
          }
        });
        return;
      }

      case "trash_confirm": {
        const { action, name, title } = message;
        const question =
          action === "empty"
            ? t("Delete everything in the trash forever? This cannot be undone.")
            : t("Delete {title} forever? This cannot be undone.", { title });
        ask(question, [[action === "empty" ? t("Empty Trash") : t("Delete Forever"), action, true], [t("Cancel"), null, false]], (choice) => {
          if (choice !== null) {
            send({ type: "trash_action", action, name, confirmed: true });
          }
        });
        return;
      }

      case "journal_result":
        showError(message.message, false);
        return;

      case "search_results":
        searchPanel.receive(message);
        return;

      case "folders_browsed":
        picker.showFolders(message);
        return;

      case "not_a_mindspace": {
        const path = message.path;
        ask(
          t("{path} is not a mindspace yet. Make it one? Humbug will add a .humbug folder to it.", { path }),
          [[t("Make It a Mindspace"), "create", true], [t("Cancel"), null, false]],
          (choice) => {
            if (choice !== null) {
              send({ type: "open_mindspace", path, create: true });
            }
          },
        );
        return;
      }

      case "folder":
        filesPanel.receive(message);
        previewPanel.receive(message);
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
        const pane = diffs.get(message.context_id);
        if (view !== undefined && pane !== undefined) {
          scrollWhenShown(view, () => pane.scrollToLine(message.line));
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
          scrollWhenShown(view, () => scrollPreviewToLine(view, line, true));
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

      case "editor_select": {
        const view = views.get(message.context_id);
        const pane = editors.get(message.context_id);
        if (view !== undefined && pane !== undefined) {
          const { line, column, length } = message;
          scrollWhenShown(view, () => pane.select(line, column, length));
        }

        return;
      }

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

      case "attachments":
        conversations.get(message.context_id)?.setAttachments(message.attachments);
        return;

      case "attachment_confirm": {
        const { context_id: contextId, path, name, size_kb: size } = message;
        ask(
          t("'{name}' is {size}KB, which exceeds the recommended 100KB limit. Large files may use a lot of context window. Attach anyway?", { name, size }),
          [[t("Attach"), "attach", true], [t("Cancel"), null, false]],
          (choice) => {
            if (choice !== null) {
              send({ type: "conversation_action", context_id: contextId, action: "attach", path, confirmed: true });
            }
          },
        );
        return;
      }

      case "message_confirm": {
        const { context_id: contextId, message_id: messageId, action, count } = message;
        const question = action === "delete"
          ? plural(count, "Delete this prompt and the {count} message after it? This cannot be undone.", "Delete this prompt and the {count} messages after it? This cannot be undone.")
          : plural(count, "Asking again replaces this reply and the {count} message after it. Ask again?", "Asking again replaces this reply and the {count} messages after it. Ask again?");
        const go = action === "delete" ? t("Delete") : t("Ask Again");
        ask(question, [[go, "go", true], [t("Cancel"), null, false]], (choice) => {
          if (choice !== null) {
            send({ type: "conversation_action", context_id: contextId, action, message_id: messageId, confirmed: true });
          }
        });
        return;
      }

      case "conversation_edit":
        conversations.get(message.context_id)?.beginEdit(message.message_id, message.text);
        return;

      case "conversation_state":
        conversations.get(message.context_id)?.setState(message);
        if (message.context_id === layout?.focused_id) {
          drawFocusedStatus();
        }

        return;

      case "git_summary":
        statusBar.setGit(message.available, message.branch, message.changes);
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
  socket.addEventListener("close", () => {
    layout = null;
    socket = null;
    if (reloading) {
      location.reload();
      return;
    }

    // The server takes one window at a time, so a window that reloaded may
    // be refused until the server has let its last connection go.
    if (!connected && failedConnections < 20) {
      failedConnections += 1;
      window.setTimeout(() => connect(url), 250);
      return;
    }

    showStatus(t("Humbug has stopped. Close this window and run python -m ui to start it again."));
  });
}

const url = window.__HUMBUG_UI_URL__;
if (url === undefined) {
  showStatus(t("This window was not started by Humbug. Run python -m ui to open it."));
} else {
  connect(url);
}
