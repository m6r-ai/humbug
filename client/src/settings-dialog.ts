import { h } from "./dom.ts";
import { t } from "./i18n.ts";
import type { BackendSettings, BackendStatusMessage, MindspaceSettingsValues, UserSettingsValues } from "./protocol.ts";
import { SettingsForm } from "./settings-form.ts";
import { providerName } from "./settings.ts";
import { makeButton } from "./ui/button.ts";
import { icon } from "./ui/icons.ts";
import type { IconName } from "./ui/icons.ts";
import { openModal } from "./ui/modal.ts";
import type { Modal } from "./ui/modal.ts";
import { choice, lines, number, section, setting, text, toggle, wideSetting } from "./settings-rows.ts";
import { LANGUAGE_NAMES, THEME_LABELS, keyToSend, linesToList } from "./user-settings.ts";

/**
 * What the settings dialog asks of Humbug.
 */
export interface SettingsDialogActions {
  saveUser(settings: Record<string, unknown>): void;
  saveMindspace(settings: Record<string, unknown>): void;
  /** Open the colour picker over the dialog. */
  customiseColours(): void;
  /** Act on an AI backend: test it, update or remove its fetched models, or pull an Ollama model. */
  backend(action: BackendStatusMessage["action"], backend: string, details: { api_key?: string; url?: string; model?: string }): void;
}

/** What a backend's card shows of the actions taken on it. */
interface BackendCard {
  element: HTMLElement;
  value(): Record<string, unknown>;
  status(message: BackendStatusMessage): void;
}

/** A page of the settings dialog. */
export type SettingsSection =
  | "display"
  | "backends"
  | "files"
  | "network"
  | "model"
  | "tools"
  | "editor"
  | "conversation"
  | "diff"
  | "terminal"
  | "journal";

interface PageInfo {
  id: SettingsSection;
  label: string;
  icon: IconName;
  description: string;
}

const USER_PAGES: PageInfo[] = [
  { id: "display", label: t("Display"), icon: "palette", description: t("How Humbug looks, in every window.") },
  { id: "backends", label: t("AI Backends"), icon: "plug", description: t("The AI services Humbug can use, and how it reaches them.") },
  { id: "files", label: t("File Access"), icon: "shield", description: t("Which files outside the mindspace the AI may read.") },
  { id: "network", label: t("Network Access"), icon: "globe", description: t("Which web addresses the AI may fetch without asking.") },
];

const MINDSPACE_PAGES: PageInfo[] = [
  { id: "model", label: t("AI Model"), icon: "sparkle", description: t("The model, reasoning and temperature new conversations start with.") },
  { id: "tools", label: t("AI Tools"), icon: "tools", description: t("What the AI may do in this mindspace.") },
  { id: "editor", label: t("Editor"), icon: "editor", description: t("How the Tab key indents in an editor, and its backups.") },
  { id: "conversation", label: t("Conversation"), icon: "conversations", description: t("How conversations are shown.") },
  { id: "diff", label: t("Diff"), icon: "diff", description: t("How a diff is laid out when it opens.") },
  { id: "terminal", label: t("Terminal"), icon: "terminal", description: t("The width, history and closing of terminals.") },
  { id: "journal", label: t("Journal"), icon: "journal", description: t("How often the change journal looks for changes, and what it leaves out.") },
];

/**
 * The settings dialog: the user's settings, shared by every Humbug window and the Qt desktop, and the open mindspace's.
 *
 * Its pages are listed down its side in two groups, all mindspaces and this
 * mindspace, as in the Qt desktop.  Apply saves what was changed and keeps it
 * open; OK saves and closes it.  An API key is never shown: a backend says
 * whether it has one, and a key typed in replaces it.  Settings arriving while
 * the user has changed that group are not drawn over their changes.
 */
export class SettingsDialog {
  private readonly actions: SettingsDialogActions;
  private modal: Modal | null = null;
  private readonly nav = h("nav", { className: "settings-nav", attributes: { "aria-label": t("Settings pages") } });
  private readonly pages = new Map<SettingsSection, HTMLElement>();
  private readonly navItems = new Map<SettingsSection, HTMLButtonElement>();
  private readonly search = h("input", {
    className: "hb-input settings-search",
    attributes: { type: "search", placeholder: t("Search settings"), "aria-label": t("Search settings"), spellcheck: "false" },
  });
  private query = "";
  private current: SettingsSection = "display";
  private readonly applyButton = makeButton({ label: t("Apply"), kind: "secondary", disabled: true, onClick: () => this.save(false) });
  private collectUser: (() => Record<string, unknown> | null) | null = null;
  private collectMindspace: (() => Record<string, unknown> | null) | null = null;
  private userChanged = false;
  private mindspaceChanged = false;
  private readonly backendCards = new Map<string, BackendCard>();

  constructor(actions: SettingsDialogActions) {
    this.actions = actions;
  }

  /** Whether the dialog is open. */
  isOpen(): boolean {
    return this.modal !== null;
  }

  /**
   * Open the dialog at a page, with this mindspace's pages if one is open; the settings arrive from Humbug.
   */
  open(section: SettingsSection, hasMindspace: boolean): void {
    if (this.modal !== null) {
      this.select(section);
      return;
    }

    this.pages.clear();
    this.navItems.clear();
    this.userChanged = false;
    this.mindspaceChanged = false;
    this.collectUser = null;
    this.collectMindspace = null;
    this.applyButton.disabled = true;
    const groups: [string, PageInfo[]][] = [[t("All Mindspaces"), USER_PAGES]];
    if (hasMindspace) {
      groups.push([t("This Mindspace"), MINDSPACE_PAGES]);
    }

    const page = h("div", { className: "settings-pages" });
    this.search.value = "";
    this.query = "";
    this.search.oninput = () => {
      this.query = this.search.value.trim().toLowerCase();
      this.filter();
    };
    this.nav.replaceChildren(this.search);
    for (const [title, infos] of groups) {
      this.nav.append(h("div", { className: "settings-nav-group", text: title }));
      for (const info of infos) {
        const item = h("button", {
          className: "settings-nav-item",
          attributes: { type: "button" },
          children: [icon(info.icon, 16), h("span", { text: info.label })],
        });
        item.addEventListener("click", () => this.select(info.id));
        this.nav.append(item);
        this.navItems.set(info.id, item);
        const body = h("section", {
          className: "settings-page",
          attributes: { "aria-label": info.label },
          children: [
            h("header", {
              className: "settings-page-header",
              children: [h("h3", { text: info.label }), h("p", { text: info.description })],
            }),
            h("div", { className: "settings-page-body", children: [h("p", { className: "settings-loading", text: t("Loading…") })] }),
          ],
        });
        body.hidden = true;
        page.append(body);
        this.pages.set(info.id, body);
      }
    }

    const ok = makeButton({ label: t("OK"), kind: "primary", onClick: () => this.save(true) });
    const cancel = makeButton({ label: t("Cancel"), kind: "ghost", onClick: () => this.modal?.close() });
    const content = h("div", { className: "settings-dialog", children: [this.nav, page] });
    content.addEventListener("input", (event) => this.noteChange(event.target));
    content.addEventListener("change", (event) => this.noteChange(event.target));
    this.modal = openModal({
      title: t("Settings"),
      icon: "settings",
      body: content,
      size: "wide",
      footer: [h("span", { className: "settings-footer-note", text: t("Settings for all mindspaces are shared with every Humbug window.") }), cancel, this.applyButton, ok],
      onClose: () => {
        this.modal = null;
      },
    });
    this.select(this.pages.has(section) ? section : "display");
  }

  /** Show the user's settings Humbug sent, unless the user has changed them since. */
  showUser(settings: UserSettingsValues): void {
    if (this.modal === null || this.userChanged) {
      return;
    }

    const language = choice(settings.languages.map((code) => [code, LANGUAGE_NAMES[code] ?? code]), settings.language);
    const [smallest, largest] = settings.font_sizes;
    const fontSize = number(settings.font_size ?? 13, [smallest, largest], 0.5);
    const systemSize = toggle(settings.font_size === null);
    const ligatures = toggle(settings.font_ligatures);
    const theme = choice(settings.themes.map((name) => [name, THEME_LABELS[name] ?? name]), settings.theme);
    const colours = makeButton({ label: t("Customise Colours…"), kind: "secondary", size: "sm", onClick: () => this.actions.customiseColours() });
    const order = choice([["directories_first", t("Folders first")], ["alphabetical", t("Alphabetical")]], settings.file_sort_order);
    const updates = toggle(settings.check_for_updates);
    const sizeFollows = (): void => {
      fontSize.disabled = systemSize.checked;
    };
    systemSize.addEventListener("change", sizeFollows);
    sizeFollows();
    this.fill(
      "display",
      setting(t("Language"), language, t("The language of every Humbug window.")),
      setting(t("Use the default font size"), systemSize, t("Draw text at the window's own size.")),
      setting(t("Font size"), fontSize, t("Points, from {smallest} to {largest}.  Every Humbug window uses it.", { smallest, largest })),
      setting(t("Font ligatures"), ligatures, t("Join characters such as => and != in code.")),
      setting(t("Theme"), theme, t("The colours of every Humbug window.")),
      setting(t("Colours"), colours, t("Choose a preset, save colour themes, or pick each colour of the custom theme.")),
      setting(t("Sort files"), order, t("How the Files panel orders a folder's contents.")),
      setting(t("Check for updates"), updates, t("Whether the Qt desktop looks for a new Humbug when it starts.  This window does not look.")),
    );

    this.backendCards.clear();
    const backends = settings.backends.map((backend) => this.backend(backend));
    for (const [index, card] of backends.entries()) {
      this.backendCards.set(settings.backends[index].id, card);
    }

    this.fill("backends", ...backends.map((fields) => fields.element));

    const fileAccess = toggle(settings.allow_external_file_access);
    const fileAllow = lines(settings.external_file_allowlist, "~/Documents/**");
    const fileDeny = lines(settings.external_file_denylist, "~/.ssh/**");
    this.fill(
      "files",
      setting(t("Allow AI to read files outside the mindspace"), fileAccess, t("Paths that are allowed and not denied can be read without asking.")),
      wideSetting(t("Allowed paths"), fileAllow, t("Glob patterns, one per line.")),
      wideSetting(t("Always denied paths"), fileDeny, t("Glob patterns, one per line.  These win over allowed paths.")),
    );

    const webAccess = toggle(settings.allow_external_http_access);
    const webAllow = lines(settings.external_http_allowlist, "api.example.com");
    const webDeny = lines(settings.external_http_denylist, "localhost");
    this.fill(
      "network",
      setting(t("Allow AI to fetch allowed addresses without asking"), webAccess, t("Other requests, and every change, are always asked about.")),
      wideSetting(t("Auto-approved addresses"), webAllow, t("One per line, e.g. api.example.com or https://api.example.com:8443")),
      wideSetting(t("Always denied addresses"), webDeny, t("One per line, e.g. localhost or 10.0.0.0/8")),
    );

    this.collectUser = () => ({
      theme: theme.value,
      themes: settings.themes,
      language: language.value,
      font_size: systemSize.checked ? null : Math.min(largest, Math.max(smallest, Number(fontSize.value) || 13)),
      font_ligatures: ligatures.checked,
      check_for_updates: updates.checked,
      file_sort_order: order.value,
      allow_external_file_access: fileAccess.checked,
      external_file_allowlist: linesToList(fileAllow.value),
      external_file_denylist: linesToList(fileDeny.value),
      allow_external_http_access: webAccess.checked,
      external_http_allowlist: linesToList(webAllow.value),
      external_http_denylist: linesToList(webDeny.value),
      backends: backends.map((fields) => fields.value()),
    });
  }

  /** Show the open mindspace's settings Humbug sent, unless the user has changed them since. */
  showMindspace(settings: MindspaceSettingsValues): void {
    if (this.modal === null || this.mindspaceChanged || !this.pages.has("model")) {
      return;
    }

    const model = new SettingsForm(settings.ai);
    this.fill("model", model.element);

    const tools = settings.tools.map((tool) => ({ name: tool.name, input: toggle(tool.enabled), tool }));
    this.fill("tools", ...tools.map(({ input, tool }) => setting(tool.label, input)));

    const softTabs = toggle(settings.soft_tabs);
    const tabSize = number(settings.tab_size, settings.limits.tab_size, 1);
    const backup = toggle(settings.auto_backup);
    const backupInterval = number(settings.auto_backup_interval, settings.limits.auto_backup_interval, 60);
    this.fill(
      "editor",
      section(t("Indentation")),
      setting(t("Use spaces for tabs"), softTabs, t("The Tab key inserts spaces rather than a tab.")),
      setting(t("Tab size"), tabSize, t("Spaces to a tab stop.")),
      section(t("Backup")),
      setting(t("Back up unsaved changes"), backup, t("The Qt desktop's editors keep a copy of unsaved text in the mindspace.  This window's editors do not.")),
      setting(t("Seconds between backups"), backupInterval),
    );

    const promptMarkers = toggle(settings.prompt_markers_visible);
    this.fill(
      "conversation",
      setting(t("Show prompt markers"), promptMarkers, t("The Qt desktop marks each of your prompts beside a conversation's scroll bar.  This window does not.")),
    );

    const layout = choice([["inline", t("Inline")], ["side", t("Side by side")]], settings.diff_side_by_side ? "side" : "inline");
    this.fill("diff", setting(t("Layout"), layout, t("A diff can still be switched from its toolbar.")));

    const fixed = toggle(settings.terminal_fixed_width_enabled);
    const width = number(settings.terminal_fixed_width, settings.limits.terminal_fixed_width, 2);
    const limited = toggle(settings.terminal_scrollback_enabled);
    const scrollback = number(settings.terminal_scrollback_lines, settings.limits.terminal_scrollback_lines, 100);
    const closeOnExit = toggle(settings.terminal_close_on_exit);
    this.fill(
      "terminal",
      setting(t("Minimum width"), fixed, t("Keep a terminal at least this many columns wide.")),
      setting(t("Columns"), width),
      setting(t("Limit scrollback"), limited, t("Keep only the most recent lines.")),
      setting(t("Lines kept"), scrollback),
      setting(t("Close when the shell exits"), closeOnExit),
    );

    const interval = number(settings.journal_checkpoint_interval, settings.limits.journal_checkpoint_interval, 1);
    const pruned = lines(settings.journal_pruned_paths, "node_modules");
    this.fill(
      "journal",
      setting(t("Seconds between checks"), interval, t("How often the journal looks for changes made outside Humbug.")),
      wideSetting(t("Paths not watched"), pruned, t("One per line.  .git and .humbug are never watched.")),
    );

    this.collectMindspace = () => {
      for (const [input, page] of [[tabSize, "editor"], [backupInterval, "editor"], [width, "terminal"], [scrollback, "terminal"], [interval, "journal"]] as const) {
        if (!input.checkValidity()) {
          this.select(page);
          input.reportValidity();
          return null;
        }
      }

      const ai = settings.ai.models.length === 0 ? settings.ai.settings : model.value();
      if (ai === null) {
        this.select("model");
        return null;
      }

      return {
        ai,
        tools: Object.fromEntries(tools.map(({ name, input }) => [name, input.checked])),
        soft_tabs: softTabs.checked,
        tab_size: Number(tabSize.value),
        auto_backup: backup.checked,
        auto_backup_interval: Number(backupInterval.value),
        prompt_markers_visible: promptMarkers.checked,
        diff_side_by_side: layout.value === "side",
        terminal_fixed_width_enabled: fixed.checked,
        terminal_fixed_width: Number(width.value),
        terminal_scrollback_enabled: limited.checked,
        terminal_scrollback_lines: Number(scrollback.value),
        terminal_close_on_exit: closeOnExit.checked,
        journal_checkpoint_interval: Number(interval.value),
        journal_pruned_paths: linesToList(pruned.value),
      };
    };
  }

  private fill(section: SettingsSection, ...rows: HTMLElement[]): void {
    this.pages.get(section)?.querySelector(".settings-page-body")?.replaceChildren(...rows);
    if (this.query !== "") {
      this.filter();
    }
  }

  /**
   * Show only the settings whose name, description or choices hold what is typed in the search box, on every page at once;
   * a page whose title holds it shows all its settings.  With the box empty, the chosen page is shown again.
   */
  private filter(): void {
    if (this.query === "") {
      for (const page of this.pages.values()) {
        for (const unit of page.querySelectorAll<HTMLElement>(".settings-row, .settings-card, .settings-section")) {
          unit.hidden = false;
        }
      }

      for (const item of this.navItems.values()) {
        item.classList.remove("no-match");
      }

      this.select(this.current);
      return;
    }

    let first: SettingsSection | null = null;
    for (const [id, page] of this.pages) {
      const title = page.querySelector(".settings-page-header")?.textContent?.toLowerCase() ?? "";
      const whole = title.includes(this.query);
      let found = whole;
      for (const unit of page.querySelectorAll<HTMLElement>(".settings-row, .settings-card")) {
        // A backend's card is found, and shown, as a whole.
        if (unit.classList.contains("settings-row") && unit.closest(".settings-card") !== null) {
          continue;
        }

        const match = whole || (unit.textContent ?? "").toLowerCase().includes(this.query);
        unit.hidden = !match;
        found ||= match;
      }

      for (const heading of page.querySelectorAll<HTMLElement>(".settings-section")) {
        heading.hidden = !whole;
      }

      page.hidden = !found;
      this.navItems.get(id)?.classList.toggle("no-match", !found);
      first ??= found ? id : null;
    }

    for (const [id, item] of this.navItems) {
      if (id === first) {
        item.setAttribute("aria-current", "page");
      } else {
        item.removeAttribute("aria-current");
      }
    }
  }

  private select(section: SettingsSection): void {
    const target = this.pages.has(section) ? section : "display";
    this.current = target;
    if (this.query !== "") {
      this.search.value = "";
      this.query = "";
      this.filter();
      return;
    }

    for (const [id, page] of this.pages) {
      page.hidden = id !== target;
    }

    for (const [id, item] of this.navItems) {
      if (id === target) {
        item.setAttribute("aria-current", "page");
      } else {
        item.removeAttribute("aria-current");
      }
    }
  }

  private noteChange(target: EventTarget | null): void {
    if (!(target instanceof Node)) {
      return;
    }

    const page = [...this.pages.entries()].find(([, element]) => element.contains(target))?.[0];
    if (page === undefined) {
      return;
    }

    if (MINDSPACE_PAGES.some((info) => info.id === page)) {
      this.mindspaceChanged = true;
    } else {
      this.userChanged = true;
    }

    this.applyButton.disabled = false;
  }

  private save(close: boolean): void {
    const user = this.userChanged && this.collectUser !== null ? this.collectUser() : null;
    const mindspace = this.mindspaceChanged && this.collectMindspace !== null ? this.collectMindspace() : null;
    if (this.mindspaceChanged && this.collectMindspace !== null && mindspace === null) {
      return;
    }

    if (user !== null) {
      this.actions.saveUser(user);
      this.userChanged = false;
    }

    if (mindspace !== null) {
      this.actions.saveMindspace(mindspace);
      this.mindspaceChanged = false;
    }

    this.applyButton.disabled = true;
    if (close) {
      this.modal?.close();
    }
  }

  /** Show how an action on a backend went, in that backend's card. */
  backendStatus(message: BackendStatusMessage): void {
    this.backendCards.get(message.backend)?.status(message);
  }

  /**
   * A backend's card: whether it is used, its key and address, and what can be done with it.
   *
   * As in the Qt desktop, its connection can be tested and its models
   * fetched once it is on and has a key (a local backend needs none), the
   * models fetched can be removed, and a local Ollama can pull a model.  The
   * key and address typed are the ones tried, though not yet saved.
   */
  private backend(backend: BackendSettings): BackendCard {
    const local = backend.id === "ollama" || backend.id === "vllm";
    const enabled = toggle(backend.enabled);
    const key = text("", backend.has_key ? t("A key is set; type a new one to replace it") : t("No key set"), "password");
    const clear = h("input", { attributes: { type: "checkbox" } });
    const url = text(backend.url, backend.default_url || t("Default address"));
    const details = (): { api_key: string; url: string } => ({ api_key: key.value.trim(), url: url.value.trim() });
    const ask = (action: BackendStatusMessage["action"], extra: { model?: string } = {}): void =>
      this.actions.backend(action, backend.id, { ...details(), ...extra });

    const testRow = actionRow(t("Test Connection"), t("Test Connection"), t("Check that Humbug can reach this backend."), () => ask("test"));
    const fetchRow = actionRow(
      backend.id === "ollama" ? t("Update Local Models") : t("Update Models"),
      t("Update"),
      t("Add the models this backend lists to those you can choose."),
      () => ask("update_models"),
    );
    const fetched = h("ul", { className: "settings-fetched", attributes: { "aria-label": t("Models fetched from {provider}", { provider: providerName(backend.id) }) } });
    fetched.hidden = true;
    const removeRow = actionRow(t("Remove Fetched Models…"), t("Manage…"), t("Stop offering models added from this backend's list."), () => {
      fetched.hidden = !fetched.hidden;
      if (!fetched.hidden) {
        ask("fetched_models");
      }
    });
    const pullName = text("", t("Model name (e.g. llama3.2)"));
    const pullRow = actionRow(t("Pull Model"), t("Pull"), t("Download a model into the local Ollama."), () => {
      const model = pullName.value.trim();
      if (model !== "") {
        ask("pull", { model });
      }
    });
    pullRow.control.prepend(pullName);

    const update = (): void => {
      const canReach = enabled.checked && (local || backend.has_key || key.value.trim() !== "");
      testRow.button.disabled = !canReach;
      fetchRow.button.disabled = !canReach;
      pullRow.button.disabled = !enabled.checked || pullName.value.trim() === "";
      key.disabled = !enabled.checked;
      url.disabled = !enabled.checked && backend.id !== "ollama";
    };
    for (const control of [enabled, key, pullName]) {
      control.addEventListener("input", update);
      control.addEventListener("change", update);
    }

    update();

    const drawFetched = (models: string[]): void => {
      removeRow.button.disabled = false;
      fetched.replaceChildren(
        ...(models.length === 0
          ? [h("li", { className: "settings-fetched-empty", text: t("No models have been fetched from this backend.") })]
          : models.map((model) =>
              h("li", {
                className: "settings-fetched-row",
                children: [
                  h("span", { className: "settings-fetched-name", text: model }),
                  makeButton({ label: t("Remove"), kind: "ghost", size: "sm", onClick: () => ask("remove_model", { model }) }),
                ],
              }),
            )),
      );
    };

    const element = h("div", {
      className: "settings-card",
      children: [
        h("div", {
          className: "settings-card-header",
          children: [
            h("span", { className: "settings-card-title", text: providerName(backend.id) }),
            h("span", { className: backend.has_key ? "hb-badge hb-badge-success" : "hb-badge", text: backend.has_key ? t("Key set") : t("No key") }),
            h("label", { className: "settings-card-toggle", children: [enabled, h("span", { className: "hb-visually-hidden", text: t("Use {provider}", { provider: providerName(backend.id) }) })] }),
          ],
        }),
        setting(t("API key"), key),
        backend.has_key ? h("label", { className: "settings-check", children: [clear, document.createTextNode(` ${t("Remove the saved key")}`)] }) : null,
        setting(t("Address"), url),
        testRow.element,
        fetchRow.element,
        removeRow.element,
        fetched,
        backend.id === "ollama" ? pullRow.element : null,
      ],
    });
    const rows: Record<BackendStatusMessage["action"], ActionRow> = {
      test: testRow,
      update_models: fetchRow,
      fetched_models: removeRow,
      remove_model: removeRow,
      pull: pullRow,
    };
    return {
      element,
      value: () => ({ id: backend.id, enabled: enabled.checked, url: url.value, api_key: keyToSend(key.value, clear.checked) }),
      status: (message) => {
        const row = rows[message.action];
        row.show(message.state, message.message);
        if (message.state !== "working") {
          update();
        }

        if (!fetched.hidden || message.action === "remove_model") {
          drawFetched(message.models);
        }

        if (message.action === "pull" && message.state === "success") {
          pullName.value = "";
          update();
        }
      },
    };
  }
}

/** A row with a button that starts something slow, and a line saying how it is going. */
interface ActionRow {
  element: HTMLElement;
  control: HTMLElement;
  button: HTMLButtonElement;
  show(state: BackendStatusMessage["state"], message: string): void;
}

function actionRow(label: string, buttonLabel: string, description: string, onClick: () => void): ActionRow {
  const button = makeButton({ label: buttonLabel, kind: "secondary", size: "sm", onClick });
  const status = h("p", { className: "settings-action-status", attributes: { role: "status", "aria-live": "polite" } });
  const control = h("div", { className: "settings-action", children: [button] });
  const element = h("div", {
    className: "settings-row",
    children: [
      h("div", {
        className: "settings-row-text",
        children: [h("span", { className: "settings-row-label", text: label }), h("p", { className: "settings-row-description", text: description }), status],
      }),
      control,
    ],
  });
  return {
    element,
    control,
    button,
    show: (state, message) => {
      status.textContent = message;
      status.dataset.state = state;
      button.disabled = state === "working";
    },
  };
}
