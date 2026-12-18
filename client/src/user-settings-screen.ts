import { button } from "./dom.ts";
import type { BackendSettings, UserSettingsValues } from "./protocol.ts";
import { providerName } from "./settings.ts";
import { THEME_LABELS, keyToSend, linesToList } from "./user-settings.ts";

/**
 * What the settings screen asks of Humbug.
 */
export interface UserSettingsActions {
  save(settings: Record<string, unknown>): void;
  close(): void;
}

interface BackendFields {
  backend: BackendSettings;
  enabled: HTMLInputElement;
  key: HTMLInputElement;
  clear: HTMLInputElement;
  url: HTMLInputElement;
}

function section(title: string, ...children: HTMLElement[]): HTMLElement {
  const node = document.createElement("section");
  node.className = "user-settings-section";
  const heading = document.createElement("h2");
  heading.textContent = title;
  node.append(heading, ...children);
  return node;
}

function field(label: string, control: HTMLElement, hint?: string): HTMLElement {
  const row = document.createElement("label");
  row.className = "user-settings-field";
  const text = document.createElement("span");
  text.textContent = label;
  row.append(text, control);
  if (hint !== undefined) {
    const note = document.createElement("small");
    note.textContent = hint;
    row.append(note);
  }

  return row;
}

function checkbox(checked: boolean): HTMLInputElement {
  const box = document.createElement("input");
  box.type = "checkbox";
  box.checked = checked;
  return box;
}

function textArea(lines: string[]): HTMLTextAreaElement {
  const area = document.createElement("textarea");
  area.rows = 4;
  area.value = lines.join("\n");
  area.spellcheck = false;
  return area;
}

/**
 * The settings screen: the user settings the window honours, which are shared with every Humbug window and the Qt desktop.
 *
 * Saving changes only what the screen shows.  An API key is never shown:
 * a backend says whether it has one, and a key typed in replaces it.
 */
export class UserSettingsScreen {
  readonly element: HTMLElement;
  private readonly actions: UserSettingsActions;
  private readonly body: HTMLElement;
  private collect: (() => Record<string, unknown>) | null = null;

  constructor(actions: UserSettingsActions) {
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "picker user-settings";
    const panel = document.createElement("div");
    panel.className = "picker-panel";
    const heading = document.createElement("h1");
    heading.textContent = "Settings";
    const intro = document.createElement("p");
    intro.className = "picker-intro";
    intro.textContent = "These settings are shared with every Humbug window, including the desktop app.";
    this.body = document.createElement("div");
    const buttons = document.createElement("div");
    buttons.className = "confirm-buttons";
    buttons.append(
      button("Save", "primary", () => {
        if (this.collect !== null) {
          this.actions.save(this.collect());
        }
      }),
      button("Close", "", () => this.actions.close()),
    );
    panel.append(heading, intro, this.body, buttons);
    this.element.append(panel);
  }

  /** Show the settings Humbug sent, replacing anything typed but not saved. */
  show(settings: UserSettingsValues): void {
    const theme = document.createElement("select");
    for (const name of settings.themes) {
      const option = document.createElement("option");
      option.value = name;
      option.textContent = THEME_LABELS[name] ?? name;
      theme.append(option);
    }

    theme.value = settings.theme;
    const order = document.createElement("select");
    for (const [value, label] of [
      ["directories_first", "Folders first"],
      ["alphabetical", "Alphabetical"],
    ]) {
      const option = document.createElement("option");
      option.value = value;
      option.textContent = label;
      order.append(option);
    }

    order.value = settings.file_sort_order;
    const backends = settings.backends.map((backend) => this.backendFields(backend));
    const fileAccess = checkbox(settings.allow_external_file_access);
    const fileAllow = textArea(settings.external_file_allowlist);
    const fileDeny = textArea(settings.external_file_denylist);
    const webAccess = checkbox(settings.allow_external_http_access);
    const webAllow = textArea(settings.external_http_allowlist);
    const webDeny = textArea(settings.external_http_denylist);

    this.body.replaceChildren(
      section("Appearance", field("Theme", theme), field("Sort files", order)),
      section(
        "AI Providers",
        ...backends.map((fields) => {
          const row = document.createElement("div");
          row.className = "user-settings-backend";
          const name = document.createElement("label");
          name.className = "user-settings-backend-name";
          name.append(fields.enabled, document.createTextNode(` ${providerName(fields.backend.id)}`));
          const clear = document.createElement("label");
          clear.className = "user-settings-clear";
          clear.append(fields.clear, document.createTextNode(" Remove key"));
          clear.hidden = !fields.backend.has_key;
          row.append(name, field("API key", fields.key), clear, field("Address", fields.url));
          return row;
        }),
      ),
      section(
        "File Access",
        field("Allow AI to read files outside mindspace", fileAccess),
        field("Allowed paths", fileAllow, "Glob patterns, one per line."),
        field("Always denied paths", fileDeny, "Glob patterns, one per line."),
      ),
      section(
        "Network Access",
        field("Allow AI to fetch allowlisted URLs without asking", webAccess),
        field("Auto-approved URLs", webAllow, "One per line, e.g. api.example.com or https://api.example.com:8443"),
        field("Always denied URLs", webDeny, "One per line, e.g. localhost or 10.0.0.0/8"),
      ),
    );

    this.collect = () => ({
      theme: theme.value,
      themes: settings.themes,
      file_sort_order: order.value,
      allow_external_file_access: fileAccess.checked,
      external_file_allowlist: linesToList(fileAllow.value),
      external_file_denylist: linesToList(fileDeny.value),
      allow_external_http_access: webAccess.checked,
      external_http_allowlist: linesToList(webAllow.value),
      external_http_denylist: linesToList(webDeny.value),
      backends: backends.map((fields) => ({
        id: fields.backend.id,
        enabled: fields.enabled.checked,
        url: fields.url.value,
        api_key: keyToSend(fields.key.value, fields.clear.checked),
      })),
    });
  }

  private backendFields(backend: BackendSettings): BackendFields {
    const key = document.createElement("input");
    key.type = "password";
    key.autocomplete = "off";
    key.placeholder = backend.has_key ? "A key is set; type a new one to replace it" : "No key set";
    const url = document.createElement("input");
    url.type = "text";
    url.value = backend.url;
    url.placeholder = backend.default_url || "Default address";
    return { backend, enabled: checkbox(backend.enabled), key, clear: checkbox(false), url };
  }
}
