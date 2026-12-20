import { h } from "./dom.ts";
import { t } from "./i18n.ts";
import { ACCESSIBILITY_PRESETS, COLOUR_PRESETS, COLOUR_SECTIONS } from "./palette-data.ts";
import { WINDOW_ROLES, isColour, lightnessOf, roleColour, withColour, withPreset, withoutRoles } from "./palette.ts";
import type { CustomColours, WindowPalette } from "./palette.ts";
import type { UserSettingsValues } from "./protocol.ts";
import { resolveTheme } from "./theme.ts";
import { makeButton } from "./ui/button.ts";
import { openModal } from "./ui/modal.ts";
import type { Modal } from "./ui/modal.ts";
import { THEME_LABELS } from "./user-settings.ts";

/** The colours the picker has chosen: what the user's settings keep of them. */
export interface ChosenColours {
  theme: string;
  custom_colors: CustomColours;
  saved_color_themes: Record<string, CustomColours>;
  active_custom_theme_name: string | null;
}

/**
 * What the colour picker asks of the window and of Humbug.
 */
export interface ColourPickerActions {
  /** Draw the window in these colours. */
  preview(palette: WindowPalette): void;
  /** Keep the colours in the user's settings. */
  save(colours: ChosenColours): void;
}

const THEME_ORDER = ["SYSTEM", "LIGHT", "DARK", "COLOR_BLIND", "OCEAN_LIGHT", "CUSTOM"];

/**
 * The colour picker: the theme, presets, saved colour themes and the custom theme's colours, as the Qt desktop's offers them.
 *
 * The window is drawn in the colours chosen as they are chosen.  Apply keeps
 * them, OK keeps them and closes, and Cancel puts back those last kept.  A
 * colour is chosen for the mode the window is drawn in, light or dark, as the
 * Qt desktop chooses it.  The colours of the custom theme are shared with the
 * Qt desktop, which draws some that this window does not; those are marked.
 */
export class ColourPicker {
  private readonly actions: ColourPickerActions;
  private modal: Modal | null = null;
  private state: ChosenColours;
  private kept: ChosenColours;
  private section = COLOUR_SECTIONS[0][0];
  private preset: string | null = null;
  private readonly themes = h("div", { className: "colour-themes", attributes: { role: "radiogroup", "aria-label": t("Theme") } });
  private readonly presets = h("div", { className: "colour-presets" });
  private readonly saved = h("div", { className: "colour-saved" });
  private readonly sections = h("div", { className: "colour-sections" });
  private readonly applyButton = makeButton({ label: t("Apply"), kind: "secondary", disabled: true, onClick: () => this.keep(false) });

  constructor(settings: UserSettingsValues, actions: ColourPickerActions) {
    this.actions = actions;
    this.state = {
      theme: settings.theme,
      custom_colors: settings.custom_colors,
      saved_color_themes: settings.saved_color_themes,
      active_custom_theme_name: settings.active_custom_theme_name,
    };
    this.kept = structuredClone(this.state);
  }

  /** Open the picker. */
  open(): void {
    const body = h("div", {
      className: "colour-picker",
      children: [
        h("h4", { className: "settings-section", text: t("Theme") }),
        this.themes,
        h("h4", { className: "settings-section", text: t("Presets") }),
        this.presets,
        h("h4", { className: "settings-section", text: t("Saved Themes") }),
        this.saved,
        this.sections,
      ],
    });
    this.modal = openModal({
      title: t("Customise Colours"),
      icon: "palette",
      size: "wide",
      body,
      footer: [
        makeButton({ label: t("Reset All"), kind: "ghost", onClick: () => this.change({ custom_colors: {} }, t("Default")) }),
        h("span", { className: "settings-footer-note" }),
        makeButton({ label: t("Cancel"), kind: "ghost", onClick: () => this.modal?.close() }),
        this.applyButton,
        makeButton({ label: t("OK"), kind: "primary", onClick: () => this.keep(true) }),
      ],
      onClose: () => {
        this.modal = null;
        this.actions.preview({ theme: this.kept.theme, custom: this.kept.custom_colors });
      },
    });
    this.draw();
  }

  /** The mode colours are chosen for: the one the window is drawn in. */
  private mode(): "LIGHT" | "DARK" {
    const shown = resolveTheme(lightnessOf(this.state.theme, this.state.custom_colors), matchMedia("(prefers-color-scheme: light)").matches);
    return shown === "light" ? "LIGHT" : "DARK";
  }

  private change(changes: Partial<ChosenColours>, preset: string | null = null): void {
    const customChanged = changes.custom_colors !== undefined;
    this.state = { ...this.state, ...changes };
    if (customChanged && changes.active_custom_theme_name === undefined) {
      this.state.active_custom_theme_name = null;
    }

    if (customChanged && preset !== t("Default") && this.state.theme !== "CUSTOM") {
      this.state.theme = "CUSTOM";
    }

    this.preset = preset;
    this.applyButton.disabled = JSON.stringify(this.state) === JSON.stringify(this.kept);
    this.actions.preview({ theme: this.state.theme, custom: this.state.custom_colors });
    this.draw();
  }

  private keep(close: boolean): void {
    this.actions.save(structuredClone(this.state));
    this.kept = structuredClone(this.state);
    this.applyButton.disabled = true;
    if (close) {
      this.modal?.close();
    }
  }

  private draw(): void {
    this.themes.replaceChildren(
      ...THEME_ORDER.map((theme) => {
        const button = makeButton({
          label: THEME_LABELS[theme] ?? theme,
          kind: this.state.theme === theme ? "primary" : "secondary",
          size: "sm",
          onClick: () => this.change({ theme }),
        });
        button.setAttribute("role", "radio");
        button.setAttribute("aria-checked", String(this.state.theme === theme));
        return button;
      }),
    );

    this.presets.replaceChildren(
      ...COLOUR_PRESETS.map(([name, start, end, colours]) =>
        this.presetButton(name, `linear-gradient(135deg, ${start}, ${end})`, () => this.change({ custom_colors: structuredClone(colours) }, name)),
      ),
      ...ACCESSIBILITY_PRESETS.map(([name, description, colours]) => {
        const button = this.presetButton(name, "var(--hb-brand-gradient)", () =>
          this.change({ custom_colors: withPreset(this.state.custom_colors, colours) }, name),
        );
        button.title = description;
        return button;
      }),
    );

    this.drawSaved();
    this.drawSections();
  }

  private presetButton(name: string, background: string, onClick: () => void): HTMLButtonElement {
    const button = h("button", {
      className: "colour-preset",
      attributes: { type: "button", "aria-pressed": String(this.preset === name) },
      children: [h("span", { className: "colour-preset-swatch" }), h("span", { text: name })],
    });
    (button.firstElementChild as HTMLElement).style.background = background;
    button.addEventListener("click", onClick);
    return button;
  }

  private drawSaved(): void {
    const names = Object.keys(this.state.saved_color_themes).sort((a, b) => a.localeCompare(b));
    const name = h("input", { className: "hb-input", attributes: { type: "text", placeholder: t("Name these colours"), "aria-label": t("Theme name"), maxlength: "100" } });
    const save = makeButton({ label: t("Save Theme"), kind: "secondary", size: "sm", disabled: true, onClick: () => saveAs() });
    const saveAs = (): void => {
      const chosen = name.value.trim();
      if (chosen === "") {
        return;
      }

      this.change({
        theme: "CUSTOM",
        custom_colors: this.state.custom_colors,
        saved_color_themes: { ...this.state.saved_color_themes, [chosen]: structuredClone(this.state.custom_colors) },
        active_custom_theme_name: chosen,
      });
    };
    name.addEventListener("input", () => {
      const chosen = name.value.trim();
      save.disabled = chosen === "";
      const label = save.querySelector(".hb-button-label");
      if (label !== null) {
        label.textContent = chosen in this.state.saved_color_themes ? t("Overwrite Theme") : t("Save Theme");
      }
    });
    name.addEventListener("keydown", (event) => {
      if (event.key === "Enter") {
        event.preventDefault();
        saveAs();
      }
    });

    this.saved.replaceChildren(
      h("ul", {
        className: "colour-saved-list",
        children: [
          this.savedRow(t("Manually"), t("The custom colours chosen here."), this.state.active_custom_theme_name === null && this.state.theme === "CUSTOM", () =>
            this.change({ theme: "CUSTOM", active_custom_theme_name: null }),
          ),
          ...names.map((saved) =>
            this.savedRow(saved, "", this.state.active_custom_theme_name === saved, () =>
              this.change({ theme: "CUSTOM", custom_colors: structuredClone(this.state.saved_color_themes[saved]), active_custom_theme_name: saved }),
            () => {
              const rest = { ...this.state.saved_color_themes };
              delete rest[saved];
              this.change({
                saved_color_themes: rest,
                active_custom_theme_name: this.state.active_custom_theme_name === saved ? null : this.state.active_custom_theme_name,
              });
            }),
          ),
        ],
      }),
      h("div", { className: "colour-save", children: [name, save] }),
    );
  }

  private savedRow(name: string, description: string, active: boolean, use: () => void, remove?: () => void): HTMLElement {
    return h("li", {
      className: active ? "colour-saved-row active" : "colour-saved-row",
      children: [
        h("span", { className: "colour-saved-name", text: name }),
        description === "" ? null : h("span", { className: "colour-saved-description", text: description }),
        makeButton({ label: active ? t("In Use") : t("Use"), kind: "ghost", size: "sm", disabled: active, onClick: use }),
        remove === undefined ? null : makeButton({ label: t("Delete"), kind: "ghost", size: "sm", onClick: remove }),
      ],
    });
  }

  private drawSections(): void {
    if (this.state.theme !== "CUSTOM") {
      this.sections.replaceChildren(
        h("p", { className: "colour-placeholder", text: t("Choose Custom, a preset or a saved theme to choose colours of your own.") }),
      );
      return;
    }

    const mode = this.mode();
    const nav = h("nav", { className: "colour-nav", attributes: { "aria-label": t("Colour sections") } });
    const page = h("div", { className: "colour-page" });
    for (const [id, label, rows] of COLOUR_SECTIONS) {
      const item = h("button", {
        className: "settings-nav-item",
        text: label,
        attributes: { type: "button" },
      });
      if (id === this.section) {
        item.setAttribute("aria-current", "page");
      }

      item.addEventListener("click", () => {
        this.section = id;
        this.drawSections();
      });
      nav.append(item);
      if (id !== this.section) {
        continue;
      }

      page.append(
        h("div", {
          className: "colour-page-header",
          children: [
            h("h4", { className: "settings-section", text: mode === "LIGHT" ? t("{section} · light", { section: label }) : t("{section} · dark", { section: label }) }),
            makeButton({
              label: t("Reset Section"),
              kind: "ghost",
              size: "sm",
              onClick: () => this.change({ custom_colors: withoutRoles(this.state.custom_colors, rows.map(([, role]) => role)) }),
            }),
          ],
        }),
        ...rows.map(([name, role]) => this.swatch(name, role, mode)),
      );
    }

    this.sections.replaceChildren(h("div", { className: "colour-editor", children: [nav, page] }));
  }

  private swatch(name: string, role: string, mode: "LIGHT" | "DARK"): HTMLElement {
    const colour = roleColour(this.state.custom_colors, role, mode);
    const input = h("input", { className: "colour-input", attributes: { type: "color", "aria-label": name } });
    input.value = colour;
    const hex = h("span", { className: "colour-hex", text: colour });
    input.addEventListener("input", () => {
      hex.textContent = input.value;
    });
    input.addEventListener("change", () => {
      if (isColour(input.value)) {
        this.change({ custom_colors: withColour(this.state.custom_colors, role, mode, input.value) });
      }
    });
    const chosen = this.state.custom_colors[role]?.[mode] !== undefined;
    return h("label", {
      className: chosen ? "colour-swatch chosen" : "colour-swatch",
      children: [
        input,
        h("span", { className: "colour-swatch-name", text: name }),
        WINDOW_ROLES.has(role) ? null : h("span", { className: "hb-badge", text: t("Qt desktop"), attributes: { title: t("Only the Qt desktop draws this colour.") } }),
        hex,
      ],
    });
  }
}
