import { h } from "./dom.ts";

/**
 * A row of a settings page: its label and description on the left, its control on the right.
 */
export function setting(label: string, control: HTMLElement, description?: string): HTMLElement {
  const id = `hb-setting-${(setting.count += 1)}`;
  control.id = id;
  return h("div", {
    className: "settings-row",
    children: [
      h("div", {
        className: "settings-row-text",
        children: [
          h("label", { className: "settings-row-label", text: label, attributes: { for: id } }),
          description === undefined ? null : h("p", { className: "settings-row-description", text: description }),
        ],
      }),
      h("div", { className: "settings-row-control", children: [control] }),
    ],
  });
}
setting.count = 0;

/** A row whose control is too wide to sit beside its label, so goes below it. */
export function wideSetting(label: string, control: HTMLElement, description?: string): HTMLElement {
  const row = setting(label, control, description);
  row.classList.add("settings-row-wide");
  return row;
}

/** A switch, on or off. */
export function toggle(checked: boolean): HTMLInputElement {
  const input = h("input", { className: "hb-switch", attributes: { type: "checkbox", role: "switch" } });
  input.checked = checked;
  return input;
}

/** A choice among labelled values. */
export function choice(options: [string, string][], value: string): HTMLSelectElement {
  const select = h("select", { className: "hb-select" });
  for (const [optionValue, label] of options) {
    select.append(h("option", { text: label, attributes: { value: optionValue } }));
  }

  select.value = value;
  return select;
}

/** A number within limits. */
export function number(value: number, [low, high]: [number, number], step: number): HTMLInputElement {
  const input = h("input", {
    className: "hb-input hb-input-number",
    attributes: { type: "number", min: String(low), max: String(high), step: String(step) },
  });
  input.value = String(value);
  return input;
}

/** A list, one item to a line. */
export function lines(values: string[], placeholder: string): HTMLTextAreaElement {
  const area = h("textarea", { className: "hb-input hb-textarea", attributes: { rows: "5", spellcheck: "false", placeholder } });
  area.value = values.join("\n");
  return area;
}

/** A line of text. */
export function text(value: string, placeholder: string, type = "text"): HTMLInputElement {
  const input = h("input", { className: "hb-input", attributes: { type, placeholder, autocomplete: "off", spellcheck: "false" } });
  input.value = value;
  return input;
}

/** A heading for a group of rows within a page. */
export function section(title: string): HTMLElement {
  return h("h4", { className: "settings-section", text: title });
}

/** A row that shows a value rather than letting it be changed. */
export function display(label: string, value: HTMLElement): HTMLElement {
  const row = setting(label, value);
  row.classList.add("settings-row-display");
  return row;
}
