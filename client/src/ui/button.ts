import { h } from "../dom.ts";
import { icon } from "./icons.ts";
import type { IconName } from "./icons.ts";

/**
 * How a button looks: the one main action, an ordinary one, a quiet one in a toolbar, or one that destroys something.
 */
export type ButtonKind = "primary" | "secondary" | "ghost" | "danger";

/**
 * What a button is made with.
 */
export interface ButtonOptions {
  label: string;
  kind?: ButtonKind;
  size?: "sm" | "md";
  icon?: IconName;
  /** Show only the icon; the label is still read by screen readers and shown as a tooltip. */
  iconOnly?: boolean;
  /** The shortcut, shown in the tooltip. */
  shortcut?: string;
  disabled?: boolean;
  onClick: (event: MouseEvent) => void;
}

/**
 * Make a button in Humbug's style.
 */
export function makeButton(options: ButtonOptions): HTMLButtonElement {
  const { label, kind = "secondary", size = "md", iconOnly = false } = options;
  const node = h("button", {
    className: `hb-button hb-button-${kind} hb-button-${size}${iconOnly ? " hb-button-icon" : ""}`,
    attributes: { type: "button" },
  });
  if (options.icon !== undefined) {
    node.append(icon(options.icon));
  }

  if (iconOnly) {
    node.setAttribute("aria-label", label);
  } else {
    node.append(h("span", { className: "hb-button-label", text: label }));
  }

  if (iconOnly || options.shortcut !== undefined) {
    node.title = options.shortcut === undefined ? label : `${label} (${options.shortcut})`;
  }

  node.disabled = options.disabled ?? false;
  node.addEventListener("click", (event) => options.onClick(event));
  return node;
}
