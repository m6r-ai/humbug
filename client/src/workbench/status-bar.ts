import { h } from "../dom.ts";
import { t } from "../i18n.ts";
import { icon } from "../ui/icons.ts";
import type { IconName } from "../ui/icons.ts";

/**
 * The line along the foot of the window: the open mindspace, then what the focused tab holds and its state.
 */
export class StatusBar {
  readonly element: HTMLElement;
  private readonly mindspace: HTMLElement;
  private readonly focused: HTMLElement;
  private readonly state: HTMLElement;

  constructor() {
    this.mindspace = h("span", { className: "hb-status-item hb-status-mindspace" });
    this.focused = h("span", { className: "hb-status-item hb-status-focused" });
    this.state = h("span", { className: "hb-status-item hb-status-state" });
    this.element = h("footer", {
      className: "hb-status-bar hb-chrome",
      attributes: { "aria-label": t("Status") },
      children: [this.mindspace, h("span", { className: "hb-status-spacer" }), this.state, this.focused],
    });
  }

  /** Show the open mindspace's name, with its path as a tooltip. */
  setMindspace(path: string): void {
    const name = path.split(/[\\/]/).filter((part) => part !== "").pop() ?? path;
    this.mindspace.replaceChildren(icon("folder", 14), document.createTextNode(name));
    this.mindspace.title = path;
  }

  /** Show what kind of tab has the focus, what it holds, and its state, or nothing when no tab is focused. */
  setFocused(kind: IconName | null, text: string, state: string): void {
    this.focused.replaceChildren(...(kind === null ? [] : [icon(kind, 14), document.createTextNode(text)]));
    this.state.textContent = state;
  }
}
