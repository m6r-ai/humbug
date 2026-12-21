import { h } from "../dom.ts";
import { plural, t } from "../i18n.ts";
import { icon } from "../ui/icons.ts";
import type { IconName } from "../ui/icons.ts";

/**
 * What the status bar's items do when clicked.
 */
export interface StatusBarActions {
  /** Show the uncommitted changes, in the Version Control panel. */
  showChanges(): void;
  /** Show the focused conversation's settings, where its model is chosen. */
  showConversationSettings(): void;
  /** Open or create another mindspace, in the mindspace picker. */
  chooseMindspace(): void;
}

/**
 * The line along the foot of the window: the open mindspace and its git branch, then what the focused tab holds and its state.
 */
export class StatusBar {
  readonly element: HTMLElement;
  private readonly mindspace: HTMLButtonElement;
  private readonly git: HTMLButtonElement;
  private readonly model: HTMLButtonElement;
  private readonly focused: HTMLElement;
  private readonly state: HTMLElement;

  constructor(actions: StatusBarActions) {
    this.mindspace = h("button", { className: "hb-status-item hb-status-button hb-status-mindspace", attributes: { type: "button" } });
    this.mindspace.addEventListener("click", () => actions.chooseMindspace());
    this.git = h("button", { className: "hb-status-item hb-status-button hb-status-git", attributes: { type: "button" } });
    this.git.hidden = true;
    this.git.addEventListener("click", () => actions.showChanges());
    this.model = h("button", { className: "hb-status-item hb-status-button hb-status-model", attributes: { type: "button", title: t("Conversation Settings") } });
    this.model.hidden = true;
    this.model.addEventListener("click", () => actions.showConversationSettings());
    this.focused = h("span", { className: "hb-status-item hb-status-focused" });
    this.state = h("span", { className: "hb-status-item hb-status-state" });
    this.element = h("footer", {
      className: "hb-status-bar hb-chrome",
      attributes: { "aria-label": t("Status") },
      children: [this.mindspace, this.git, h("span", { className: "hb-status-spacer" }), this.state, this.model, this.focused],
    });
  }

  /** Show the open mindspace's name, with its path and what clicking it does as a tooltip. */
  setMindspace(path: string): void {
    const name = path.split(/[\\/]/).filter((part) => part !== "").pop() ?? path;
    this.mindspace.replaceChildren(icon("folder", 14), document.createTextNode(name));
    this.mindspace.title = `${path}\n${t("Open or create a mindspace")}`;
  }

  /** Show the mindspace's git branch and how many files have uncommitted changes, or nothing outside a repository. */
  setGit(available: boolean, branch: string, changes: number): void {
    this.git.hidden = !available;
    const count = changes === 0 ? t("No changes") : plural(changes, "{count} change", "{count} changes");
    this.git.replaceChildren(icon("branch", 14), h("span", { className: "hb-status-branch", text: branch }), h("span", { className: "hb-status-changes", text: count }));
    this.git.title = t("Show the uncommitted changes");
  }

  /** Show what kind of tab has the focus, what it holds, and its state, or nothing when no tab is focused. */
  setFocused(kind: IconName | null, text: string, state: string): void {
    this.focused.replaceChildren(...(kind === null ? [] : [icon(kind, 14), document.createTextNode(text)]));
    this.state.textContent = state;
  }

  /** Show the model the focused conversation uses, or nothing when the focused tab is not a conversation. */
  setModel(model: string | null): void {
    this.model.hidden = model === null || model === "";
    this.model.replaceChildren(icon("sparkle", 14), document.createTextNode(model ?? ""));
  }
}
