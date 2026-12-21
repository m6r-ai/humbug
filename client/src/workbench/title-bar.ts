import { h } from "../dom.ts";
import { plural, t } from "../i18n.ts";
import { makeButton } from "../ui/button.ts";
import { icon } from "../ui/icons.ts";

/**
 * What the title bar asks the window to do.
 */
export interface TitleBarActions {
  back(): void;
  forward(): void;
  /** Open the Quick Switcher. */
  search(): void;
  newConversation(): void;
  /** Show the conversations that are responding or waiting, under the given button. */
  showActivity(anchor: HTMLElement): void;
  /** Show the conversation commands, under the given button. */
  showConversationMenu(anchor: HTMLElement): void;
}

/**
 * The bar across the top of the window: back and forward through the tabs focused, a search box
 * naming the mindspace, the conversations at work, and a button for a new conversation.
 *
 * On a Mac it is also the window's title bar, which the window is moved by.
 */
export class TitleBar {
  readonly element: HTMLElement;
  private readonly backButton: HTMLButtonElement;
  private readonly forwardButton: HTMLButtonElement;
  private readonly search: HTMLButtonElement;
  private readonly searchName: HTMLElement;
  private readonly activity: HTMLButtonElement;
  private readonly controls: HTMLElement[];
  /** Whether the controls are shown, which they are only over an open mindspace's workbench. */
  private controlsShown = false;
  private responding = 0;
  private waiting = 0;

  constructor(actions: TitleBarActions, mac: boolean, searchShortcut: string) {
    this.backButton = makeButton({ label: t("Go Back"), icon: "back", kind: "ghost", size: "sm", iconOnly: true, onClick: () => actions.back() });
    this.forwardButton = makeButton({
      label: t("Go Forward"), icon: "forward", kind: "ghost", size: "sm", iconOnly: true, onClick: () => actions.forward(),
    });
    this.searchName = h("span", { className: "hb-titlebar-search-name" });
    this.search = h("button", {
      className: "hb-titlebar-search",
      attributes: { type: "button", title: `${t("Quick Switcher")}${searchShortcut === "" ? "" : ` (${searchShortcut})`}` },
      children: [icon("search", 14), this.searchName, h("kbd", { className: "hb-titlebar-shortcut", text: searchShortcut })],
    });
    this.search.addEventListener("click", () => actions.search());
    this.activity = h("button", { className: "hb-titlebar-activity", attributes: { type: "button" } });
    this.activity.addEventListener("click", () => actions.showActivity(this.activity));
    const chat = makeButton({
      label: t("New Conversation"), icon: "newConversation", kind: "ghost", size: "sm", iconOnly: true,
      onClick: () => actions.newConversation(),
    });
    const more = makeButton({
      label: t("Conversation Commands"), icon: "chevronDown", kind: "ghost", size: "sm", iconOnly: true,
      onClick: () => actions.showConversationMenu(more),
    });
    more.setAttribute("aria-haspopup", "menu");
    more.classList.add("hb-titlebar-more");
    // The search box's outline is drawn around the centre, so the centre is hidden with it.
    const centre = h("div", { className: "hb-titlebar-centre", children: [this.search, this.activity] });
    this.controls = [this.backButton, this.forwardButton, centre, chat, more];
    this.element = h("header", {
      className: `hb-titlebar hb-chrome${mac ? " hb-titlebar-mac" : ""}`,
      attributes: { "aria-label": t("Title bar") },
      children: [
        h("div", { className: "hb-titlebar-nav", children: [this.backButton, this.forwardButton] }),
        centre,
        h("div", { className: "hb-titlebar-chat", children: [chat, more] }),
      ],
    });
    this.showControls(false);
  }

  /** Name the open mindspace in the search box. */
  setMindspace(name: string | null): void {
    this.searchName.textContent = name === null ? "Humbug" : t("Search {name}", { name });
    if (name === null) {
      this.setActivity(0, 0);
    }
  }

  /**
   * Show the controls, or leave the bar empty.
   *
   * They act on an open mindspace's tabs and conversations, so they are shown
   * only over its workbench: never over the mindspace picker, or while the
   * window is connecting or has lost Humbug.
   */
  showControls(shown: boolean): void {
    this.controlsShown = shown;
    for (const control of this.controls) {
      control.hidden = !shown;
    }

    this.setActivity(this.responding, this.waiting);
  }

  /** Enable Back and Forward as there are tabs to go to. */
  setNavigation(canGoBack: boolean, canGoForward: boolean): void {
    this.backButton.disabled = !canGoBack;
    this.forwardButton.disabled = !canGoForward;
  }

  /** Show how many conversations are at work, marking those that wait for the user. */
  setActivity(responding: number, waiting: number): void {
    this.responding = responding;
    this.waiting = waiting;
    const count = responding + waiting;
    this.activity.hidden = count === 0 || !this.controlsShown;
    this.activity.dataset.state = waiting > 0 ? "waiting" : "responding";
    const respondingText = plural(responding, "{count} responding", "{count} responding");
    const waitingText = plural(waiting, "{count} waiting for approval", "{count} waiting for approval");
    const label =
      responding > 0 && waiting > 0
        ? t("Conversations at work: {responding}, {waiting}", { responding: respondingText, waiting: waitingText })
        : t("Conversations at work: {list}", { list: responding > 0 ? respondingText : waitingText });
    this.activity.setAttribute("aria-label", label);
    this.activity.title = label;
    this.activity.replaceChildren(h("span", { className: "hb-titlebar-dot" }), h("span", { text: String(count) }));
  }
}
