import { h } from "./dom.ts";
import { t } from "./i18n.ts";
import { makeButton } from "./ui/button.ts";

/** One step of the tour: what it says, and the parts of the window it points at, the first one shown being chosen. */
export interface TourStep {
  title: string;
  text: string;
  /** Selectors of what the step spotlights, tried in order; none for a step that points at nothing. */
  targets: string[];
  /** Whether the Conversations panel is brought forward first, so its buttons can be pointed at. */
  showsConversations?: boolean;
}

/**
 * Return the tour's steps, in the window's language: the Qt desktop's tour, pointing at the window's own parts.
 *
 * A step whose part is not shown, such as the Send button with no
 * conversation open, falls back to the next of its targets, as the Qt
 * desktop's falls back to the workspace.
 */
export function tourSteps(sendKey: string): TourStep[] {
  return [
    {
      title: t("Welcome to Humbug"),
      text: t("Humbug helps you collaborate with AI on your projects — chat, edit files, run terminals, and review changes, all in one workspace. Let's take a quick tour."),
      targets: [],
    },
    {
      title: t("Start Here"),
      text: t("Click here to create or open a mindspace — your project workspace in Humbug."),
      targets: [".hb-status-mindspace"],
    },
    {
      title: t("Open a Conversation"),
      text: t("Open your conversations here — use + to start a new one, or the folder icon to organize them."),
      targets: [".hb-sidebar-header", ".hb-rail-tabs"],
      showsConversations: true,
    },
    {
      title: t("Your Workspace"),
      text: t("Conversations and other tabs open here. This is where you'll do most of your work."),
      targets: ["main.columns"],
    },
    {
      title: t("Send a Message"),
      text: t("Type a message and press Send (or {key}) to talk with the AI.", { key: sendKey }),
      targets: [".column:focus-within .conversation-composer", ".conversation-composer", "main.columns"],
    },
    {
      title: t("Conversation History"),
      text: t("AI responses and your conversation history appear here as you chat."),
      targets: [".column:focus-within .conversation-view", ".conversation-view", "main.columns"],
    },
    {
      title: t("Navigation"),
      text: t("Switch between Conversations, Files, Search, Preview, and more using this sidebar."),
      targets: [".hb-rail-tabs"],
    },
    {
      title: t("Settings & Help"),
      text: t("Open Settings here anytime. You can restart this tour from Humbug → Take a Tour."),
      targets: [".hb-rail-settings"],
    },
  ];
}

/** What the tour asks of the window. */
export interface TourHost {
  /** Bring the Conversations panel forward, for the step that points at its buttons. */
  showConversations(): void;
  /** The tour has ended, finished or skipped, which Humbug keeps so it is not shown again. */
  done(status: "completed" | "skipped"): void;
}

/** The room kept around a spotlighted part, and between it and the step's card. */
const SPOTLIGHT_MARGIN = 6;
const CARD_GAP = 14;

/**
 * The tour: a card for each step, beside the part of the window it is about, which a spotlight picks out.
 *
 * Right Arrow or Enter goes on, Left Arrow goes back, and Escape skips the
 * tour.  The spotlight and the card glide from one step's place to the next.
 */
export class Tour {
  private readonly layer: HTMLElement;
  private readonly spotlight: HTMLElement;
  private readonly card: HTMLElement;
  private readonly steps: TourStep[];
  private readonly host: TourHost;
  private index = 0;
  private readonly returnTo: HTMLElement | null;
  private readonly onResize = (): void => this.place();
  // Keys are heard on the whole window, before anything else, since focus is briefly on no button as a step is drawn.
  private readonly onKeyDown = (event: KeyboardEvent): void => this.onKey(event);

  constructor(steps: TourStep[], host: TourHost) {
    this.steps = steps;
    this.host = host;
    this.returnTo = document.activeElement instanceof HTMLElement ? document.activeElement : null;
    this.spotlight = h("div", { className: "hb-tour-spotlight" });
    this.card = h("div", { className: "hb-tour-card", attributes: { role: "dialog", "aria-modal": "true", "aria-labelledby": "hb-tour-title" } });
    this.layer = h("div", { className: "hb-tour", children: [this.spotlight, this.card] });
    // A click outside the card does nothing, so the tour is left only by its own buttons or Escape.
    this.layer.addEventListener("mousedown", (event) => {
      if (!this.card.contains(event.target as Node)) {
        event.preventDefault();
      }
    });
  }

  /** Show the first step. */
  start(): void {
    document.body.append(this.layer);
    window.addEventListener("resize", this.onResize);
    window.addEventListener("keydown", this.onKeyDown, true);
    this.show(0);
  }

  private show(index: number): void {
    this.index = index;
    const step = this.steps[index];
    if (step.showsConversations === true) {
      this.host.showConversations();
    }

    const last = index === this.steps.length - 1;
    const next = makeButton({ label: last ? t("Start Using Humbug") : t("Next"), kind: "primary", size: "sm", onClick: () => this.next() });
    const back = makeButton({ label: t("Back"), kind: "secondary", size: "sm", onClick: () => this.show(this.index - 1) });
    back.disabled = index === 0;
    this.card.replaceChildren(
      h("div", { className: "hb-tour-step", text: t("Step {current} of {total}", { current: index + 1, total: this.steps.length }) }),
      h("h2", { className: "hb-tour-title", text: step.title, attributes: { id: "hb-tour-title" } }),
      h("p", { className: "hb-tour-text", text: step.text }),
      h("div", {
        className: "hb-tour-buttons",
        children: [
          makeButton({ label: t("Skip Tour"), kind: "ghost", size: "sm", onClick: () => this.end("skipped") }),
          h("span", { className: "hb-tour-spacer" }),
          back,
          next,
        ],
      }),
    );
    // The window draws a panel brought forward before the step is placed beside it.
    requestAnimationFrame(() => {
      this.place();
      next.focus();
    });
  }

  private next(): void {
    if (this.index === this.steps.length - 1) {
      this.end("completed");
    } else {
      this.show(this.index + 1);
    }
  }

  private end(status: "completed" | "skipped"): void {
    window.removeEventListener("resize", this.onResize);
    window.removeEventListener("keydown", this.onKeyDown, true);
    this.layer.classList.add("hb-tour-leaving");
    window.setTimeout(() => this.layer.remove(), 160);
    this.host.done(status);
    if (this.returnTo !== null && this.returnTo.isConnected) {
      this.returnTo.focus({ preventScroll: true });
    }
  }

  private onKey(event: KeyboardEvent): void {
    if (event.key === "Escape") {
      this.end("skipped");
    } else if (event.key === "ArrowRight" || (event.key === "Enter" && !(event.target instanceof HTMLButtonElement))) {
      this.next();
    } else if (event.key === "ArrowLeft" && this.index > 0) {
      this.show(this.index - 1);
    } else if (event.key === "Tab") {
      // The keyboard stays on the card's buttons while the tour is shown.
      const buttons = [...this.card.querySelectorAll<HTMLButtonElement>("button:not(:disabled)")];
      const at = buttons.indexOf(document.activeElement as HTMLButtonElement);
      const to = (at + (event.shiftKey ? -1 : 1) + buttons.length) % buttons.length;
      buttons[to]?.focus();
    } else {
      return;
    }

    event.preventDefault();
    event.stopPropagation();
  }

  /** Put the spotlight over the step's part, and the card beside it where there is room, or in the middle. */
  private place(): void {
    const target = shownTarget(this.steps[this.index].targets);
    const card = this.card.getBoundingClientRect();
    const width = window.innerWidth;
    const height = window.innerHeight;
    if (target === null) {
      this.spotlight.classList.add("hb-tour-spotlight-none");
      this.setBox(this.spotlight, width / 2, height / 2, 0, 0);
      this.card.style.left = `${Math.round((width - card.width) / 2)}px`;
      this.card.style.top = `${Math.round((height - card.height) / 2)}px`;
      return;
    }

    this.spotlight.classList.remove("hb-tour-spotlight-none");
    const box = target.getBoundingClientRect();
    // The spotlight's ring stays within the window, for a part at its edge such as the status bar.
    const left = Math.max(2, box.left - SPOTLIGHT_MARGIN);
    const top = Math.max(2, box.top - SPOTLIGHT_MARGIN);
    const right = Math.min(width - 2, box.right + SPOTLIGHT_MARGIN);
    const bottom = Math.min(height - 2, box.bottom + SPOTLIGHT_MARGIN);
    this.setBox(this.spotlight, left, top, right - left, bottom - top);
    const place = cardPlace(box, card, width, height);
    this.card.style.left = `${Math.round(place.left)}px`;
    this.card.style.top = `${Math.round(place.top)}px`;
  }

  private setBox(node: HTMLElement, left: number, top: number, boxWidth: number, boxHeight: number): void {
    node.style.left = `${Math.round(left)}px`;
    node.style.top = `${Math.round(top)}px`;
    node.style.width = `${Math.round(boxWidth)}px`;
    node.style.height = `${Math.round(boxHeight)}px`;
  }
}

/** Return the first of a step's parts that is shown, or null if none is. */
function shownTarget(selectors: string[]): HTMLElement | null {
  for (const selector of selectors) {
    const found = document.querySelector<HTMLElement>(selector);
    if (found !== null && found.getClientRects().length > 0 && found.getBoundingClientRect().width > 0) {
      return found;
    }
  }

  return null;
}

/** An area of the window. */
export interface Box {
  left: number;
  top: number;
  width: number;
  height: number;
}

/**
 * Return where a step's card goes beside the part it is about: below it, above it, after it or before it,
 * whichever has room first, within the window; over the part's middle if none does.
 */
export function cardPlace(target: Box, card: { width: number; height: number }, width: number, height: number): { left: number; top: number } {
  const within = (value: number, size: number, room: number): number => Math.max(CARD_GAP, Math.min(value, room - size - CARD_GAP));
  const centredLeft = within(target.left + target.width / 2 - card.width / 2, card.width, width);
  const centredTop = within(target.top + target.height / 2 - card.height / 2, card.height, height);
  const bottom = target.top + target.height;
  const right = target.left + target.width;
  if (bottom + CARD_GAP + card.height + CARD_GAP <= height) {
    return { left: centredLeft, top: bottom + CARD_GAP };
  }

  if (target.top - CARD_GAP - card.height >= CARD_GAP) {
    return { left: centredLeft, top: target.top - CARD_GAP - card.height };
  }

  if (right + CARD_GAP + card.width + CARD_GAP <= width) {
    return { left: right + CARD_GAP, top: centredTop };
  }

  if (target.left - CARD_GAP - card.width >= CARD_GAP) {
    return { left: target.left - CARD_GAP - card.width, top: centredTop };
  }

  return { left: centredLeft, top: centredTop };
}
