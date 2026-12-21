import { h } from "./dom.ts";
import { isRightToLeft, plural, t } from "./i18n.ts";
import { makeButton } from "./ui/button.ts";
import { CAROUSEL_REACH, carouselPlace, gridStep } from "./tab-cards.ts";
import type { TabCard } from "./tab-cards.ts";


/** Which way the cards run across the screen: 1 from left to right, -1 from right to left, as Arabic does. */
const LINE = isRightToLeft() ? -1 : 1;

/**
 * Name an arrow key by the way it points along the line, so the right arrow moves back through cards that run from right to left.
 */
function alongLine(key: string): string {
  if (LINE === 1) {
    return key;
  }

  return key === "ArrowLeft" ? "ArrowRight" : key === "ArrowRight" ? "ArrowLeft" : key;
}

/**
 * What the tab views ask of the window.
 */
export interface TabViewsActions {
  /** Focus a tab, once the user has chosen it. */
  focus(contextId: string): void;
  /** Close a tab, asking first if it would lose work. */
  close(contextId: string): void;
  /** The icon a tab is drawn with. */
  iconFor(card: TabCard): SVGSVGElement;
  /** A picture of the tab as it last looked, if one was taken. */
  pictureOf(contextId: string): string | undefined;
}

export type TabViewMode = "overview" | "carousel";

/** How far up a card is dragged before letting go closes its tab, in pixels. */
const CLOSE_DRAG = 90;

/** How far the pointer moves before a press becomes a drag, in pixels. */
const DRAG_START = 6;

/** How much wheel movement steps the carousel by one card. */
const WHEEL_STEP = 60;

/**
 * The tab overview and the tab carousel: every open tab as a card, over the window, to choose one or close some.
 *
 * The overview lays the cards out in a grid; the carousel turns them past
 * one at a time.  Either way the user picks a card with the pointer or the
 * keyboard, drags it up, or presses Delete, to close its tab, and presses
 * Escape or clicks outside the cards to go back.
 */
export class TabViews {
  private readonly actions: TabViewsActions;
  private overlay: HTMLElement | null = null;
  private body: HTMLElement | null = null;
  private counter: HTMLElement | null = null;
  private modeButtons = new Map<TabViewMode, HTMLButtonElement>();
  private mode: TabViewMode = "overview";
  private cards: TabCard[] = [];
  private elements: HTMLElement[] = [];
  private selected = 0;
  /** Where the carousel is, in cards, which moves towards the selected card. */
  private position = 0;
  private frame = 0;
  private wheel = 0;
  private returnTo: HTMLElement | null = null;

  constructor(actions: TabViewsActions) {
    this.actions = actions;
  }

  /** Whether the overview or the carousel is showing. */
  isOpen(): boolean {
    return this.overlay !== null;
  }

  /**
   * Show the tabs in the given view, or go back if that view is already showing.
   */
  toggle(mode: TabViewMode, cards: TabCard[]): void {
    if (this.overlay !== null && this.mode === mode) {
      this.dismiss();
      return;
    }

    if (cards.length === 0) {
      return;
    }

    this.mode = mode;
    this.cards = cards;
    this.selected = Math.max(0, cards.findIndex((card) => card.current));
    this.position = this.selected;
    if (this.overlay === null) {
      this.returnTo = document.activeElement instanceof HTMLElement ? document.activeElement : null;
      this.build();
    }

    this.draw();
  }

  /**
   * Show the tabs as they now are, keeping the same tab selected if it is still open.
   */
  update(cards: TabCard[]): void {
    if (this.overlay === null) {
      return;
    }

    if (cards.length === 0) {
      this.dismiss();
      return;
    }

    const selectedId = this.cards[this.selected]?.contextId;
    this.cards = cards;
    const kept = cards.findIndex((card) => card.contextId === selectedId);
    this.selected = kept >= 0 ? kept : Math.min(this.selected, cards.length - 1);
    this.position = Math.min(this.position, cards.length - 1);
    this.draw();
  }

  /** Draw the pictures again, as a new one has been taken. */
  refreshPictures(): void {
    if (this.overlay !== null) {
      this.draw();
    }
  }

  /** Go back to the window, leaving the tabs as they are. */
  dismiss(): void {
    cancelAnimationFrame(this.frame);
    this.overlay?.remove();
    this.overlay = null;
    this.body = null;
    this.elements = [];
    this.returnTo?.focus({ preventScroll: true });
    this.returnTo = null;
  }

  private build(): void {
    this.counter = h("span", { className: "tab-views-count" });
    const switcher = h("div", {
      className: "tab-views-modes",
      attributes: { role: "group", "aria-label": t("View") },
    });
    this.modeButtons.clear();
    for (const [mode, label] of [["overview", t("Overview")], ["carousel", t("Carousel")]] as const) {
      const button = makeButton({ label, kind: "ghost", size: "sm", onClick: () => this.switchTo(mode) });
      this.modeButtons.set(mode, button);
      switcher.append(button);
    }

    this.body = h("div", { className: "tab-views-body" });
    this.overlay = h("div", {
      className: "tab-views",
      attributes: { role: "dialog", "aria-modal": "true", "aria-label": t("Open tabs"), tabindex: "-1" },
      children: [
        h("div", {
          className: "tab-views-header",
          children: [
            h("h2", { className: "tab-views-title", text: t("Open Tabs") }),
            this.counter,
            h("span", { className: "tab-views-spacer" }),
            h("span", { className: "tab-views-keys", text: t("Enter to open · Delete or drag up to close · Esc to go back") }),
            switcher,
          ],
        }),
        this.body,
      ],
    });
    this.overlay.addEventListener("keydown", (event) => this.onKey(event));
    this.overlay.addEventListener("pointerdown", (event) => {
      if (event.target === this.overlay || event.target === this.body || (event.target as HTMLElement).matches(".tab-views-grid, .tab-views-stage")) {
        this.dismiss();
      }
    });
    this.overlay.addEventListener("wheel", (event) => this.onWheel(event), { passive: false });
    document.body.append(this.overlay);
    this.overlay.focus({ preventScroll: true });
  }

  private switchTo(mode: TabViewMode): void {
    this.mode = mode;
    this.position = this.selected;
    this.draw();
    this.overlay?.focus({ preventScroll: true });
  }

  private draw(): void {
    if (this.overlay === null || this.body === null || this.counter === null) {
      return;
    }

    this.overlay.dataset.mode = this.mode;
    this.counter.textContent = plural(this.cards.length, "{count} tab", "{count} tabs");
    for (const [mode, button] of this.modeButtons) {
      button.setAttribute("aria-pressed", String(mode === this.mode));
    }

    this.elements = this.cards.map((card, index) => this.drawCard(card, index));
    if (this.mode === "overview") {
      const grid = h("div", { className: "tab-views-grid", attributes: { role: "listbox", "aria-label": t("Open tabs") }, children: this.elements });
      this.body.replaceChildren(grid);
      this.select(this.selected);
      return;
    }

    const stage = h("div", { className: "tab-views-stage", children: this.elements });
    const dots = h("div", {
      className: "tab-views-dots",
      children: this.cards.map((card, index) => {
        const dot = h("button", {
          className: "tab-views-dot",
          attributes: { type: "button", "aria-label": t("Show {title}", { title: card.title }) },
        });
        dot.addEventListener("click", () => this.select(index));
        return dot;
      }),
    });
    this.body.replaceChildren(stage, dots);
    this.select(this.selected);
    this.place();
  }

  private drawCard(card: TabCard, index: number): HTMLElement {
    const picture = this.actions.pictureOf(card.contextId);
    const close = makeButton({
      label: t("Close {title}", { title: card.title }),
      kind: "ghost",
      size: "sm",
      icon: "close",
      iconOnly: true,
      onClick: (event) => {
        event.stopPropagation();
        this.actions.close(card.contextId);
      },
    });
    close.classList.add("tab-card-close");
    close.tabIndex = -1;
    const element = h("div", {
      className: ["tab-card", card.current ? "current" : "", card.modified ? "modified" : ""].filter((name) => name !== "").join(" "),
      attributes: { role: "option", "aria-selected": "false", "aria-label": card.modified ? t("{title}, unsaved changes", { title: card.title }) : card.title },
      children: [
        h("div", {
          className: "tab-card-header",
          children: [
            this.actions.iconFor(card),
            h("span", { className: "tab-card-title", text: card.title }),
            ...(card.modified ? [h("span", { className: "tab-card-modified", attributes: { title: t("Unsaved changes") } })] : []),
            close,
          ],
        }),
        h("div", {
          className: "tab-card-picture",
          children: picture !== undefined
            ? [h("img", { attributes: { src: picture, alt: "", draggable: "false" } })]
            : [h("div", { className: "tab-card-placeholder", children: [this.actions.iconFor(card)] })],
        }),
        h("div", { className: "tab-card-where", text: card.where }),
      ],
    });
    element.dataset.type = card.contextType;
    this.handlePointer(element, index);
    return element;
  }

  /**
   * Follow the pointer on a card: a click chooses it, a drag up closes its tab,
   * and in the carousel a drag across turns the cards.
   */
  private handlePointer(element: HTMLElement, index: number): void {
    element.addEventListener("pointerdown", (down) => {
      if (down.button !== 0 || (down.target as HTMLElement).closest(".tab-card-close") !== null) {
        return;
      }

      down.preventDefault();
      element.setPointerCapture(down.pointerId);
      const start = { x: down.clientX, y: down.clientY, position: this.position };
      const width = element.offsetWidth || 1;
      let dragging: "up" | "across" | null = null;
      const move = (event: PointerEvent): void => {
        const dx = event.clientX - start.x;
        const dy = event.clientY - start.y;
        if (dragging === null && Math.hypot(dx, dy) > DRAG_START) {
          dragging = this.mode === "carousel" && Math.abs(dx) > Math.abs(dy) ? "across" : "up";
        }

        if (dragging === "up") {
          const lift = Math.min(dy, 0);
          element.style.translate = `0 ${lift}px`;
          element.style.opacity = String(1 - Math.min(-lift / (CLOSE_DRAG * 2), 0.7));
        } else if (dragging === "across") {
          this.position = Math.max(0, Math.min(this.cards.length - 1, start.position - (LINE * dx) / (width * 0.74)));
          this.place();
        }
      };
      const up = (event: PointerEvent): void => {
        element.removeEventListener("pointermove", move);
        element.removeEventListener("pointerup", up);
        element.removeEventListener("pointercancel", up);
        if (dragging === "up") {
          const closing = event.clientY - start.y < -CLOSE_DRAG;
          element.style.translate = "";
          element.style.opacity = "";
          if (closing) {
            this.actions.close(this.cards[index].contextId);
          }

          return;
        }

        if (dragging === "across") {
          this.select(Math.round(this.position));
          return;
        }

        if (this.mode === "carousel" && index !== this.selected) {
          this.select(index);
          return;
        }

        this.choose(index);
      };
      element.addEventListener("pointermove", move);
      element.addEventListener("pointerup", up);
      element.addEventListener("pointercancel", up);
    });
  }

  private onKey(event: KeyboardEvent): void {
    event.stopPropagation();
    if (event.key === "Escape") {
      event.preventDefault();
      this.dismiss();
      return;
    }

    if (event.key === "Enter" || event.key === " ") {
      event.preventDefault();
      this.choose(this.selected);
      return;
    }

    if (event.key === "Delete" || event.key === "Backspace") {
      event.preventDefault();
      const card = this.cards[this.selected];
      if (card !== undefined) {
        this.actions.close(card.contextId);
      }

      return;
    }

    const key = event.key === "Tab" && event.shiftKey ? "ShiftTab" : alongLine(event.key);
    const perRow = this.mode === "overview" ? this.perRow() : this.cards.length;
    const next = gridStep(this.selected, this.mode === "carousel" && (key === "ArrowUp" || key === "ArrowDown") ? "" : key, this.cards.length, perRow);
    if (next !== this.selected || key === "Tab" || key === "ShiftTab") {
      event.preventDefault();
      this.select(next);
    }
  }

  private onWheel(event: WheelEvent): void {
    if (this.mode !== "carousel") {
      return;
    }

    event.preventDefault();
    this.wheel += Math.abs(event.deltaX) > Math.abs(event.deltaY) ? event.deltaX : event.deltaY;
    if (Math.abs(this.wheel) >= WHEEL_STEP) {
      const step = Math.sign(this.wheel);
      this.wheel = 0;
      this.select(Math.max(0, Math.min(this.cards.length - 1, this.selected + step)));
    }
  }

  /** How many cards the overview's grid has in a row, as it is laid out now. */
  private perRow(): number {
    const tops = this.elements.map((element) => element.offsetTop);
    const first = tops[0];
    const count = tops.filter((top) => top === first).length;
    return Math.max(count, 1);
  }

  private select(index: number): void {
    if (index < 0 || index >= this.cards.length) {
      return;
    }

    this.selected = index;
    this.elements.forEach((element, at) => {
      element.classList.toggle("selected", at === index);
      element.setAttribute("aria-selected", String(at === index));
    });
    this.overlay?.querySelectorAll(".tab-views-dot").forEach((dot, at) => dot.classList.toggle("active", at === index));
    if (this.mode === "overview") {
      this.elements[index]?.scrollIntoView({ block: "nearest" });
      return;
    }

    this.animate();
  }

  /** Turn the carousel towards the selected card, at once if the system asks for less motion. */
  private animate(): void {
    cancelAnimationFrame(this.frame);
    if (window.matchMedia("(prefers-reduced-motion: reduce)").matches) {
      this.position = this.selected;
      this.place();
      return;
    }

    const step = (): void => {
      const gap = this.selected - this.position;
      this.position = Math.abs(gap) < 0.002 ? this.selected : this.position + gap * 0.22;
      this.place();
      if (this.position !== this.selected) {
        this.frame = requestAnimationFrame(step);
      }
    };
    this.frame = requestAnimationFrame(step);
  }

  /** Put each carousel card where it belongs for where the carousel is. */
  private place(): void {
    this.elements.forEach((element, index) => {
      const offset = index - this.position;
      const place = carouselPlace(offset);
      const width = element.offsetWidth;
      element.style.transform =
        `translate(-50%, -50%) translateX(${LINE * place.across * width}px) scale(${place.scale}) rotateY(${LINE * place.turn}deg)`;
      element.style.opacity = String(place.opacity);
      element.style.zIndex = String(place.depth);
      element.style.visibility = Math.abs(offset) > CAROUSEL_REACH + 0.5 ? "hidden" : "visible";
    });
  }

  /** Focus the chosen card's tab and go back to the window. */
  private choose(index: number): void {
    const card = this.cards[index];
    if (card === undefined) {
      return;
    }

    this.returnTo = null;
    this.dismiss();
    this.actions.focus(card.contextId);
  }
}
