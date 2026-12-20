import { h } from "../dom.ts";
import { t } from "../i18n.ts";
import { makeButton } from "./button.ts";
import { icon } from "./icons.ts";

/**
 * How much a notification matters.
 */
export type Severity = "info" | "success" | "warning" | "error";

const SHOWN_MS: Record<Severity, number> = { info: 5000, success: 4000, warning: 8000, error: 10000 };
const MOST_SHOWN = 4;

/**
 * Notifications in the corner of the window, newest at the bottom.
 *
 * Each closes by itself, errors last longest, and none closes while the
 * pointer is over it, so it can be read.  An error is announced to screen
 * readers at once; anything else politely.  The same message shown again
 * while it is still up is not shown twice: its time is renewed instead.
 */
export class Notifications {
  readonly element: HTMLElement;
  private readonly shown = new Map<string, { close: () => void; restart: () => void }>();

  constructor() {
    this.element = h("div", { className: "hb-toasts hb-chrome" });
  }

  /** Show a notification. */
  show(severity: Severity, message: string): void {
    const key = `${severity}\n${message}`;
    const existing = this.shown.get(key);
    if (existing !== undefined) {
      existing.restart();
      return;
    }

    const node = h("div", {
      className: `hb-toast hb-toast-${severity}`,
      attributes: { role: severity === "error" ? "alert" : "status" },
    });
    let timer = 0;
    const close = (): void => {
      window.clearTimeout(timer);
      this.shown.delete(key);
      node.remove();
    };
    const restart = (): void => {
      window.clearTimeout(timer);
      timer = window.setTimeout(close, SHOWN_MS[severity]);
    };
    const icons = { info: "info", success: "check", warning: "warning", error: "error" } as const;
    node.append(
      icon(icons[severity]),
      h("div", { className: "hb-toast-message hb-selectable", text: message }),
      makeButton({ label: t("Dismiss"), icon: "close", iconOnly: true, kind: "ghost", size: "sm", onClick: close }),
    );
    node.addEventListener("pointerenter", () => window.clearTimeout(timer));
    node.addEventListener("pointerleave", restart);
    this.shown.set(key, { close, restart });
    this.element.append(node);
    restart();
    while (this.shown.size > MOST_SHOWN) {
      const [oldest] = this.shown.values();
      oldest.close();
    }
  }
}
