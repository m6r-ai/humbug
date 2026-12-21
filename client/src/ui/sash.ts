import { h } from "../dom.ts";
import { isRightToLeft } from "../i18n.ts";

/**
 * What a sash does as it is dragged or moved from the keyboard.
 */
export interface SashOptions {
  label: string;
  /**
   * Called with how far the pointer has moved, in pixels, since the drag began,
   * counted towards the end of the line: rightwards, or leftwards in Arabic.
   */
  drag: (deltaPx: number) => void;
  /** Called when a drag begins, so the sizes it starts from can be kept. */
  start: () => void;
  /** Called when a drag ends. */
  end: () => void;
  /** Called on a double click: put the size back as it was at first. */
  reset: () => void;
}

const KEY_STEP = 16;

/**
 * Make a vertical boundary that resizes what is either side of it.
 *
 * It is dragged with the pointer, which it captures so a fast drag does not
 * lose it, or moved from the keyboard with the arrow keys, as a separator.
 */
export function makeSash(options: SashOptions): HTMLElement {
  const sash = h("div", {
    className: "hb-sash",
    attributes: { role: "separator", "aria-orientation": "vertical", "aria-label": options.label, tabindex: "0" },
  });
  let startX = 0;
  let dragging = false;
  sash.addEventListener("pointerdown", (event) => {
    if (event.button !== 0) {
      return;
    }

    event.preventDefault();
    dragging = true;
    startX = event.clientX;
    sash.setPointerCapture(event.pointerId);
    sash.classList.add("hb-sash-active");
    document.documentElement.classList.add("hb-resizing");
    options.start();
  });
  sash.addEventListener("pointermove", (event) => {
    if (dragging) {
      options.drag(alongLine(event.clientX - startX));
    }
  });
  const finish = (): void => {
    if (dragging) {
      dragging = false;
      sash.classList.remove("hb-sash-active");
      document.documentElement.classList.remove("hb-resizing");
      options.end();
    }
  };
  sash.addEventListener("pointerup", finish);
  sash.addEventListener("pointercancel", finish);
  sash.addEventListener("lostpointercapture", finish);
  sash.addEventListener("dblclick", () => options.reset());
  sash.addEventListener("keydown", (event) => {
    const step = event.key === "ArrowLeft" ? -KEY_STEP : event.key === "ArrowRight" ? KEY_STEP : 0;
    if (step !== 0) {
      event.preventDefault();
      options.start();
      options.drag(alongLine(step));
      options.end();
    }
  });
  return sash;
}

/**
 * Turn a movement across the screen into one along the line, which runs from right to left in Arabic.
 */
function alongLine(deltaPx: number): number {
  return isRightToLeft() ? -deltaPx : deltaPx;
}
