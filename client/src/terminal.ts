import { IS_MAC } from "./dom.ts";
import { t } from "./i18n.ts";
import type { TerminalMessage, TerminalSpan } from "./protocol.ts";
import { BOLD, DIM, ITALIC, STRIKE, UNDERLINE, applyFrame, spanColours, splitAtColumn } from "./terminal-model.ts";

/**
 * What a terminal tells Humbug: the keys pressed, text pasted, and the size it has room for.
 */
export interface TerminalActions {
  send(message: Record<string, unknown>): void;
}


/**
 * A terminal drawn in the window.
 *
 * The emulator runs in Humbug; the pane draws the lines it is sent, one
 * element per line, so text can be selected and copied as in any page.  Keys
 * are sent as the browser names them and turned into the program's input by
 * Humbug, which knows the modes the program has asked for.
 */
export class TerminalPane {
  readonly element: HTMLElement;
  readonly scroller: HTMLElement;
  private readonly screen: HTMLElement;
  private readonly input: HTMLTextAreaElement;
  private readonly contextId: string;
  private readonly actions: TerminalActions;
  private readonly lines: TerminalSpan[][] = [];
  private readonly rows: HTMLElement[] = [];
  private cursor: [number, number, boolean] = [0, 0, false];
  private reverse = false;
  private size = "";

  constructor(contextId: string, actions: TerminalActions) {
    this.contextId = contextId;
    this.actions = actions;
    this.element = document.createElement("div");
    this.element.className = "terminal";
    this.scroller = document.createElement("div");
    this.scroller.className = "terminal-scroller";
    this.screen = document.createElement("div");
    this.screen.className = "terminal-screen";
    this.input = document.createElement("textarea");
    this.input.className = "terminal-input";
    this.input.setAttribute("aria-label", t("Terminal input"));
    this.input.autocapitalize = "off";
    this.input.spellcheck = false;
    this.scroller.append(this.screen);
    this.element.append(this.scroller, this.input);

    this.input.addEventListener("keydown", (event) => this.onKeyDown(event));
    this.input.addEventListener("paste", (event) => {
      event.preventDefault();
      const text = event.clipboardData?.getData("text/plain") ?? "";
      if (text !== "") {
        this.actions.send({ type: "terminal_paste", context_id: this.contextId, text });
      }
    });
    this.input.addEventListener("compositionend", (event) => {
      if (event.data) {
        this.actions.send({ type: "terminal_paste", context_id: this.contextId, text: event.data });
      }

      this.input.value = "";
    });

    // A click that does not select text puts the keyboard back on the terminal.
    this.scroller.addEventListener("mouseup", () => {
      if (window.getSelection()?.isCollapsed ?? true) {
        this.focus();
      }
    });
    new ResizeObserver(() => this.measure()).observe(this.scroller);
  }

  /**
   * Give the terminal the keyboard.
   */
  focus(): void {
    this.input.focus({ preventScroll: true });
  }

  /**
   * Draw a frame Humbug sent, keeping the newest output in view if it was.
   */
  apply(frame: TerminalMessage): void {
    const following = this.scroller.scrollHeight - this.scroller.scrollTop - this.scroller.clientHeight < 4;
    const previousCursor = this.cursor[0] - frame.trim;
    const changed = applyFrame(this.lines, frame);
    const redrawAll = changed === "all" || frame.reverse !== this.reverse;
    this.reverse = frame.reverse;
    this.cursor = frame.cursor;

    if (frame.reset) {
      this.rows.length = 0;
      this.screen.replaceChildren();
    } else if (frame.trim > 0) {
      for (const row of this.rows.splice(0, frame.trim)) {
        row.remove();
      }
    }

    while (this.rows.length > this.lines.length) {
      this.rows.pop()?.remove();
    }

    while (this.rows.length < this.lines.length) {
      const row = document.createElement("div");
      row.className = "terminal-line";
      this.rows.push(row);
      this.screen.append(row);
    }

    if (redrawAll) {
      this.rows.forEach((_, index) => this.drawLine(index));
    } else {
      for (const index of changed) {
        this.drawLine(index);
      }

      // The cursor's old line is drawn again without it, and its new line with it.
      for (const index of [previousCursor, this.cursor[0]]) {
        if (index >= 0 && index < this.rows.length && !changed.has(index)) {
          this.drawLine(index);
        }
      }
    }

    if (following || frame.reset) {
      this.scroller.scrollTop = this.scroller.scrollHeight;
    }
  }

  private drawLine(index: number): void {
    let spans = this.lines[index] ?? [];
    let cursorIndex = -1;
    if (index === this.cursor[0] && this.cursor[2]) {
      const split = splitAtColumn(spans, this.cursor[1]);
      spans = split.spans;
      cursorIndex = split.index;
    }

    const parts = spans.map((span, spanIndex) => {
      const part = document.createElement("span");
      part.textContent = span[0];
      const { color, background } = spanColours(span, this.reverse);
      if (color !== null) {
        part.style.color = color;
      }

      if (background !== null) {
        part.style.backgroundColor = background;
      }

      const classes: string[] = [];
      if (span[1] & BOLD) classes.push("bold");
      if (span[1] & ITALIC) classes.push("italic");
      if (span[1] & UNDERLINE) classes.push("underline");
      if (span[1] & STRIKE) classes.push("strike");
      if (span[1] & DIM) classes.push("dim");
      if (spanIndex === cursorIndex) classes.push("terminal-cursor");
      part.className = classes.join(" ");
      return part;
    });
    const row = this.rows[index];
    row.replaceChildren(...parts);
    row.classList.toggle("reverse", this.reverse);
  }

  private measure(): void {
    // A line's height is set by its style, so the probe takes its size from a line of its own.
    const probe = document.createElement("div");
    probe.className = "terminal-line";
    probe.style.display = "inline-block";
    probe.textContent = "M".repeat(10);
    this.screen.append(probe);
    const { width, height } = probe.getBoundingClientRect();
    probe.remove();
    if (width === 0 || height === 0) {
      return;
    }

    const cols = Math.max(1, Math.floor(this.scroller.clientWidth / (width / 10)));
    const rows = Math.max(1, Math.floor(this.scroller.clientHeight / height));
    const size = `${rows}x${cols}`;
    if (size !== this.size) {
      this.size = size;
      this.actions.send({ type: "terminal_resize", context_id: this.contextId, rows, cols });
    }
  }

  private onKeyDown(event: KeyboardEvent): void {
    if (event.isComposing || event.key === "Process") {
      return;
    }

    // Copying and pasting are left to the browser: Command on a Mac, and
    // Control with Shift elsewhere, since Control alone is the terminal's.
    const shortcut = IS_MAC ? event.metaKey : event.ctrlKey && event.shiftKey;
    if (shortcut && ["c", "v", "C", "V"].includes(event.key)) {
      if (event.key.toLowerCase() === "c") {
        event.preventDefault();
        void navigator.clipboard.writeText(window.getSelection()?.toString() ?? "");
      }

      return;
    }

    if (event.metaKey) {
      return;
    }

    event.preventDefault();
    this.scroller.scrollTop = this.scroller.scrollHeight;
    this.actions.send({
      type: "terminal_key",
      context_id: this.contextId,
      key: event.key,
      ctrl: event.ctrlKey,
      alt: event.altKey,
      shift: event.shiftKey,
    });
  }
}
