import { button } from "./dom.ts";
import { findMatches, matchFrom } from "./find.ts";
import type { FindOptions, FindResult } from "./find.ts";

/**
 * Something a find bar searches: an editor, or the text another tab shows.
 */
export interface FindTarget {
  /** Find a query, marking every match. */
  search(query: string, options: FindOptions): FindResult;
  /** Return where a find starts from: the start of the current match, or the cursor. */
  position(): number;
  /** Make a match the current one, and bring it into view. */
  show(index: number): void;
  /** Stop marking matches. */
  clear(): void;
  /** Return whether matches can be replaced. */
  canReplace(): boolean;
  /** Replace one match, or every match. */
  replace(index: number | "all", replacement: string): void;
}

const MATCH_HIGHLIGHT = "find-match";
const CURRENT_HIGHLIGHT = "find-current";

/**
 * Return whether the browser can mark text without changing the page, which the window uses to mark matches outside editors.
 */
function canHighlight(): boolean {
  return typeof Highlight !== "undefined" && typeof CSS !== "undefined" && "highlights" in CSS;
}

/**
 * The text a tab other than an editor shows, searched where it is shown.
 *
 * The tab's view is asked for each time, since a tab draws a new one when its
 * content changes; the matches are those of the view last searched.
 *
 * Matches are marked with the browser's highlights where it has them, which
 * leave the page as it is; where it does not, the current match is only
 * brought into view.  Button labels are not searched.  Nothing can be replaced.
 */
export class TextFindTarget implements FindTarget {
  private readonly view: () => { element: HTMLElement; scroller: HTMLElement } | undefined;
  private scroller: HTMLElement | null = null;
  private ranges: Range[] = [];
  private starts: number[] = [];
  private from = 0;

  constructor(view: () => { element: HTMLElement; scroller: HTMLElement } | undefined) {
    this.view = view;
  }

  search(query: string, options: FindOptions): FindResult {
    const view = this.view();
    this.scroller = view?.scroller ?? null;
    if (view === undefined) {
      this.clear();
      return { matches: [], problem: null };
    }

    const nodes: Text[] = [];
    const offsets: number[] = [];
    let text = "";
    const walker = document.createTreeWalker(view.element, NodeFilter.SHOW_TEXT, {
      acceptNode: (node) =>
        node.parentElement?.closest("button, select, option") ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT,
    });
    for (let node = walker.nextNode(); node !== null; node = walker.nextNode()) {
      nodes.push(node as Text);
      offsets.push(text.length);
      text += (node as Text).data;
    }

    const result = findMatches(text, query, options);
    const locate = (offset: number, end: boolean): [Text, number] => {
      // The node an offset falls in: the last starting at or before it, or, for
      // the end of a match, the last starting before it.
      let low = 0;
      let high = nodes.length - 1;
      while (low < high) {
        const middle = Math.ceil((low + high) / 2);
        if (end ? offsets[middle] < offset : offsets[middle] <= offset) {
          low = middle;
        } else {
          high = middle - 1;
        }
      }

      return [nodes[low], offset - offsets[low]];
    };
    this.ranges = result.matches.map(([start, end]) => {
      const range = document.createRange();
      range.setStart(...locate(start, false));
      range.setEnd(...locate(end, true));
      return range;
    });
    this.starts = result.matches.map(([start]) => start);
    if (canHighlight()) {
      CSS.highlights.set(MATCH_HIGHLIGHT, new Highlight(...this.ranges));
      CSS.highlights.delete(CURRENT_HIGHLIGHT);
    }

    return result;
  }

  position(): number {
    return this.from;
  }

  show(index: number): void {
    const range = this.ranges[index];
    this.from = this.starts[index];
    if (canHighlight()) {
      CSS.highlights.set(CURRENT_HIGHLIGHT, new Highlight(range));
    }

    const scroller = this.scroller;
    if (scroller === null || !scroller.isConnected) {
      return;
    }

    const box = range.getBoundingClientRect();
    const view = scroller.getBoundingClientRect();
    if (box.top < view.top || box.bottom > view.bottom) {
      scroller.scrollTop += box.top - view.top - scroller.clientHeight / 2;
    }
  }

  clear(): void {
    this.ranges = [];
    if (canHighlight()) {
      CSS.highlights.delete(MATCH_HIGHLIGHT);
      CSS.highlights.delete(CURRENT_HIGHLIGHT);
    }
  }

  canReplace(): boolean {
    return false;
  }

  replace(): void {
    // Text shown outside an editor cannot be changed.
  }
}

function toggle(label: string, title: string, onChange: () => void): HTMLButtonElement {
  const node = button(label, "find-toggle", () => {
    node.setAttribute("aria-pressed", String(node.getAttribute("aria-pressed") !== "true"));
    onChange();
  });
  node.title = title;
  node.setAttribute("aria-label", title);
  node.setAttribute("aria-pressed", "false");
  return node;
}

/**
 * The bar that finds, and in an editor replaces, text in a tab.
 *
 * Enter goes to the next match and Shift-Enter to the one before; Escape
 * closes the bar.  Each change to the query or its options finds again, from
 * the cursor or the match last shown.
 */
export class FindBar {
  readonly element: HTMLElement;
  private readonly query: HTMLInputElement;
  private readonly replacement: HTMLInputElement;
  private readonly replaceRow: HTMLElement;
  private readonly count: HTMLElement;
  private readonly caseSensitive: HTMLButtonElement;
  private readonly wholeWord: HTMLButtonElement;
  private readonly regexp: HTMLButtonElement;
  private readonly onClose: () => void;
  private target: FindTarget | null = null;
  private owner: string | null = null;
  private matches: [number, number][] = [];
  private current = -1;

  constructor(onClose: () => void) {
    this.onClose = onClose;
    this.element = document.createElement("div");
    this.element.className = "find-bar";
    this.element.setAttribute("role", "search");
    const findRow = document.createElement("div");
    findRow.className = "find-row";
    this.query = document.createElement("input");
    this.query.type = "text";
    this.query.className = "find-input";
    this.query.placeholder = "Find";
    this.query.setAttribute("aria-label", "Find");
    this.query.addEventListener("input", () => this.find());
    this.query.addEventListener("keydown", (event) => this.onKey(event, () => this.step(event.shiftKey)));
    this.caseSensitive = toggle("Aa", "Match case", () => this.find());
    this.wholeWord = toggle("ab", "Whole word", () => this.find());
    this.regexp = toggle(".*", "Regular expression", () => this.find());
    this.count = document.createElement("span");
    this.count.className = "find-count";
    const previous = button("↑", "find-step", () => this.step(true));
    previous.title = "Previous match (Shift+Enter)";
    const next = button("↓", "find-step", () => this.step(false));
    next.title = "Next match (Enter)";
    const close = button("×", "find-step", () => this.close());
    close.title = "Close (Escape)";
    findRow.append(this.query, this.caseSensitive, this.wholeWord, this.regexp, this.count, previous, next, close);

    this.replaceRow = document.createElement("div");
    this.replaceRow.className = "find-row";
    this.replacement = document.createElement("input");
    this.replacement.type = "text";
    this.replacement.className = "find-input";
    this.replacement.placeholder = "Replace";
    this.replacement.setAttribute("aria-label", "Replace");
    this.replacement.addEventListener("keydown", (event) => this.onKey(event, () => this.replace(false)));
    this.replaceRow.append(
      this.replacement,
      button("Replace", "find-action", () => this.replace(false)),
      button("Replace All", "find-action", () => this.replace(true)),
    );
    this.element.append(findRow, this.replaceRow);
  }

  /** Return the tab the bar finds in, or null if it is closed. */
  contextId(): string | null {
    return this.owner;
  }

  /**
   * Open the bar on a tab, with replacing if asked for and the tab can, and find what it held or the text given.
   */
  open(contextId: string, target: FindTarget, replacing: boolean, text: string): void {
    if (this.target !== null && this.target !== target) {
      this.target.clear();
    }

    this.owner = contextId;
    this.target = target;
    this.replaceRow.hidden = !(replacing && target.canReplace());
    if (text !== "") {
      this.query.value = text;
    }

    this.find();
  }

  /** Put the cursor in the bar's query, with it selected. */
  focus(): void {
    this.query.focus();
    this.query.select();
  }

  /** Close the bar and stop marking matches. */
  close(): void {
    if (this.target === null) {
      return;
    }

    this.target.clear();
    this.target = null;
    this.owner = null;
    this.matches = [];
    this.element.remove();
    this.onClose();
  }

  private options(): FindOptions {
    const on = (node: HTMLButtonElement): boolean => node.getAttribute("aria-pressed") === "true";
    return { caseSensitive: on(this.caseSensitive), wholeWord: on(this.wholeWord), regexp: on(this.regexp) };
  }

  private find(): void {
    if (this.target === null) {
      return;
    }

    const result = this.target.search(this.query.value, this.options());
    this.matches = result.matches;
    this.current = matchFrom(this.matches, this.target.position(), false);
    if (this.current !== -1) {
      this.target.show(this.current);
    }

    this.drawCount(result.problem);
  }

  /**
   * Find again after the text has changed, without moving the cursor.
   */
  refresh(): void {
    if (this.target === null) {
      return;
    }

    const result = this.target.search(this.query.value, this.options());
    this.matches = result.matches;
    const position = this.target.position();
    this.current = this.matches.findIndex(([start, end]) => start <= position && position <= end);
    this.drawCount(result.problem);
  }

  private step(backward: boolean): void {
    if (this.target === null) {
      return;
    }

    // Found again each time, so a step is right however the text has changed since.
    const result = this.target.search(this.query.value, this.options());
    this.matches = result.matches;
    const position = this.target.position();
    this.current = matchFrom(this.matches, backward ? position : position + 1, backward);
    if (this.current !== -1) {
      this.target.show(this.current);
    }

    this.drawCount(result.problem);
  }

  private replace(all: boolean): void {
    if (this.target === null || this.current === -1 || !this.target.canReplace()) {
      return;
    }

    this.target.replace(all ? "all" : this.current, this.replacement.value);
    this.find();
    this.replacement.focus();
  }

  private onKey(event: KeyboardEvent, enter: () => void): void {
    if (event.key === "Enter") {
      event.preventDefault();
      enter();
    } else if (event.key === "Escape") {
      event.preventDefault();
      this.close();
    }
  }

  private drawCount(problem: string | null): void {
    this.count.classList.toggle("problem", problem !== null);
    if (problem !== null) {
      this.count.textContent = "Invalid";
      this.count.title = problem;
      return;
    }

    this.count.title = "";
    const total = this.matches.length;
    const shown = this.current === -1 ? `${total} found` : `${this.current + 1} of ${total}`;
    this.count.textContent = this.query.value === "" ? "" : total === 0 ? "No matches" : shown;
  }
}
