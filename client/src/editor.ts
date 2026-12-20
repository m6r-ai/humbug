import { lineCount, offsetAt, positionAt, textEdit } from "./editing.ts";
import { findMatches, markRuns, replaceMatches } from "./find.ts";
import type { FindOptions, FindResult } from "./find.ts";
import type { FindTarget } from "./find-bar.ts";
import { applyHighlight, colourLine } from "./highlight.ts";
import type { CodeSpan, EditorHighlightMessage, EditorMessage } from "./protocol.ts";

/**
 * What an editor tells Humbug: each edit, where the cursor is, and when to save.
 */
export interface EditorActions {
  send(message: Record<string, unknown>): void;
}

const EDIT_SEND_DELAY_MS = 100;
const CURSOR_SEND_DELAY_MS = 250;

// These match .editor-text in style.css: the colours are drawn where the textarea draws its text.
const LINE_HEIGHT = 18;
const TOP_PADDING = 8;
const LEFT_PADDING = 10;

/**
 * An editor drawn in the window: the text, its line numbers, and a status line.
 *
 * Edits are gathered for EDIT_SEND_DELAY_MS and sent as one change to the text
 * Humbug last received.  Each names the version of the text it was made to, so
 * when Humbug changes the text itself, edits made before the window received
 * the change are recognised as out of date and dropped.
 *
 * Humbug colours the text and sends the colours of the lines that change.
 * They are drawn in a layer under the textarea, whose own text is then
 * transparent, and only for the lines in view.  A line whose colours were made
 * for different text, because the user has typed in it since, is drawn plain
 * until its new colours arrive.  A find's matches are marked in the same layer.
 */
export class EditorPane implements FindTarget {
  readonly element: HTMLElement;
  readonly scroller: HTMLTextAreaElement;
  private readonly gutter: HTMLElement;
  private readonly code: HTMLElement;
  private readonly colours: HTMLElement;
  private colourSpans: CodeSpan[][] = [];
  private drawFrame: number | null = null;
  private readonly status: HTMLElement;
  private readonly contextId: string;
  private readonly actions: EditorActions;
  private readonly language: string;
  private readonly indent: string;
  private version: number;
  private sentText: string;
  private shownLines = 0;
  private editTimer: number | null = null;
  private cursorTimer: number | null = null;
  private found: [number, number][] = [];
  private current = -1;

  constructor(message: EditorMessage, actions: EditorActions) {
    this.contextId = message.context_id;
    this.actions = actions;
    this.language = message.language;
    this.indent = message.indent;
    this.version = message.version;
    this.sentText = message.text;

    this.element = document.createElement("div");
    this.element.className = "editor";
    const body = document.createElement("div");
    body.className = "editor-body";
    this.gutter = document.createElement("div");
    this.gutter.className = "editor-gutter";
    this.gutter.setAttribute("aria-hidden", "true");
    this.code = document.createElement("div");
    this.code.className = "editor-code";
    this.colours = document.createElement("div");
    this.colours.className = "editor-colours";
    this.colours.setAttribute("aria-hidden", "true");
    this.scroller = document.createElement("textarea");
    this.scroller.className = "editor-text";
    this.scroller.wrap = "off";
    this.scroller.spellcheck = false;
    this.scroller.readOnly = message.read_only;
    this.scroller.value = message.text;
    this.status = document.createElement("div");
    this.status.className = "editor-status";
    this.code.append(this.colours, this.scroller);
    body.append(this.gutter, this.code);
    this.element.append(body, this.status);

    this.scroller.addEventListener("input", () => this.onInput());
    this.scroller.addEventListener("scroll", () => {
      this.gutter.scrollTop = this.scroller.scrollTop;
      this.scheduleColours();
    });
    new ResizeObserver(() => this.scheduleColours()).observe(this.scroller);
    this.scroller.addEventListener("keydown", (event) => this.onKeyDown(event));
    for (const name of ["select", "keyup", "mouseup", "focus"]) {
      this.scroller.addEventListener(name, () => this.onCursorMoved());
    }

    this.drawLineNumbers();
    this.drawStatus();
  }

  /**
   * Replace the text with a new version from Humbug, keeping the cursor and scroll where they were.
   */
  replaceText(text: string, version: number): void {
    this.version = version;
    this.sentText = text;
    if (this.editTimer !== null) {
      // Edits not yet sent were made to the text being replaced, so they are dropped with it.
      window.clearTimeout(this.editTimer);
      this.editTimer = null;
    }

    if (this.scroller.value !== text) {
      const { selectionStart, selectionEnd, scrollTop } = this.scroller;
      this.scroller.value = text;
      this.scroller.setSelectionRange(Math.min(selectionStart, text.length), Math.min(selectionEnd, text.length));
      this.scroller.scrollTop = scrollTop;
      this.drawLineNumbers();
      this.drawStatus();
      this.scheduleColours();
    }
  }

  /**
   * Take the colours of the lines Humbug sent, and draw them.
   */
  highlight(message: EditorHighlightMessage): void {
    this.colourSpans = applyHighlight(this.colourSpans, message);
    this.code.classList.toggle("coloured", this.colourSpans.length > 0);
    this.scheduleColours();
  }

  /**
   * Move the cursor to a line and column, and bring it into the middle of the view.
   */
  goto(line: number, column: number): void {
    const offset = offsetAt(this.scroller.value, line, column);
    this.scroller.setSelectionRange(offset, offset);
    const lineHeight = parseFloat(getComputedStyle(this.scroller).lineHeight) || 18;
    this.scroller.scrollTop = Math.max(0, (line - 1) * lineHeight - this.scroller.clientHeight / 2);
    this.gutter.scrollTop = this.scroller.scrollTop;
    this.drawStatus();
    this.onCursorMoved();
  }

  /**
   * Select characters on a line, as a search match is shown, and put the cursor in the editor.
   */
  select(line: number, column: number, length: number): void {
    const text = this.scroller.value;
    this.scroller.focus();
    this.scroller.setSelectionRange(offsetAt(text, line, column), offsetAt(text, line, column + length));
    this.drawStatus();
    this.onCursorMoved();
  }

  /** Find a query in the text, marking every match. */
  search(query: string, options: FindOptions): FindResult {
    const result = findMatches(this.scroller.value, query, options);
    this.found = result.matches;
    this.current = -1;
    this.scheduleColours();
    return result;
  }

  /** Return where a find starts from: the start of the selection. */
  position(): number {
    return this.scroller.selectionStart;
  }

  /** Make a match the current one: select it, and bring it into the middle of the view. */
  show(index: number): void {
    const [start, end] = this.found[index];
    this.current = index;
    this.scroller.setSelectionRange(start, end);
    const text = this.scroller.value;
    const { line, column } = positionAt(text, start);
    this.scroller.scrollTop = Math.max(0, TOP_PADDING + (line - 1) * LINE_HEIGHT - this.scroller.clientHeight / 2);
    const left = LEFT_PADDING + (column - 1) * this.characterWidth();
    if (left < this.scroller.scrollLeft || left > this.scroller.scrollLeft + this.scroller.clientWidth - 40) {
      this.scroller.scrollLeft = Math.max(0, left - this.scroller.clientWidth / 2);
    }

    this.gutter.scrollTop = this.scroller.scrollTop;
    this.drawStatus();
    this.scheduleColours();
  }

  /** Stop marking a find's matches. */
  clear(): void {
    this.found = [];
    this.current = -1;
    this.scheduleColours();
  }

  /** Return whether matches can be replaced: not in a read-only editor. */
  canReplace(): boolean {
    return !this.scroller.readOnly;
  }

  /**
   * Replace one match, or every match, as typing would, so the change can be undone and reaches Humbug.
   */
  replace(index: number | "all", replacement: string): void {
    const text = this.scroller.value;
    const [start, end, inserted] =
      index === "all" ? [0, text.length, replaceMatches(text, this.found, replacement)] : [...this.found[index], replacement];
    this.scroller.focus();
    this.scroller.setSelectionRange(start, end);
    // Inserting as the user would is what puts the change in the undo history.
    if (!document.execCommand("insertText", false, inserted)) {
      this.scroller.setRangeText(inserted, start, end, "end");
    }

    this.onInput();
  }

  private characterWidth(): number {
    const context = document.createElement("canvas").getContext("2d");
    if (context === null) {
      return 8;
    }

    context.font = getComputedStyle(this.scroller).font;
    return context.measureText("0").width || 8;
  }

  private onInput(): void {
    this.drawLineNumbers();
    this.drawStatus();
    this.scheduleColours();
    if (this.editTimer === null) {
      this.editTimer = window.setTimeout(() => this.sendEdit(), EDIT_SEND_DELAY_MS);
    }
  }

  /**
   * Send any edits not yet sent.
   */
  sendEdit(): void {
    if (this.editTimer !== null) {
      window.clearTimeout(this.editTimer);
      this.editTimer = null;
    }

    const text = this.scroller.value;
    const edit = textEdit(this.sentText, text);
    if (edit === null) {
      return;
    }

    this.sentText = text;
    this.actions.send({ type: "editor_edit", context_id: this.contextId, version: this.version, ...edit });
  }

  /**
   * Save the file.
   */
  save(): void {
    // Edits not yet sent go first, so what is saved is what the user sees.
    this.sendEdit();
    this.actions.send({ type: "editor_save", context_id: this.contextId });
  }

  private onKeyDown(event: KeyboardEvent): void {
    if (event.key === "Tab" && !event.shiftKey && !event.ctrlKey && !event.metaKey && !this.scroller.readOnly) {
      event.preventDefault();
      this.scroller.setRangeText(this.indent, this.scroller.selectionStart, this.scroller.selectionEnd, "end");
      this.onInput();
    }
  }

  private onCursorMoved(): void {
    this.drawStatus();
    if (this.cursorTimer !== null) {
      window.clearTimeout(this.cursorTimer);
    }

    this.cursorTimer = window.setTimeout(() => {
      this.cursorTimer = null;
      this.actions.send({ type: "editor_cursor", context_id: this.contextId, cursor: this.cursorInfo() });
    }, CURSOR_SEND_DELAY_MS);
  }

  private cursorInfo(): Record<string, unknown> {
    const text = this.scroller.value;
    const { selectionStart, selectionEnd, selectionDirection } = this.scroller;
    const cursorOffset = selectionDirection === "backward" ? selectionStart : selectionEnd;
    const cursor = positionAt(text, cursorOffset);
    const info: Record<string, unknown> = { ...cursor, has_selection: selectionStart !== selectionEnd };
    if (selectionStart !== selectionEnd) {
      const start = positionAt(text, selectionStart);
      const end = positionAt(text, selectionEnd);
      info.selection_start_line = start.line;
      info.selection_start_column = start.column;
      info.selection_end_line = end.line;
      info.selection_end_column = end.column;
      info.selected_text = text.slice(selectionStart, selectionEnd);
    }

    return info;
  }

  private scheduleColours(): void {
    if (this.drawFrame === null) {
      this.drawFrame = window.requestAnimationFrame(() => {
        this.drawFrame = null;
        this.drawColours();
      });
    }
  }

  private drawColours(): void {
    const coloured = this.colourSpans.length > 0;
    if (!coloured && this.found.length === 0) {
      this.colours.replaceChildren();
      return;
    }

    // Without colours, the layer draws only the matches, under the textarea's own text.
    this.colours.classList.toggle("marks-only", !coloured);
    const { scrollTop, scrollLeft, clientHeight } = this.scroller;
    const lines = this.scroller.value.split("\n");
    const first = Math.max(0, Math.floor((scrollTop - TOP_PADDING) / LINE_HEIGHT));
    const last = Math.min(lines.length, first + Math.ceil(clientHeight / LINE_HEIGHT) + 2);
    let lineStart = 0;
    for (let index = 0; index < first; index++) {
      lineStart += lines[index].length + 1;
    }

    let match = 0;
    const rows: HTMLElement[] = [];
    for (let index = first; index < last; index++) {
      const line = lines[index];
      const lineEnd = lineStart + line.length;
      while (match < this.found.length && this.found[match][1] <= lineStart) {
        match++;
      }

      const marks: [number, number, "match" | "current"][] = [];
      for (let next = match; next < this.found.length && this.found[next][0] <= lineEnd; next++) {
        const [start, end] = this.found[next];
        marks.push([start - lineStart, end - lineStart, next === this.current ? "current" : "match"]);
      }

      const row = document.createElement("div");
      row.style.top = `${TOP_PADDING + index * LINE_HEIGHT - scrollTop}px`;
      row.style.left = `${LEFT_PADDING - scrollLeft}px`;
      const runs: [string, number | null][] = (coloured ? colourLine(line, this.colourSpans[index]) : null) ?? [[line, null]];
      for (const [text, style, mark] of markRuns(runs, marks)) {
        const run = document.createElement("span");
        run.className = [style === null ? "" : `syntax-${style}`, mark === null ? "" : `find-${mark}`].join(" ").trim();
        run.textContent = text;
        row.append(run);
      }

      rows.push(row);
      lineStart = lineEnd + 1;
    }

    this.colours.replaceChildren(...rows);
  }

  private drawLineNumbers(): void {
    const lines = lineCount(this.scroller.value);
    if (lines === this.shownLines) {
      return;
    }

    this.shownLines = lines;
    const numbers: string[] = [];
    for (let line = 1; line <= lines; line++) {
      numbers.push(String(line));
    }

    this.gutter.textContent = numbers.join("\n");
    this.gutter.scrollTop = this.scroller.scrollTop;
  }

  private drawStatus(): void {
    const { line, column } = positionAt(this.scroller.value, this.scroller.selectionEnd);
    const parts = [this.language, `Ln ${line}, Col ${column}`];
    if (this.scroller.readOnly) {
      parts.push("Read-only");
    }

    this.status.textContent = parts.filter((part) => part !== "").join("  ·  ");
  }
}
