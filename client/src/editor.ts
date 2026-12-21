import { changedRange, characterCount, offsetAt, positionAt, textEdit } from "./editing.ts";
import { applyHighlight } from "./highlight.ts";
import { t } from "./i18n.ts";
import { HUMBUG_LANGUAGE, colourModel, coloursHaveChanged, editorFontOptions, monaco } from "./monaco.ts";
import type { CodeSpan, EditorHighlightMessage, EditorMessage } from "./protocol.ts";

/**
 * What an editor tells Humbug: each edit, where the cursor is, and when to save.
 */
export interface EditorActions {
  send(message: Record<string, unknown>): void;
}

const EDIT_SEND_DELAY_MS = 100;
const CURSOR_SEND_DELAY_MS = 250;

/**
 * An editor drawn in the window: the text in a code editor, and a status line.
 *
 * Edits are gathered for EDIT_SEND_DELAY_MS and sent as one change to the text
 * Humbug last received.  Each names the version of the text it was made to, so
 * when Humbug changes the text itself, edits made before the window received
 * the change are recognised as out of date and dropped.  A change Humbug makes
 * is applied as an edit, so the user's undo history survives it, and undoing
 * it is an edit like any other.
 *
 * Humbug colours the text and sends the colours of the lines that change; the
 * editor draws them as semantic tokens, keeping them in place as the user
 * types until new colours arrive.  A line whose colours were made for other
 * text is drawn plain.
 */
export class EditorPane {
  readonly element: HTMLElement;
  /** What holds the editor; the editor keeps its own scroll position. */
  readonly scroller: HTMLElement;
  private readonly editor: monaco.editor.IStandaloneCodeEditor;
  private readonly model: monaco.editor.ITextModel;
  private readonly status: HTMLElement;
  private readonly contextId: string;
  private readonly actions: EditorActions;
  private readonly language: string;
  private readonly readOnly: boolean;
  private colourSpans: CodeSpan[][] = [];
  private version: number;
  private sentText: string;
  private applyingHumbugChange = false;
  private editTimer: number | null = null;
  private cursorTimer: number | null = null;

  constructor(message: EditorMessage, actions: EditorActions) {
    this.contextId = message.context_id;
    this.actions = actions;
    this.language = message.language;
    this.readOnly = message.read_only;
    this.version = message.version;
    this.sentText = message.text;

    this.element = document.createElement("div");
    this.element.className = "editor";
    this.scroller = document.createElement("div");
    this.scroller.className = "editor-host";
    this.status = document.createElement("div");
    this.status.className = "editor-status";
    this.element.append(this.scroller, this.status);

    this.model = monaco.editor.createModel(message.text, HUMBUG_LANGUAGE);
    const tabs = message.indent === "\t";
    const size = tabs ? 4 : Math.max(1, message.indent.length);
    this.model.updateOptions({ insertSpaces: !tabs, tabSize: size, indentSize: size });
    colourModel(this.model, () => this.colourSpans);
    this.editor = monaco.editor.create(this.scroller, {
      model: this.model,
      readOnly: message.read_only,
      automaticLayout: true,
      fontFamily: getComputedStyle(document.documentElement).getPropertyValue("--hb-font-code").trim(),
      ...editorFontOptions(),
      "semanticHighlighting.enabled": true,
      minimap: { enabled: true, renderCharacters: false },
      scrollBeyondLastLine: false,
      smoothScrolling: true,
      cursorBlinking: "smooth",
      renderWhitespace: "selection",
      stickyScroll: { enabled: true },
      folding: true,
      foldingStrategy: "indentation",
      showFoldingControls: "mouseover",
      quickSuggestions: false,
      wordBasedSuggestions: "off",
      fixedOverflowWidgets: true,
      padding: { top: 8 },
      ariaLabel: t("{language} editor", { language: message.language || t("Text") }),
    });

    this.model.onDidChangeContent(() => this.onInput());
    this.editor.onDidChangeCursorSelection(() => this.onCursorMoved());
    this.drawStatus();
  }

  /**
   * Put the keyboard in the editor.
   */
  focus(): void {
    this.editor.focus();
  }

  /**
   * Return how many lines the text has.
   */
  lineCount(): number {
    return this.model.getLineCount();
  }

  /**
   * Replace the text with a new version from Humbug, as one edit, keeping the cursor and scroll where they were.
   */
  replaceText(text: string, version: number): void {
    this.version = version;
    this.sentText = text;
    if (this.editTimer !== null) {
      // Edits not yet sent were made to the text being replaced, so they are dropped with it.
      window.clearTimeout(this.editTimer);
      this.editTimer = null;
    }

    const current = this.model.getValue();
    if (current === text) {
      return;
    }

    const [start, end, inserted] = changedRange(current, text);
    const range = monaco.Range.fromPositions(this.model.getPositionAt(start), this.model.getPositionAt(end));
    this.applyingHumbugChange = true;
    try {
      this.model.pushEditOperations(this.editor.getSelections(), [{ range, text: inserted }], () => null);
    } finally {
      this.applyingHumbugChange = false;
    }

    this.drawStatus();
  }

  /**
   * Take the colours of the lines Humbug sent, and draw them.
   */
  highlight(message: EditorHighlightMessage): void {
    this.colourSpans = applyHighlight(this.colourSpans, message);
    coloursHaveChanged();
  }

  /**
   * Move the cursor to a line and column, counted in characters, and bring it into the middle of the view.
   */
  goto(line: number, column: number): void {
    const position = this.positionAt(line, column);
    this.editor.setPosition(position);
    this.editor.revealPositionInCenter(position);
  }

  /**
   * Select characters on a line, as a search match is shown, and put the keyboard in the editor.
   */
  select(line: number, column: number, length: number): void {
    const range = monaco.Range.fromPositions(this.positionAt(line, column), this.positionAt(line, column + length));
    this.editor.setSelection(range);
    this.editor.revealRangeInCenter(range, monaco.editor.ScrollType.Smooth);
    this.editor.focus();
  }

  /**
   * Open the editor's own find, or find and replace, looking for the selected text.
   */
  find(replacing: boolean): void {
    this.editor.focus();
    const action = replacing && !this.readOnly ? "editor.action.startFindReplaceAction" : "actions.find";
    void this.editor.getAction(action)?.run();
  }

  /**
   * Ask for a line to go to, in the editor's own prompt.
   */
  askLine(): void {
    this.editor.focus();
    void this.editor.getAction("editor.action.gotoLine")?.run();
  }

  /**
   * Send any edits not yet sent.
   */
  sendEdit(): void {
    if (this.editTimer !== null) {
      window.clearTimeout(this.editTimer);
      this.editTimer = null;
    }

    const text = this.model.getValue();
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

  /**
   * Release the editor and its text, once its tab has closed.
   */
  dispose(): void {
    for (const timer of [this.editTimer, this.cursorTimer]) {
      if (timer !== null) {
        window.clearTimeout(timer);
      }
    }

    this.editor.dispose();
    this.model.dispose();
  }

  private positionAt(line: number, column: number): monaco.Position {
    const clampedLine = Math.min(Math.max(1, line), this.model.getLineCount());
    const lineText = this.model.getLineContent(clampedLine);
    return new monaco.Position(clampedLine, offsetAt(lineText, 1, column) + 1);
  }

  private onInput(): void {
    this.drawStatus();
    if (!this.applyingHumbugChange && this.editTimer === null) {
      this.editTimer = window.setTimeout(() => this.sendEdit(), EDIT_SEND_DELAY_MS);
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
    const selection = this.editor.getSelection();
    if (selection === null) {
      return { line: 1, column: 1, has_selection: false };
    }

    const text = this.model.getValue();
    const at = (position: monaco.IPosition): { line: number; column: number } => positionAt(text, this.model.getOffsetAt(position));
    const info: Record<string, unknown> = { ...at(selection.getPosition()), has_selection: !selection.isEmpty() };
    if (!selection.isEmpty()) {
      const start = at(selection.getStartPosition());
      const end = at(selection.getEndPosition());
      info.selection_start_line = start.line;
      info.selection_start_column = start.column;
      info.selection_end_line = end.line;
      info.selection_end_column = end.column;
      info.selected_text = this.model.getValueInRange(selection);
    }

    return info;
  }

  private drawStatus(): void {
    // The editor is not made yet when the model first reports its text.
    const position = (this.editor as monaco.editor.IStandaloneCodeEditor | undefined)?.getPosition() ?? new monaco.Position(1, 1);
    const column = characterCount(this.model.getLineContent(position.lineNumber).slice(0, position.column - 1)) + 1;
    const parts = [this.language, t("Ln {line}, Col {column}", { line: position.lineNumber, column })];
    if (this.readOnly) {
      parts.push(t("Read-only"));
    }

    this.status.textContent = parts.filter((part) => part !== "").join("  ·  ");
  }
}
