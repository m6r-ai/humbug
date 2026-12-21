import { h } from "./dom.ts";
import { HUMBUG_LANGUAGE, colourModel, coloursHaveChanged, editorFontOptions, monaco } from "./monaco.ts";
import type { CodeSpan, DiffMessage } from "./protocol.ts";
import { plural, t } from "./i18n.ts";
import { makeButton } from "./ui/button.ts";

/** Where the window keeps the user's choice of layout for diffs. */
const COLLAPSE_KEY = "humbug.diff.collapse";

/**
 * Return how many changes a diff has, as the toolbar says it.
 */
function changeSummary(changes: number): string {
  if (changes === 0) {
    return t("No changes");
  }

  return plural(changes, "{count} change", "{count} changes");
}

/**
 * A diff drawn in the window: the two versions Humbug compares, in Monaco's diff editor.
 *
 * Monaco works out the differences, down to the characters within a line, and
 * draws them side by side or inline: first as the mindspace's settings say, and
 * then as the user switches this diff.  Whether unchanged regions are folded
 * away is the user's choice, kept for every diff.  Each side is in
 * Humbug's colours for its language.  When Humbug has no diff to show, its
 * message is shown in place of the editor.
 */
export class DiffPane {
  readonly element: HTMLElement;
  /** What holds the diff editor; the editor keeps its own scroll position. */
  readonly scroller: HTMLElement;
  private readonly editor: monaco.editor.IStandaloneDiffEditor;
  private readonly original: monaco.editor.ITextModel;
  private readonly modified: monaco.editor.ITextModel;
  private readonly message: HTMLElement;
  private readonly toolbar: HTMLElement;
  private readonly summary: HTMLElement;
  private readonly language: HTMLElement;
  private readonly layoutButton: HTMLButtonElement;
  private readonly collapseButton: HTMLButtonElement;
  private oldColours: CodeSpan[][] = [];
  private newColours: CodeSpan[][] = [];
  private inline: boolean;
  private collapse = localStorage.getItem(COLLAPSE_KEY) === "true";
  private reveal: number | "first" | null = null;

  constructor(message: DiffMessage) {
    this.inline = !message.side_by_side;
    this.summary = h("span", { className: "diff-summary" });
    this.language = h("span", { className: "diff-language" });
    const previous = makeButton({ label: t("Previous change"), kind: "ghost", size: "sm", icon: "chevronUp", iconOnly: true, onClick: () => this.step("previous") });
    const next = makeButton({ label: t("Next change"), kind: "ghost", size: "sm", icon: "chevronDown", iconOnly: true, onClick: () => this.step("next") });
    this.layoutButton = makeButton({ label: "", kind: "ghost", size: "sm", onClick: () => this.setInline(!this.inline) });
    this.collapseButton = makeButton({ label: "", kind: "ghost", size: "sm", onClick: () => this.setCollapse(!this.collapse) });
    this.toolbar = h("div", {
      className: "diff-toolbar",
      attributes: { role: "toolbar", "aria-label": t("Diff") },
      children: [this.summary, previous, next, h("span", { className: "diff-toolbar-spacer" }), this.language, this.collapseButton, this.layoutButton],
    });
    this.scroller = h("div", { className: "diff-host" });
    this.message = h("div", { className: "diff-message" });
    this.element = h("div", { className: "diff", children: [this.toolbar, this.scroller, this.message] });

    this.original = monaco.editor.createModel("", HUMBUG_LANGUAGE);
    this.modified = monaco.editor.createModel("", HUMBUG_LANGUAGE);
    colourModel(this.original, () => this.oldColours);
    colourModel(this.modified, () => this.newColours);
    // Monaco takes the window-wide options, Humbug's colours as semantic tokens among them, from a diff editor's construction.
    const options: monaco.editor.IStandaloneDiffEditorConstructionOptions & monaco.editor.IGlobalEditorOptions = {
      readOnly: true,
      originalEditable: false,
      automaticLayout: true,
      renderSideBySide: !this.inline,
      useInlineViewWhenSpaceIsLimited: true,
      hideUnchangedRegions: { enabled: this.collapse },
      fontFamily: getComputedStyle(document.documentElement).getPropertyValue("--hb-font-code").trim(),
      ...editorFontOptions(),
      minimap: { enabled: false },
      scrollBeyondLastLine: false,
      smoothScrolling: true,
      renderOverviewRuler: true,
      contextmenu: false,
      "semanticHighlighting.enabled": true,
    };
    this.editor = monaco.editor.createDiffEditor(this.scroller, options);
    this.editor.setModel({ original: this.original, modified: this.modified });

    this.editor.onDidUpdateDiff(() => this.onDiffUpdated());
    this.drawToggles();
    this.show(message);
  }

  /**
   * Show the versions Humbug sent, or its message when there is no diff.
   *
   * A diff sent again, after the file changed, keeps the user's place.
   */
  show(message: DiffMessage): void {
    const hasDiff = message.message === null;
    this.scroller.hidden = !hasDiff;
    this.toolbar.hidden = !hasDiff;
    this.message.hidden = hasDiff;
    this.message.textContent = message.message ?? "";
    this.language.textContent = message.language;
    this.oldColours = message.old_colours;
    this.newColours = message.new_colours;
    if (this.original.getValue() !== message.old_text) {
      this.original.setValue(message.old_text);
    }

    if (this.modified.getValue() !== message.new_text) {
      this.modified.setValue(message.new_text);
    }

    coloursHaveChanged();
    if (message.initial_line !== null) {
      this.reveal = message.initial_line;
    } else if (this.reveal === null && this.summary.textContent === "") {
      // Opened for the first time without a line: the first change is shown.
      this.reveal = "first";
    }

    this.onDiffUpdated();
  }

  /** Bring a line of the new version into view. */
  scrollToLine(line: number): void {
    this.reveal = line;
    this.onDiffUpdated();
  }

  /** Put the keyboard in the diff. */
  focus(): void {
    this.editor.getModifiedEditor().focus();
  }

  dispose(): void {
    this.editor.dispose();
    this.original.dispose();
    this.modified.dispose();
  }

  private onDiffUpdated(): void {
    const changes = this.editor.getLineChanges();
    if (changes === null) {
      // Monaco has not worked out the differences yet; it says when it has.
      return;
    }

    this.summary.textContent = changeSummary(changes.length);
    const reveal = this.reveal;
    this.reveal = null;
    if (reveal === "first") {
      const first = changes[0];
      if (first !== undefined) {
        this.editor.getModifiedEditor().revealLineInCenter(Math.max(1, first.modifiedStartLineNumber));
      }
    } else if (reveal !== null) {
      this.editor.getModifiedEditor().revealLineInCenter(reveal, monaco.editor.ScrollType.Smooth);
      this.editor.getModifiedEditor().setPosition({ lineNumber: reveal, column: 1 });
    }
  }

  private step(target: "next" | "previous"): void {
    this.editor.goToDiff(target);
    this.focus();
  }

  private setInline(inline: boolean): void {
    this.inline = inline;
    this.editor.updateOptions({ renderSideBySide: !inline });
    this.drawToggles();
  }

  private setCollapse(collapse: boolean): void {
    this.collapse = collapse;
    localStorage.setItem(COLLAPSE_KEY, String(collapse));
    this.editor.updateOptions({ hideUnchangedRegions: { enabled: collapse } });
    this.drawToggles();
  }

  private drawToggles(): void {
    const label = (button: HTMLButtonElement, text: string, pressed: boolean): void => {
      const span = button.querySelector(".hb-button-label");
      if (span !== null) {
        span.textContent = text;
      }

      button.setAttribute("aria-pressed", String(pressed));
    };
    label(this.layoutButton, t("Inline"), this.inline);
    label(this.collapseButton, t("Hide unchanged"), this.collapse);
  }
}
