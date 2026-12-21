import * as monaco from "monaco-editor/editor/editor.api";
import EditorWorker from "monaco-editor/editor/editor.worker?worker";

// The editing features the window offers.  Monaco's languages and their
// services are left out: Humbug colours the text on the server.
import "monaco-editor/editor/browser/coreCommands";
import "monaco-editor/editor/browser/widget/codeEditor/codeEditorWidget";
import "monaco-editor/editor/contrib/bracketMatching/browser/bracketMatching";
import "monaco-editor/editor/contrib/caretOperations/browser/caretOperations";
import "monaco-editor/editor/contrib/caretOperations/browser/transpose";
import "monaco-editor/editor/contrib/clipboard/browser/clipboard";
import "monaco-editor/editor/contrib/contextmenu/browser/contextmenu";
import "monaco-editor/editor/contrib/cursorUndo/browser/cursorUndo";
import "monaco-editor/editor/contrib/folding/browser/folding";
import "monaco-editor/editor/contrib/fontZoom/browser/fontZoom";
import "monaco-editor/editor/contrib/indentation/browser/indentation";
import "monaco-editor/editor/contrib/lineSelection/browser/lineSelection";
import "monaco-editor/editor/contrib/linesOperations/browser/linesOperations";
import "monaco-editor/editor/contrib/longLinesHelper/browser/longLinesHelper";
import "monaco-editor/editor/contrib/multicursor/browser/multicursor";
import "monaco-editor/editor/contrib/readOnlyMessage/browser/contribution";
import "monaco-editor/editor/contrib/semanticTokens/browser/documentSemanticTokens";
import "monaco-editor/editor/contrib/smartSelect/browser/smartSelect";
import "monaco-editor/editor/contrib/stickyScroll/browser/stickyScrollContribution";
import "monaco-editor/editor/contrib/toggleTabFocusMode/browser/toggleTabFocusMode";
import "monaco-editor/editor/contrib/unicodeHighlighter/browser/unicodeHighlighter";
import "monaco-editor/editor/contrib/wordHighlighter/browser/wordHighlighter";
import "monaco-editor/editor/contrib/wordOperations/browser/wordOperations";
import "monaco-editor/editor/contrib/wordPartOperations/browser/wordPartOperations";
import "monaco-editor/features/find/register";
import "monaco-editor/editor/standalone/browser/quickAccess/standaloneGotoLineQuickAccess";
import "monaco-editor/features/codicon/register";
import "monaco-editor/editor/browser/widget/diffEditor/diffEditor.contribution";

import { semanticTokens } from "./highlight.ts";
import type { CodeSpan } from "./protocol.ts";

export { monaco };

/** The language every editor's model has: its colours are Humbug's, given as semantic tokens. */
export const HUMBUG_LANGUAGE = "humbug";

/** How many styles Humbug's highlighter colours in; each has a `--syntax-N` colour. */
const STYLES = 22;
const STYLE_NAMES = Array.from({ length: STYLES }, (_, style) => `syntax${style}`);

self.MonacoEnvironment = { getWorker: () => new EditorWorker() };

const colours = new WeakMap<monaco.editor.ITextModel, () => CodeSpan[][]>();
const coloursChanged = new monaco.Emitter<void>();

monaco.languages.register({ id: HUMBUG_LANGUAGE });
monaco.languages.registerDocumentSemanticTokensProvider(HUMBUG_LANGUAGE, {
  onDidChange: coloursChanged.event,
  getLegend: () => ({ tokenTypes: STYLE_NAMES, tokenModifiers: [] }),
  provideDocumentSemanticTokens: (model) => {
    const held = colours.get(model);
    return { data: held === undefined ? new Uint32Array() : semanticTokens(model.getLinesContent(), held()) };
  },
  releaseDocumentSemanticTokens: () => undefined,
});

/**
 * Colour a model with the colours an editor holds, as Humbug sent them.
 */
export function colourModel(model: monaco.editor.ITextModel, held: () => CodeSpan[][]): void {
  colours.set(model, held);
}

/**
 * Draw every editor's colours again, after Humbug has sent some.
 */
export function coloursHaveChanged(): void {
  coloursChanged.fire();
}

/**
 * Return a colour token as Monaco reads one, `#rrggbb`, whatever form of CSS colour the token is written in.
 */
function hex(name: string): string {
  const probe = document.createElement("span");
  probe.style.color = `var(${name})`;
  document.body.append(probe);
  const rgb = getComputedStyle(probe).color.match(/[\d.]+/g) ?? ["0", "0", "0"];
  probe.remove();
  return `#${rgb
    .slice(0, 3)
    .map((part) => Math.round(Number(part)).toString(16).padStart(2, "0"))
    .join("")}`;
}

/** The font the editors draw in: its size in pixels, the height of a line, and whether code has ligatures. */
let editorFont = { fontSize: 13, lineHeight: 20, fontLigatures: true };

/** Return the font options an editor is made with, as the user's settings give them. */
export function editorFontOptions(): { fontSize: number; lineHeight: number; fontLigatures: boolean } {
  return { ...editorFont };
}

/** Draw every editor, and those made later, in the font size and with the ligatures the user's settings give. */
export function setEditorFont(size: number, ligatures: boolean): void {
  editorFont = { fontSize: size, lineHeight: Math.round(size * 1.54), fontLigatures: ligatures };
  for (const editor of monaco.editor.getEditors()) {
    editor.updateOptions(editorFont);
  }
}

/**
 * Make Monaco's theme from the design system's tokens for the theme shown now, and use it.
 *
 * Called whenever the window's theme changes, so the editor is drawn in the
 * same colours as the rest of the window.
 */
export function applyEditorTheme(light: boolean): void {
  const name = light ? "humbug-light" : "humbug-dark";
  monaco.editor.defineTheme(name, {
    base: light ? "vs" : "vs-dark",
    inherit: true,
    rules: STYLE_NAMES.map((style, index) => ({ token: style, foreground: hex(`--syntax-${index}`).slice(1) })),
    colors: {
      "editor.background": hex("--hb-bg-canvas"),
      "editor.foreground": hex("--hb-text"),
      "editorLineNumber.foreground": hex("--hb-text-subtle"),
      "editorLineNumber.activeForeground": hex("--hb-text"),
      "editor.selectionBackground": hex("--hb-bg-selected"),
      "editor.lineHighlightBackground": `${hex("--hb-bg-surface")}`,
      "editor.findMatchBackground": hex("--hb-found-current"),
      "editor.findMatchHighlightBackground": hex("--hb-found"),
      "editorCursor.foreground": hex("--hb-brand"),
      "editorWidget.background": hex("--hb-bg-overlay"),
      "editorWidget.border": hex("--hb-border-strong"),
      "input.background": hex("--hb-bg-input"),
      "input.border": hex("--hb-border-input"),
      focusBorder: hex("--hb-focus-ring"),
      "diffEditor.insertedLineBackground": `${hex("--hb-success")}1f`,
      "diffEditor.insertedTextBackground": `${hex("--hb-success")}40`,
      "diffEditor.removedLineBackground": `${hex("--hb-danger")}1f`,
      "diffEditor.removedTextBackground": `${hex("--hb-danger")}40`,
      "diffEditor.diagonalFill": `${hex("--hb-border-strong")}60`,
      "diffEditor.unchangedRegionBackground": hex("--hb-bg-sunken"),
      "diffEditorGutter.insertedLineBackground": `${hex("--hb-success")}30`,
      "diffEditorGutter.removedLineBackground": `${hex("--hb-danger")}30`,
      "scrollbarSlider.background": `${hex("--hb-border-strong")}80`,
      "scrollbarSlider.hoverBackground": `${hex("--hb-text-subtle")}80`,
    },
  });
  monaco.editor.setTheme(name);

  // A new theme drops the colours drawn in the old one, so every editor's are asked for again.
  coloursHaveChanged();
}
