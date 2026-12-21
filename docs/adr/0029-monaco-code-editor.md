# ADR-0029: Monaco as the second frontend's code editor

Date: 2026-12-20  
Status: Proposed

## Context

The second frontend's editor tab was a text area with Humbug's colours drawn in a layer beneath
it.  It edited text correctly, but it had none of what people expect of a code editor: folding,
multiple cursors, bracket matching, line operations, a minimap, sticky scroll, or a find and
replace that works on the editor's own undo history.  Each of those written for a text area would
be a large piece of work, and together they are a code editor.

Two things the editor must keep: Humbug colours code with its own parsers on the server, which is
what keeps the colours the same as the Qt desktop's, and the server owns the document, taking each
edit as a range against a version number.

## Decision

**The editor tab uses Monaco**, pinned as a development dependency and bundled into the page.
Only its core editor and editing features are bundled; its languages, grammars and language
services are not.

- **Colours stay Humbug's.**  The colours the server sends are given to Monaco as semantic tokens,
  through one provider for a language of Humbug's own.  Monaco keeps them in place as the user
  types and draws only what is on screen; new colours from the server are asked for again.  The
  styles' colours, and the editor's, are read from the design system's tokens when the theme
  changes.
- **The server still owns the document.**  Edits are sent as before.  A change the server makes
  is applied to Monaco as an edit, so the user's undo history survives it.
- **Find, replace and go to line in an editor are Monaco's own**, reached from the window's
  menu and shortcuts.  The window's find bar stays for the tabs that cannot be edited.

## Alternatives considered

- **Keep the text area and add features to it.**  Each feature is a piece of a code editor written
  again, and the text area's own undo history cannot be shared with changes made by code.
- **CodeMirror.**  A capable editor, but most of what is wanted comes as separate packages, each a
  dependency to pin and follow; Monaco carries them in one.

## Consequences

- The page's bundle grows to a few megabytes.  It is loaded from the packaged app on the user's
  disk, so this costs no download.
- Monaco writes style elements as it runs and has no way to be given a nonce, so the window's
  content security policy allows inline styles.  Scripts and workers are still allowed only from
  the build.  The page never builds elements from HTML, so no text from a file or an AI can
  become a style element.
- Monaco depends on DOMPurify; the window pins a patched release over the one Monaco names.
- The diff tab is Monaco's diff editor too.  The server sends the two versions a diff compares,
  rebuilt from the rows Humbug's shared diff loader gives, each coloured by Humbug's highlighter,
  and Monaco works out the differences as it draws them.  The diff loader decides whether there is
  a diff and what it compares; the window only decides how it looks.
