# The Humbug window's design system

This is the design system of the window `python -m ui` opens (`client/`).  It is Humbug's own:
its colours come from the Qt desktop's palette roles (`src/desktop/palette.py`, read only), so the
two front ends look like one product, and nothing in it is taken from another editor.

## Principles

- **Content first.**  The chrome is quiet: low-contrast surfaces, muted labels and thin borders,
  so a conversation or a file is the brightest thing in the window.
- **One accent at a time.**  The brand violet marks where the user is (the shown panel, the active
  tab, the focus ring, a sash being dragged).  Blue is kept for the main action in a dialog, red for
  one that destroys something.
- **Every state visible from the keyboard.**  Anything that can be clicked can be reached and
  used from the keyboard, and keyboard focus is always drawn.
- **Tokens, never values.**  A component uses the semantic tokens below and no colour, size or
  duration of its own, so a theme is a change of tokens and nothing else.

## Tokens

The tokens are CSS custom properties in `client/src/styles/tokens.css`, all prefixed `--hb-`.

| Group | Tokens | Notes |
| --- | --- | --- |
| Typography | `--hb-font-ui`, `--hb-font-code`, `--hb-text-xs` … `--hb-text-2xl`, `--hb-leading-*`, `--hb-weight-*` | Noto Sans and JetBrains Mono where installed, as the Qt desktop uses, then each system's own faces |
| Spacing | `--hb-space-0` (2px) … `--hb-space-8` (32px) | A 4px grid, with 2px and 6px for dense controls |
| Shape | `--hb-radius-sm/md/lg/full`, `--hb-border-width` | |
| Sizes | `--hb-control-sm/md/lg`, `--hb-rail-width`, `--hb-tab-height`, `--hb-status-height`, `--hb-sash-size`, `--hb-row-height` | |
| Motion | `--hb-duration-fast/normal`, `--hb-ease` | Both durations become 0 when the system asks for reduced motion |
| Layers | `--hb-z-sash`, `-overlay`, `-menu`, `-dialog`, `-toast`, `-tooltip` | |
| Brand | `--hb-brand`, `--hb-brand-gradient` | Violet, and the cyan-to-magenta gradient of Humbug's icon |
| Surfaces | `--hb-bg-canvas`, `-sunken`, `-surface`, `-raised`, `-overlay`, `-chrome`, `-rail`, `-hover`, `-pressed`, `-selected`, `-input`, `-user-message` | From darkest to lightest in the dark theme: canvas is the editor's background, overlay a menu's |
| Lines | `--hb-border`, `--hb-border-strong`, `--hb-border-input` | |
| Text | `--hb-text`, `-strong`, `-muted`, `-subtle`, `-heading`, `-link`, `-on-accent`, `-ephemeral` | Headings are warm in the dark theme and blue in the light one, as in Qt |
| Intent | `--hb-accent(-hover/-pressed)`, `--hb-danger(-hover/-text)`, `--hb-success`, `--hb-warning`, `--hb-ai` | |
| Find | `--hb-found`, `--hb-found-current` | |
| Elevation | `--hb-shadow-1/2/3`, `--hb-scrim` | |

The older names the window's first styles used (`--background`, `--surface`, `--text` and the rest)
are kept as aliases of the tokens while those styles move over; new code uses the `--hb-` names.
The syntax colours (`--syntax-0` … `--syntax-21`) and diff colours stay in `style.css`, since they
follow Humbug's highlighter's styles rather than the design system's roles.

## Themes

There are two themes, dark and light, plus "system", which follows the operating system.  The
user's theme is a user setting the server sends with the layout; `theme.ts` resolves "system" and
the page sets `data-theme` on the root element.  A theme is a block of surface, text and intent
tokens in `tokens.css`; adding one means adding a block and a value of the setting, and no component
changes.

## Components

Components live in `client/src/ui/` and are plain functions or classes that build DOM with
`textContent`, never from HTML strings.

| Component | Where | Behaviour |
| --- | --- | --- |
| Icon | `ui/icons.ts` | Line icons on a 16-unit grid, drawn in the text colour, hidden from screen readers |
| Button | `ui/button.ts` | `primary`, `secondary`, `ghost` and `danger`, in two sizes; an icon-only button carries its label for screen readers and as a tooltip, with its shortcut |
| Dialog | `ui/dialog.ts`, used by `confirm.ts` | Native modal `<dialog>`: the rest of the window is inert, Escape cancels, focus returns to where it was; the main choice is on the right and first for the keyboard; a choice that deletes, discards or stops is drawn as danger |
| Menu | `menu.ts` | Context menu with roving focus: arrow keys, Home and End, first-letter search; opens below the focused element when opened from the keyboard; Escape and Tab close it and give the keyboard back |
| Notifications | `ui/notifications.ts` | Toasts in the bottom right: info, success, warning, error; errors last longest and are announced at once; none closes under the pointer; a repeated message renews rather than stacks; at most four at a time |
| Sash | `ui/sash.ts` | Resizes what is either side of it: pointer capture while dragging, arrow keys as a `separator`, double click to reset |
| Activity rail | `main.ts` (`rail`) | The sidebar's panels as a vertical tab list: arrow keys move, Enter shows, choosing the shown panel again hides the sidebar |
| Status bar | `workbench/status-bar.ts` | The open mindspace, and the focused tab's kind, place and state |
| Code editor | `editor.ts`, `monaco.ts` | Monaco, themed from the tokens when the theme changes: canvas background, brand cursor, the find colours, and Humbug's syntax colours for its semantic tokens |

## Accessibility

- Keyboard focus is drawn with a 2px ring in the brand colour (`:focus-visible`), never for a
  pointer click.
- Dialogs are labelled by their title and described by their message; menus, the rail and the
  panels use the ARIA roles their behaviour matches (`menu`, `tablist`, `tabpanel`, `separator`).
- Notifications are announced by screen readers: an error at once (`alert`), anything else
  politely (`status`).
- Motion is removed when the system asks for reduced motion.
- Both themes keep body text above a 4.5:1 contrast ratio against their canvas.

## Adding to the design system

1. Use an existing token.  If none fits, add a semantic one to both themes in `tokens.css`, named
   for what it is for, not for its value.
2. Put a reusable component in `client/src/ui/`, with its styles in `styles/components.css`, and
   give it keyboard behaviour and ARIA roles from the start.
3. Check it in both themes with `npm run screenshots`, and cover its behaviour in the end-to-end
   tests.
