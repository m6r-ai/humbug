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
- **Either direction.**  Arabic mirrors the window, so a component places things by the start and
  end of the line (`margin-inline-start`, `inset-inline-end`, `text-align: start`), never by left
  and right, and an arrow that points along the line is mirrored.  Code, terminals and paths stay
  left to right.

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
| Brand | `--hb-brand`, `--hb-brand-gradient`, `--hb-brand-soft`, `--hb-brand-border` | Violet, and the cyan-to-magenta gradient of Humbug's icon; the soft and border tints are mixed from the brand, so they follow the theme |
| Surfaces | `--hb-bg-canvas`, `-sunken`, `-surface`, `-raised`, `-overlay`, `-chrome`, `-rail`, `-hover`, `-pressed`, `-selected`, `-input`, `-user-message`, `-sidebar`, `-tabbar`, `-code` | From darkest to lightest in the dark theme: canvas is the editor's background, overlay a menu's |
| Lines | `--hb-border`, `--hb-border-strong`, `--hb-border-input` | |
| Text | `--hb-text`, `-strong`, `-muted`, `-subtle`, `-heading`, `-link`, `-on-accent`, `-ephemeral` | Headings are warm in the dark theme and blue in the light one, as in Qt |
| Intent | `--hb-accent(-hover/-pressed)`, `--hb-danger(-hover/-text/-soft/-border)`, `--hb-success`, `--hb-warning`, `--hb-ai` | The accent is Qt's blue, for the main action; the brand marks where Humbug and its AI are |
| Measure | `--hb-measure` | The widest a column of text runs: a conversation, a preview |
| Find | `--hb-found`, `--hb-found-current` | |
| Elevation | `--hb-shadow-1/2/3`, `--hb-scrim` | |

The older names the window's first styles used (`--background`, `--surface`, `--text` and the rest)
are kept as aliases of the tokens while those styles move over; new code uses the `--hb-` names.
The syntax colours (`--syntax-0` … `--syntax-21`) stay in `style.css`, since they follow Humbug's
highlighter's styles rather than the design system's roles.  A diff's added and removed lines are
tints of `--hb-success` and `--hb-danger`, given to Monaco's theme in `src/monaco.ts`.

## Themes

There are two themes, dark and light, plus "system", which follows the operating system.  The
user's theme is a user setting the server sends with the layout; `theme.ts` resolves "system" and
the page sets `data-theme` on the root element.  A theme is a block of surface, text and intent
tokens in `tokens.css`; adding one means adding a block and a value of the setting, and no component
changes.

The Qt desktop's other themes (colour-blind, Ocean Light and a custom theme) are colours for its
palette roles.  `palette.ts` maps each token to the role it is coloured from (`TOKEN_ROLES`), and
the page sets the resolved colours on the root element as inline custom properties, over the dark
or light block the theme is lightest or darkest like.  So a component still names only tokens.
Some tokens are defined from others in a block of their own (`--hb-bg-tab-active`, `--hb-vcs-*`,
`--hb-switch-on`), so a palette that colours the role they come from colours them too.  The font
size scales the `--hb-text-*` tokens, and `--hb-code-ligatures` turns code ligatures on or off.

## Components

Components live in `client/src/ui/` and are plain functions or classes that build DOM with
`textContent`, never from HTML strings.

| Component | Where | Behaviour |
| --- | --- | --- |
| Icon | `ui/icons.ts` | Line icons on a 16-unit grid, drawn in the text colour, hidden from screen readers |
| Button | `ui/button.ts` | `primary`, `secondary`, `ghost` and `danger`, in two sizes; an icon-only button carries its label for screen readers and as a tooltip, with its shortcut |
| Dialog | `ui/dialog.ts`, used by `confirm.ts` | Native modal `<dialog>`: the rest of the window is inert, Escape cancels, focus returns to where it was; the main choice is on the right and first for the keyboard; a choice that deletes, discards or stops is drawn as danger |
| Modal | `ui/modal.ts`, used by Settings, a conversation's settings and About | A native modal `<dialog>` holding a pane rather than a question: a titled header with a close button, a body that scrolls, and an optional footer of actions; Escape closes it and focus returns to where it was |
| Switch, select, badge | `components.css` (`hb-switch`, `hb-select`, `hb-badge`) | A switch is a checkbox with the `switch` role, drawn as a track and knob; a select and a number field share the fields' look; a badge is a small rounded label, green when it reports something done |
| Logo | `ui/logo.ts` | Humbug's icon from the build, decorative, for the empty column, the picker and About |
| Menu | `menu.ts` | Context menu with roving focus: arrow keys, Home and End, first-letter search; opens below the focused element when opened from the keyboard; Escape and Tab close it and give the keyboard back |
| Notifications | `ui/notifications.ts` | Toasts in the bottom right: info, success, warning, error; errors last longest and are announced at once; none closes under the pointer; a repeated message renews rather than stacks; at most four at a time |
| Sash | `ui/sash.ts` | Resizes what is either side of it: pointer capture while dragging, arrow keys as a `separator`, double click to reset |
| Activity rail | `main.ts` (`rail`) | The sidebar's panels as a vertical tab list: arrow keys move, Enter shows, choosing the shown panel again hides the sidebar |
| Status bar | `workbench/status-bar.ts` | The open mindspace, and the focused tab's kind, place and state |
| Code editor | `editor.ts`, `monaco.ts` | Monaco, themed from the tokens when the theme changes: canvas background, brand cursor, the find colours, and Humbug's syntax colours for its semantic tokens |

## Patterns

How the panes use the tokens and components, so a new pane looks like the others.

- **Rows.** A sidebar row is 26px, inset from the sidebar's edges, rounded, with a chevron for a
  folder and a kind icon before its name; folders' icons are in the brand colour.  Group headings
  are small capitals in the subtle text colour.
- **Tabs.** Each tab shows its kind's icon; the shown tab takes the canvas colour and a line along
  its top, in the brand's gradient while its column has the keyboard focus.  The close button is
  an icon-only ghost button, shown on hover and on the shown tab.
- **Conversations.** Each message has a round avatar for who wrote it: the gradient for the AI,
  the brand tint for the user, quiet grey for everything else.  The AI's text runs on the canvas;
  the user's sits in a brand-tinted card.  Reasoning is quieter and set off by a rule; tool calls
  and their results are folded pills until opened; an error is a danger-tinted card.  A response
  still arriving pulses beside its author.  The prompt, the model, Settings, Stop and Send are one
  rounded box that takes the brand's ring while the prompt has focus, and the prompt grows with
  what is written.
- **Markdown.** Headings in the theme's heading colour, code blocks with their language in a strip
  along their top, tables with a shaded header and rounded border, quotations in a brand-tinted
  block.  The same styles serve conversations and previews.
- **Fields.** Every text field and choice outside Monaco shares one look: the strong border, the
  input background, and the brand's ring on focus.
- **Overlays.** The find bar floats over the top right of its tab; the Quick Switcher, menus and
  dialogs are raised with the larger shadows and come in with a short movement.
- **Empty states.** An empty column shows Humbug's logo and name, and the commands that open
  something, with their shortcuts, each a button.
- **Settings.** A page list on the left in two groups, all mindspaces and this mindspace, and each
  page a title, a sentence on what it is for, and rows of a label, a description and a control.
  Apply is enabled only once something has changed.  A smaller form, such as a conversation's
  settings, groups its rows under section headings (`settings-section`) and shows values it does
  not edit as text (`settings-value`).  An action that reports back, such as testing a backend's
  connection, shows its state under its row (`settings-action-status`, working, success or error).
- **Reports.** The Mindspace Log and Token Usage are modals with a refresh and, for the usage, a
  total, stat cards and a bar per model; an action that cannot be undone confirms inline.
- **Menus.** Items can be split into groups by a separator (`hb-menu-separator`).
- **Tabs.** Tabs are flat and sit side by side in a row, each parted from the next by a line.  The
  shown tab takes the content's colour and covers the row's lower edge, with a line along its top,
  in the brand's gradient in the column being worked in.  When the tabs do not all fit, arrows at
  either end of the row scroll it, and the one that can go no further is dimmed; the mouse wheel
  scrolls it too.  An editor's tab carries its file's icon; two tabs of the same name add the end
  of their folders' paths, quietly.  A tab with unsaved changes has a dot where its close button
  is, which becomes the button under the pointer.  A tab that opening another file will replace is
  in italics.
- **File icons.** A language's file carries its language's icon.  A document, data file, picture,
  sound or archive is a page in the theme's colours with a band across it in its kind's colour,
  labelled with its kind (PDF, DOC, XLS, PPT, MD, CSV and so on), so kinds are told apart by colour
  as much as by label.  Icons never shrink: when the sidebar is narrowed, names are shortened instead.
- **Tab overview and carousel.** Over the columns, which are dimmed and blurred: a header naming
  the open tabs with a switch between the two, and the tabs as cards, each a header with its icon,
  name and close button, its picture or a large faint icon, and where its file is.  The card the
  keyboard is on is ringed in the brand's colour; the focused tab's has the brand's line along its
  top.  The overview is a grid; the carousel turns the cards past in perspective, the one in front
  centred, with dots below for where it is.
- **The title bar.** Navigation on the left, a search box in the centre with the conversations at
  work joined to its right edge (a pulsing brand dot while responding, a still warning dot while
  one waits for the user), and the conversation button on the right.  Its height is
  `--hb-titlebar-height`; on a Mac it starts after `--hb-titlebar-inset`, the room the window's
  own buttons take.  Its controls act on an open mindspace, so over the mindspace picker, and while
  the window connects, the bar is empty.
- **The file tree.** The mindspace is the first row, in small capitals.  The row the keyboard is on
  is shaded; the focused tab's file takes the brand tint and a gradient bar on its left.
- **Dragging.** What is being dragged fades to half; where it would go is marked in the brand's
  colour: a folder row tinted and ringed, a line at the edge of the tab a tab would go beside, a
  column ringed faintly, and a dashed brand border on a prompt a file would be attached to.  Files
  dragged in from the system mark the folder they would be copied into the same way, or the whole
  file list for the mindspace itself.  A
  closed folder held under a drag opens.
- **Attachments.** A file attached to a prompt is a small bordered chip of its icon, name and size,
  with a button to take it off, in a row above the prompt; a sent prompt lists its files the same
  way, under its text.  The paperclip sits beside the model's Settings.
- **Prompt markers.** A narrow rail along the conversation's inline end, parted by a line, with a
  short pill for each prompt where it falls in the conversation; the prompt being read is larger
  and in the brand's colour, and each pill names its prompt as a tooltip.  Clicking one glides to
  its prompt, unless the system asks for reduced motion.
- **Message actions.** A message's toolbar and a code block's Copy are icon-only ghost buttons, shown
  while the pointer is over the message or block, or the keyboard is on them.  A prompt's toolbar
  holds Copy, Edit and Fork, a reply's Copy and Ask Again, reasoning's Copy, and each ends with a
  More button; More and right-clicking the message open the same menu of everything that can be done
  with it (`messageActions`), with Copy Selection first when text in it is selected, and Delete From
  Here set apart last.  Copy gives the Markdown a message was written in, and Copy as Plain Text its
  text.  Editing a prompt marks it with the brand's ring, fades what sending would replace, and puts
  a bar above the input saying so, with Cancel; Escape cancels too.  Jump to latest is a
  raised, rounded button over the foot of the conversation, shown only away from its end.
- **Breadcrumbs.** Above a file's tab, a thin row on the tab's colour: the mindspace, each folder
  and the file, parted by chevrons; the file carries its icon and the strongest text colour.
- **Status bar.** The mindspace, then the git branch and its count of changes, on the left; the
  focused tab's state, its conversation's model and what it holds on the right.  An item that does
  something is a quiet button that shades under the pointer.
- **Searching a long list.** The keyboard shortcuts sheet and the settings dialog have a search box
  at their head that narrows what is shown as it is typed; in Settings every page is searched at
  once, and pages with nothing found are faded in the list.
- **Focus mode.** Leaves only the columns of tabs, and on a Mac the title bar's own empty frame.
- **Tour.** A scrim over the window with the step's part cut out of it and ringed in the brand
  colour, and a raised card beside it (below, above, after or before, whichever has room) with the
  step count, title, text, Skip Tour, Back and Next.  The spotlight and the card glide between
  steps.  Arrow keys step, Escape skips, and the keyboard stays on the card.
- **Notifications.** Only while the window is not in use, and only for what needs the user: a reply
  finished, or a tool call waiting for approval.  The notification's title is the conversation's.

`npm run screenshots` saves every main screen in both themes (`client/e2e/screenshot.ts`), and is
how a change to the design is checked by eye.

## Accessibility

- Keyboard focus is drawn with a 2px ring in the brand colour (`:focus-visible`), never for a
  pointer click.
- Dialogs are labelled by their title and described by their message; menus, the rail and the
  panels use the ARIA roles their behaviour matches (`menu`, `tablist`, `tabpanel`, `separator`).
- Notifications are announced by screen readers: an error at once (`alert`), anything else
  politely (`status`).
- Motion is removed when the system asks for reduced motion.
- A scroll the user asks for (jumping to the latest message, stepping between messages, a prompt
  marker, a find match, a link to a heading, a search result, revealing a file) glides there
  (`src/motion.ts`), and is instant under reduced motion.  The user scrolling or pressing in the view
  stops a glide where it is.  Restoring a view's place, and following a terminal's or a streaming
  reply's output, stay instant.
- A tab newly shown in a column, and a sidebar panel chosen from the rail, fade in as they rise a
  little (`playEntrance` and `.hb-enter`, over `--hb-duration-normal`), and the mark of the shown tab
  or panel grows in.  A redraw that leaves the same tab shown plays nothing.
- Both themes keep body text above a 4.5:1 contrast ratio against their canvas.

## Adding to the design system

1. Use an existing token.  If none fits, add a semantic one to both themes in `tokens.css`, named
   for what it is for, not for its value.
2. Put a reusable component in `client/src/ui/`, with its styles in `styles/components.css`, and
   give it keyboard behaviour and ARIA roles from the start.
3. Check it in both themes with `npm run screenshots`, and cover its behaviour in the end-to-end
   tests.
