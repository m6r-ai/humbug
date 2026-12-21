# The Humbug window's architecture

`python -m ui` is Humbug's second front end (ADR-0027, ADR-0028).  The Qt desktop (`python -m
desktop`) is not changed by it and runs independently.

```text
┌───────────────────────── Electron (client/electron) ─────────────────────────┐
│ main process: one window, the menu bar, the humbug:// scheme, quitting      │
│ ┌──────────────────── page (client/src), sandboxed ───────────────────────┐ │
│ │ ui/         design-system components                                    │ │
│ │ workbench/  status bar, sizes                                           │ │
│ │ panes and panels, main.ts                                               │ │
│ └──────────────────────────────── WebSocket ──────────────────────────────┘ │
└──────────────────────────────────────┼──────────────────────────────────────┘
                                       │ ws://127.0.0.1:<port>/ws?token=…
┌──────────────────── python -m ui (src/ui) ────────────────────────────────────┐
│ UIServer: the protocol, remote views of the context models, panels' data    │
│ UIBackend → MindspaceSession, AI tools, context models (shared with Qt)     │
└───────────────────────────────────────────────────────────────────────────────┘
```

## Stack

| Layer | Choice | Why |
| --- | --- | --- |
| Shell | Electron, pinned | One Chromium on Windows, macOS and Linux, so the window looks and behaves the same everywhere |
| Language | TypeScript, `strict`, with `erasableSyntaxOnly` | Type safety; Node runs the tests directly with no compile step |
| UI | Native DOM, custom components, CSS custom properties | No framework (React, Vue, Svelte, Tailwind and the like are excluded), so nothing stands between the page and the browser |
| Code editor | Monaco, core and editing features only (ADR-0029) | Folding, multiple cursors, find and replace, minimap; coloured by Humbug's own highlighter as semantic tokens |
| Build | Vite for the page, `tsc` for the shell, `@electron/packager` for the app | |
| Tests | Node's built-in test runner; Playwright driving the built Electron window for end-to-end tests | |

Every npm package is a development dependency, pinned in `package-lock.json`.  The only
third-party code the page ships is Monaco (and the DOMPurify it uses, pinned to a patched release).

## Where the logic lives

The server decides; the window shows and asks.  Markdown is parsed, code is coloured, terminals are
emulated, files are listed and every change is made on the server, with Humbug's own code, and the
window draws the result.  That is why the window adds no Markdown, highlighting or terminal
library: each would be a second implementation that could disagree with Humbug's.

Modules with no DOM access hold the page's own logic (`protocol.ts`, `layout.ts`, `editing.ts`,
`find.ts`, `files.ts`, `commands.ts`, `workbench/sizes.ts` and the rest), so it is tested without
a browser.  The panes and panels draw.

## Building the DOM

Components build elements with `h` (`dom.ts`), which sets text only as text.  A failure that
nothing else catches is shown as an error notification rather than leaving the window silently
broken.  The page adds framework pieces (disposal, events, a service registry) when a screen
needs them, not ahead of time, following Humbug's YAGNI rule.

## Security

- The page is isolated and sandboxed, with no Node access; its preload script gives it only the
  server's address.
- It is served from the build under the window's own `humbug:` scheme, with a content security
  policy that allows scripts and workers only from the build and connections only to the loopback
  interface.  Inline styles are allowed, because the code editor writes its own style elements.
- It cannot navigate, open windows or be granted permissions.  Web links are opened by the server,
  `http` and `https` only.
- The server listens only on loopback and requires the token it generated on every connection.  The
  token travels in an environment variable, never in a process's arguments, and is never logged.
- The page never builds DOM from HTML strings, so text an AI or a file wrote cannot become markup.
  Every message from the server is checked (`protocol.ts`) before it is used.

## Building and running

```bash
cd client
npm install
npm run app:build        # packages the window into out/Humbug-<platform>-<architecture>
cd ..
python -m ui [mindspace] # opens it
```

| Command | What it does |
| --- | --- |
| `npm test` | Unit tests of the page and the shell |
| `npm run build` | Type-checks and builds the page |
| `npm run shell:build` | Builds the shell |
| `npm run e2e` | Builds both, then runs the end-to-end tests: each starts Humbug's server on a new mindspace, with a home folder of its own (`python -m tools.ui_test_server`), and drives the real window with Playwright |
| `npm run screenshots [folder]` | Saves pictures of the window in both themes, for checking the design by eye |

The end-to-end tests need the repository's `venv`.

## Performance

A conversation keeps only the messages in and near its view in the page; the rest are held by
spacers at their measured or estimated heights, and the browser's scroll anchoring keeps the
user's place as estimates become measurements.  Changes to messages are drawn once a frame, and the
view follows the end only while the user is at it.  Find searches every message, drawn or not.

Measured by `e2e/conversation.e2e.ts` on an Apple silicon Mac, with a conversation of 2,000
messages, each response a few paragraphs, a list and a code block:

| Measure | Result |
| --- | --- |
| Opening the conversation, from the double click to its last message drawn | about 310 ms |
| Messages in the page once open | 7 |
| Scrolling the whole conversation, 120 steps of most of a screen | median frame 16.7 ms (60 frames a second), worst 18 to 25 ms in most runs; one run had a single 196 ms frame |

`e2e/streaming.e2e.ts` streams responses from a stand-in model server, served to Humbug as a vLLM
backend, in pieces 15 ms apart.  It checks that the view stays at the end while the user is there,
stays where the user scrolled to while the response goes on arriving, and that Stop ends the
response and keeps what had arrived.

## Known limitations

- The diff tab marks changes as Monaco's diff algorithm finds them, which can group lines
  differently from the Qt desktop's diff of the same file.
- The editor offers no completions, hovers or go-to-definition: Humbug has no language services
  for a front end to use.
- The sidebar's width and whether it is hidden are kept in the window's own storage; the columns'
  widths are not kept between sessions.
- Selecting text across more of a conversation than is drawn (about three screens) selects only
  what is drawn.
- The window has been checked on macOS; Windows and Linux builds are produced by the same commands
  but have not yet been exercised.
- Features the backend does not offer to any front end are not in the window.
- Some of the Qt desktop's menu items are not in the window: Humbug Shell, Check for Updates, and
  the tour.
- The tab overview's and carousel's pictures of the tabs are taken by the window's shell a moment
  after a tab is drawn, so a tab that has not been shown since the window opened, or since the
  theme changed, has its icon instead.  Recent Mindspaces is a submenu the shell rebuilds whenever
  the page passes on Humbug's recent list (at each mindspace it opens, and whenever the picker asks);
  unlike the Qt desktop's, it does not disable a mindspace another instance has open.  Saved colour
  themes are chosen in the colour picker rather than the View menu, which the shell does not
  rebuild for them.
- The Mindspace Log and Token Usage open in a modal rather than a tab.  The window records token
  usage itself (`UsageRecorder`), as the Qt conversation tab does.
- The settings dialog offers the mindspace's automatic backup and update checks, so a mindspace or
  settings shared with the Qt desktop keep them; the window itself makes no backups and checks for
  no updates.
- A file is attached to a prompt as its text, read when it is attached, as in the Qt desktop: an
  image is attached as whatever text it holds, not as a picture, since the conversation's history
  keeps attachments as text.
- Deleting from a prompt, editing one, and asking again for a reply cut the conversation's
  transcript, which is under `.humbug` and so not in the change journal: the Journal panel cannot
  undo them.  The window asks first, and a fork made beforehand keeps a copy.  Share is offered only
  on a Mac, whose share menu the shell can show; elsewhere Copy and Save as Markdown do its work.
- The status bar names the git branch and counts the files with uncommitted changes, but not a
  conversation's tokens: Token Usage, in the Mindspace menu, has those.
- Undo is not offered in the Files panel; the Journal panel reverses a move, a rename, a copy
  dragged in from the system, or a deletion.  A link inside a folder copied in is copied as a link
  but not recorded, so undoing that copy leaves the link and the folder holding it.
- The window is drawn in English, French or Arabic, as the user's language says, and mirrored for
  Arabic.  Text the server writes, such as its error messages and the journal's descriptions of
  changes, stays in English, as do Monaco's own find and go-to-line widgets and the items Electron
  adds to the menu bar, which follow the system's language.  Changing the language reloads the
  window, which loses an editor's undo history.
- Colour roles the window does not draw are still edited in the colour picker, marked "Qt desktop",
  since the custom colours are shared with it.
- The context registry's `merge_column` cannot merge a column to the right, so the server merges
  the right-hand column left instead; the tabs of both columns end up together, but their order
  within the merged column can differ from the Qt desktop's.
- Desktop notifications are shown by the system and follow its settings: where Humbug's
  notifications are turned off, or the system has none, nothing is shown.
