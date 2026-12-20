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
| Build | Vite for the page, `tsc` for the shell, `@electron/packager` for the app | |
| Tests | Node's built-in test runner; Playwright driving the built Electron window for end-to-end tests | |

Every npm package is a development dependency, pinned in `package-lock.json`.  The page ships no
third-party code.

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
  policy that allows scripts and styles only from the build and connections only to the loopback
  interface.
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

## Known limitations

- The editor is a text area coloured by the server; it has no code folding, minimap or multiple
  cursors.
- A long conversation is drawn whole rather than virtualised.
- The sidebar's width and whether it is hidden are kept in the window's own storage; the columns'
  widths are not kept between sessions.
- Startup and rendering times have not yet been measured systematically.
- The window has been checked on macOS; Windows and Linux builds are produced by the same commands
  but have not yet been exercised.
- Features the backend does not offer to any front end are not in the window.
