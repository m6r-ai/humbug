# ADR-0028: Electron as the desktop shell for the second frontend

Date: 2026-12-20  
Status: Proposed

## Context

ADR-0027 chose Tauri as the shell for the second frontend because one shell would reach Windows,
macOS, Linux, Android and iOS, using each platform's own web view. It rejected Electron because
Electron has no mobile support, bundles Chromium and Node, and has to be upgraded as often as
Chromium is patched.

The scope has since narrowed. The second frontend is to be a polished desktop application for
Windows, macOS and Linux; the web and mobile targets are no longer planned. With mobile out of
scope, the main reason for Tauri no longer applies, and its cost becomes the deciding one: the page
runs in a different engine on each platform (WebKit on macOS, WebKitGTK on Linux, WebView2 on
Windows), so it has to be tested and fixed three times, and WebKitGTK in particular lags the other
two. Tauri also adds Rust and its crates as a second toolchain and supply chain for one small
program.

ADR-0027's structure is unaffected: the backend is a server, the client is one web page, and the
shell decides nothing.

## Decision

**Electron is the desktop shell.** The page is unchanged. The shell is a small Electron main process
written in TypeScript, with the same responsibilities Tauri's had and no others: it opens the
window, hands the page the backend's address, builds the menu bar from the page's own definition,
and turns closing the window or quitting into a request to the page. No Humbug behaviour is written
in the shell.

**The page has no more power under Electron than it had under Tauri.** It runs isolated and
sandboxed, without Node, served from the build under the shell's own scheme with a content security
policy that admits only the backend on the loopback interface. It cannot navigate, open windows or
be granted permissions. Its preload script gives it the backend's address and nothing else.

**`python -m ui` still runs it.** The application is packaged for the machine it is built on, and
`python -m ui` starts the backend and opens the packaged window on it, as before.

ADR-0027's decision that Tauri is the shell for desktop and mobile is replaced by this one. Its
other decisions stand.

## Alternatives considered

- **Keep Tauri.** Smaller applications, and a route to mobile kept open. Rejected because mobile is
  out of scope, and three web engines cost more in testing and fixes than a single one.

- **Tauri on Windows and macOS, with a bundled engine on Linux.** Rejected because it would mean two
  shells to maintain, and the engine differences between WebKit and WebView2 would remain.

- **The Qt desktop alone.** Rejected for the reason ADR-0027 gives: the second frontend exists to
  share one client across platforms and to keep the interface free of Qt.

## Consequences

### Positive

- One rendering engine on every desktop, so the page is tested once, and what works on one
  platform works on the others.

- Rust and its crates leave the project; the client and the shell are TypeScript throughout, built
  with one toolchain.

- Electron's packaging, signing and update tooling for the three desktops is mature and widely used.

### Negative

- Each application bundles Chromium and Node, about 250 MB on disk, against a few megabytes for
  Tauri. This is the cost ADR-0005 declined for the Qt desktop.

- Chromium's security releases mean Electron has to be upgraded often, the churn ADR-0004 exists
  to avoid. Every upgrade is a pinned change to the lock file.

- There is no path to Android or iOS from this shell. If mobile returns to scope, it will need a
  second shell or a new decision.

- A sandboxed, isolated page is Electron's to configure rather than its default for every setting,
  so the shell's window settings are security-relevant and must not be loosened.
