# ADR-0027: A second frontend — a backend server, one web client, and a Tauri shell

Date: 2026-12-17  
Status: Proposed; its choice of Tauri as the shell is replaced by ADR-0028

## Context

Humbug has one frontend, the Qt desktop application (ADR-0005). A second frontend is planned to sit
beside it, and it has to reach more places than the desktop does: Windows, macOS and Linux, a web
browser, Android and iOS.

Humbug's backend needs a real operating system. A terminal needs a pseudo-terminal and a child
process, the AI tools read and write the mindspace on disk, the change watcher walks the file tree,
and git runs as a subprocess. A browser offers none of that. iOS does not allow an application to
start child processes, and Android makes it impractical. The backend therefore cannot run inside
the frontend on two of the six targets, whichever toolkit draws the interface.

ADR-0026 made this possible to work around. Every context's model is created by the backend, runs
with no view attached, and is reached by a frontend through a view interface it attaches and
detaches. A frontend that lives in another process, or on another device, is one more view.

ADR-0004 limits runtime dependencies to three third-party packages, and ADR-0005 rejected Electron
because a bundled browser runtime is bloated. A frontend that reaches mobile and the web cannot be
built from the standard library and Qt alone, so this decision has to say which further
dependencies it accepts and where they are confined.

## Decision

**The backend runs as a server, separate from any interface.** `python -m ui` opens a mindspace
through `MindspaceSession`, registers the AI tools and the model factories, and serves clients over
HTTP and WebSocket. It is the same backend the Qt desktop uses, and it decides everything a client
shows: a client renders the state the server sends and asks the server to act. It runs on the
user's own machine, or a machine they control, so the data stays where ADR-0003 puts it; Humbug
operates no service of its own. The server uses only the Python standard library, with its
WebSocket support written in-house as the HTTP client was.

**There is one client, written with web technology.** The client is HTML, CSS and TypeScript, and
the same code serves every target. It is the view a context's model attaches: the protocol carries
each context type's view interface from ADR-0026, so a remote view and a Qt view are interchangeable
from the backend's side.

**Tauri is the shell for desktop and mobile.** Tauri 2 packages the client for Windows, macOS,
Linux, Android and iOS using the platform's own web view rather than a bundled browser. On the
desktop, `python -m ui` is the one command that runs it: it starts the backend server and opens the
Tauri window on it, and closing the window ends the backend. A packaged desktop application bundles
the backend with the window in the same way, so it is self-contained and local. On Android and iOS, the application
connects to a backend running elsewhere. On the web there is no shell: the backend serves the client
to a browser. Tauri's native side, written in Rust, only manages windows and
handing the client its connection details. No Humbug behaviour is written in Rust, or there would
be a second backend.

**Every connection is authenticated from the first version.** A client that reaches the backend can
drive its terminals and its AI tools, so no unauthenticated connection is accepted, even from the
same machine. The server listens only on the loopback interface unless the user chooses otherwise.
Accepting connections from other devices is an explicit choice, and such a connection must be
encrypted as well as authenticated. The mechanism for pairing a device is a later decision.

**The client's and shell's dependencies are allowed, but confined.** This refines ADR-0004.
Humbug's Python runtime dependencies are unchanged. The client and the shell may use what they
cannot do without: Tauri itself, and components the client would otherwise have to write from
scratch, such as a terminal emulator and a code editor. Each is declared, pinned and recorded in a
committed lock file. The client and the shell live in their own top-level directory, outside
`src/`, so no Python module can depend on them and the dependency checker's rules stand.

**The Qt desktop stays.** It is not replaced, and ADR-0005 still governs it. Both frontends are
built on the same backend, and a change to that backend reaches both.

**The desktop comes first.** The first release of the new frontend is the Tauri application on
Windows, macOS and Linux, with the backend running beside it on the same machine. The web and the mobile applications
follow, and with them the ability to accept connections from other devices. Until then the backend
only ever listens on the loopback interface, so the encryption and pairing that remote connections
need are built with the targets that need them. Within the desktop work, the server and the client
are made to work together before the Tauri shell is added, so a fault in the protocol and a fault in
the shell are found separately.

## Alternatives considered

- **Qt for every target, with PySide6 and QML.** This adds no dependency. It was rejected because
  Qt for Python cannot target a web browser, and does not support iOS.

- **Flet (Python on Flutter).** Flet reaches all six targets from Python. It was rejected because it
  has no terminal emulator or code editor, which the full tab set needs, and because on iOS its
  Python would still be unable to run a terminal, so the backend would have to be remote anyway.

- **A native Flutter client talking to the backend server.** This works on every target. It was
  rejected because it adds Dart as a second client language, for no gain over a web client that a
  browser can also run.

- **Electron for the desktop.** Electron renders identically on every desktop, because it ships its
  own Chromium, and needs no Rust. It was rejected because it has no mobile support, so Android and
  iOS would need a second shell such as Capacitor; because each application bundles Chromium and
  Node, which is the bloat ADR-0005 rejected; and because Chromium's security releases force
  frequent Electron upgrades, the churn ADR-0004 exists to avoid.

- **A text user interface.** This was rejected for the reason ADR-0005 gives, and because it does
  not reach the web or mobile at all.

- **Running the backend inside the client.** Python can be compiled to WebAssembly or embedded in a
  mobile application. It was rejected because neither a browser nor iOS lets it start the processes
  terminals and git need, so the result would be a frontend that cannot do what the desktop does.

- **Writing the client's terminal emulator and code editor in-house.** This would keep the client
  free of third-party components, as ADR-0004 prefers. It was rejected for the first version because
  each is a project on the scale of the client itself; it can be revisited once the client works.

## Consequences

### Positive

- One client reaches six targets, and one backend serves it and the Qt desktop alike.

- The backend stays in Python and stays free of new runtime dependencies.

- A phone or a browser can work on a mindspace that lives on the user's own machine, without the
  data leaving machines the user controls.

- Tauri applications use the system web view, so they stay small, which is the cost ADR-0005 would
  not accept from Electron.

- The protocol is a second, independent consumer of the view interfaces from ADR-0026, which tests
  that the backend really does not depend on Qt.

### Negative

- Humbug gains new toolchains to build with: Rust for Tauri, Node for the client, Xcode for macOS
  and iOS, and the Android SDK and NDK for Android.

- Tauri's Rust dependencies, and the client's, form a large supply chain of the kind ADR-0004 was
  written to avoid. Confining them to the client and the shell limits where they reach, but not how
  much has to be trusted and kept current.

- The system web view differs between platforms, WebKitGTK on Linux especially, so the client has
  to be tested on each one rather than once.

- Tauri's mobile support is younger than its desktop support, and is likely to need more
  platform-specific work.

- On Android and iOS the application is only useful with a backend to connect to, so it depends on
  a machine the user keeps running and can reach.

- A backend that accepts connections is an attack surface the Qt desktop never had. Authentication,
  encryption for remote connections and device pairing have to be built and kept correct.

- Every view interface now has to be expressed in a protocol as well as in Python, and the two kept
  in step.

- Two frontends have to be kept working, and a backend change has to be checked against both.
