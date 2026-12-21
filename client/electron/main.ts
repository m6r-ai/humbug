import { fstatSync, readFileSync } from "node:fs";
import { writeFile } from "node:fs/promises";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

import { BrowserWindow, Menu, ShareMenu, app, dialog, ipcMain, nativeImage, net, protocol, session } from "electron";

import { MENU_LANGUAGES, QUIT_ID, captureArea, isPlainUrl, menuTemplate, pageFile, recentPaths, savedText, sharedText, windowFrame } from "./shell.ts";
import type { MenuGroup, MenuLanguage } from "./shell.ts";

/**
 * Return whether the window's input is a pipe, as it is when `python -m ui` starts it.
 */
function inputIsPipe(): boolean {
  try {
    const input = fstatSync(0);
    return input.isFIFO() || input.isSocket();
  } catch {
    return false;
  }
}

/** The environment variable `python -m ui` passes the backend's address in. */
const URL_VARIABLE = "HUMBUG_UI_URL";

/** The scheme the page is served under, so its modules load as they would from a web server. */
const SCHEME = "humbug";

/**
 * The page may talk only to the backend on this machine, and load only its own files and the backend's images.
 *
 * Scripts and workers come only from the build.  Styles may also be set in
 * the page, because the code editor writes its own style elements as it runs;
 * the page never builds elements from HTML, so no text from a file or an AI
 * can become a style.
 */
const CONTENT_SECURITY_POLICY =
  "default-src 'self'; script-src 'self'; worker-src 'self'; connect-src ws://127.0.0.1:*; " +
  "img-src 'self' data: http://127.0.0.1:*; style-src 'self' 'unsafe-inline'; font-src 'self'; object-src 'none'; base-uri 'none'";

/**
 * The script that asks the page to quit, which is true if the page has taken charge of quitting.
 *
 * The page asks Humbug, which confirms with the user if quitting would lose
 * work, and closes the window once it has quit.  A page that is not connected
 * to Humbug cannot, so the window is closed at once.
 */
const QUIT_SCRIPT =
  "typeof window.__humbugQuitRequested === 'function' && window.__humbugQuitRequested() === true";

const here = path.dirname(fileURLToPath(import.meta.url));
const root = app.getAppPath();
const mac = process.platform === "darwin";
let window: BrowserWindow | null = null;
let closing = false;

/**
 * Close the window without asking again: the page has said it cannot ask Humbug, or Humbug has quit.
 */
function close(): void {
  closing = true;
  if (window !== null && !window.isDestroyed()) {
    window.destroy();
  }
}

/**
 * Ask the page to quit, and close the window if it cannot.
 */
function askToQuit(): void {
  if (window === null || window.isDestroyed()) {
    close();
    return;
  }

  window.webContents.executeJavaScript(QUIT_SCRIPT).then(
    (answer: unknown) => {
      if (answer !== true) {
        close();
      }
    },
    () => close(),
  );
}

/**
 * Tell the page the user chose a command from the menu bar.
 */
function runCommand(id: string): void {
  // The id is written as a JSON string, which is also a JavaScript string literal.
  const script = `typeof window.__humbugCommand === 'function' && window.__humbugCommand(${JSON.stringify(id)})`;
  window?.webContents.executeJavaScript(script).catch(() => undefined);
}

/**
 * Serve the page's build under the window's own scheme, with the content security policy on the page itself.
 */
function servePage(): void {
  const dist = path.join(root, "dist");
  protocol.handle(SCHEME, async (request) => {
    const file = pageFile(dist, new URL(request.url).pathname);
    if (file === null) {
      return new Response("Not found", { status: 404 });
    }

    const response = await net.fetch(pathToFileURL(file).toString());
    const headers = new Headers(response.headers);
    headers.set("Content-Security-Policy", CONTENT_SECURITY_POLICY);
    return new Response(response.body, { status: response.status, headers });
  });
}

/**
 * Open the window on the page, which connects to the backend at the address it is handed.
 *
 * The page runs with no access to Node or Electron: it is isolated and
 * sandboxed, and the only thing its preload script gives it is the address.
 * It cannot navigate away, open other windows, or be granted permissions; it
 * can only load itself again, as it does to change its language.
 */
function openWindow(url: string): void {
  const opened = new BrowserWindow({
    title: "Humbug",
    width: 1280,
    height: 800,
    minWidth: 480,
    minHeight: 320,
    show: false,
    ...windowFrame(process.platform === "darwin"),
    icon: path.join(root, "icons", "128x128@2x.png"),
    webPreferences: {
      preload: path.join(here, "preload.cjs"),
      contextIsolation: true,
      nodeIntegration: false,
      sandbox: true,
      spellcheck: false,
    },
  });
  window = opened;

  ipcMain.on("humbug:url", (event) => {
    event.returnValue = event.sender === opened.webContents ? url : null;
  });
  // A picture of part of the window, for the tab overview's cards.  Only the
  // window's own page may ask, only for an area of itself, and it is given a
  // small image of what it already shows.
  // The system's folder chooser, for the mindspace picker's Browse; the page is given only the folder the user chose.
  ipcMain.handle("humbug:chooseFolder", async (event) => {
    if (event.sender !== opened.webContents) {
      return null;
    }

    const chosen = await dialog.showOpenDialog(opened, { properties: ["openDirectory", "createDirectory"] });
    return chosen.canceled ? null : (chosen.filePaths[0] ?? null);
  });
  ipcMain.handle("humbug:chooseFile", async (event) => {
    if (event.sender !== opened.webContents) {
      return null;
    }

    const chosen = await dialog.showOpenDialog(opened, { properties: ["openFile"] });
    return chosen.canceled ? null : (chosen.filePaths[0] ?? null);
  });
  // A message saved as Markdown goes where the user chooses in the system's save dialog, and nowhere else.
  ipcMain.handle("humbug:saveText", async (event, value: unknown) => {
    const saved = savedText(value);
    if (event.sender !== opened.webContents || saved === null) {
      return false;
    }

    const chosen = await dialog.showSaveDialog(opened, { defaultPath: saved.name, filters: [{ name: "Markdown", extensions: ["md"] }] });
    if (chosen.canceled || chosen.filePath === undefined) {
      return false;
    }

    await writeFile(chosen.filePath, saved.text, "utf8");
    return true;
  });
  // The system's share menu, which macOS has, for a message's text.
  ipcMain.handle("humbug:share", (event, value: unknown) => {
    const text = sharedText(value);
    if (event.sender !== opened.webContents || text === null || process.platform !== "darwin") {
      return false;
    }

    new ShareMenu({ texts: [text] }).popup({ window: opened });
    return true;
  });
  ipcMain.handle("humbug:capture", async (event, value: unknown) => {
    const area = captureArea(value);
    if (event.sender !== opened.webContents || area === null) {
      return null;
    }

    const zoom = opened.webContents.getZoomFactor();
    const image = await opened.webContents.capturePage({
      x: Math.round(area.x * zoom),
      y: Math.round(area.y * zoom),
      width: Math.round(area.width * zoom),
      height: Math.round(area.height * zoom),
    });
    return image.isEmpty() ? null : image.resize({ width: Math.min(640, image.getSize().width) }).toDataURL();
  });
  opened.webContents.on("will-navigate", (event) => {
    if (event.url !== opened.webContents.getURL()) {
      event.preventDefault();
    }
  });
  opened.webContents.setWindowOpenHandler(() => ({ action: "deny" }));
  opened.once("ready-to-show", () => opened.show());
  opened.on("close", (event) => {
    if (!closing) {
      event.preventDefault();
      askToQuit();
    }
  });
  opened.on("closed", () => {
    window = null;
  });
  void opened.loadURL(`${SCHEME}://app/`);
}

function main(): void {
  const url = process.env[URL_VARIABLE] ?? "";
  if (!isPlainUrl(url)) {
    console.error("The Humbug window is opened by running: python -m ui");
    app.exit(1);
    return;
  }

  app.setName("Humbug");
  protocol.registerSchemesAsPrivileged([
    { scheme: SCHEME, privileges: { standard: true, secure: true, supportFetchAPI: true } },
  ]);

  // Humbug closes the window's input when it has quit or is stopping, so the
  // window closes without asking it again.  Humbug's input is a pipe; a window
  // run with any other input, a terminal or an empty one, keeps its own.
  if (inputIsPipe()) {
    process.stdin.on("end", () => {
      closing = true;
      app.exit(0);
    });
    process.stdin.resume();
  }

  app.on("before-quit", (event) => {
    if (!closing && window !== null && !window.isDestroyed()) {
      event.preventDefault();
      askToQuit();
    }
  });
  app.on("window-all-closed", () => app.quit());

  void app.whenReady().then(() => {
    session.defaultSession.setPermissionRequestHandler((_contents, _permission, answer) => answer(false));
    const menus = JSON.parse(readFileSync(path.join(root, "src", "menu.json"), "utf-8")) as MenuGroup[];
    const choose = (id: string): void => (id === QUIT_ID ? askToQuit() : runCommand(id));
    let language: MenuLanguage = "EN";
    let recent: string[] = [];
    const build = (): void => Menu.setApplicationMenu(Menu.buildFromTemplate(menuTemplate(menus, mac, choose, language, recent)));
    build();
    // The page says which language it is drawn in, and the menu bar follows.
    ipcMain.on("humbug:language", (event, value: unknown) => {
      const chosen = MENU_LANGUAGES.find((known) => known === value);
      if (window !== null && event.sender === window.webContents && chosen !== undefined) {
        language = chosen;
        build();
      }
    });
    // The page says which mindspaces were opened recently, for Recent Mindspaces to list.
    ipcMain.on("humbug:recent", (event, value: unknown) => {
      const paths = recentPaths(value);
      if (window !== null && event.sender === window.webContents && paths !== null) {
        recent = paths;
        build();
      }
    });
    // A packaged app's Dock icon is its bundle's; Electron run from the build shows Electron's own without this.
    app.dock?.setIcon(nativeImage.createFromPath(path.join(root, "icons", "128x128@2x.png")));
    servePage();
    openWindow(url);
  });
}

main();
