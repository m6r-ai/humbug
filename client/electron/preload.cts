const electron = require("electron") as typeof import("electron");

// The page's one link to the shell: the backend's address, which the page connects to itself.
const url: unknown = electron.ipcRenderer.sendSync("humbug:url");
if (typeof url === "string") {
  electron.contextBridge.exposeInMainWorld("__HUMBUG_UI_URL__", url);
}

// Which language the page is drawn in, for the menu bar to follow.
electron.contextBridge.exposeInMainWorld("__humbugLanguage", (language: unknown): void =>
  electron.ipcRenderer.send("humbug:language", language),
);

// A picture of an area of the window, as a data URL, for the tab overview's cards.
electron.contextBridge.exposeInMainWorld("__humbugCapture", (area: unknown): Promise<unknown> =>
  electron.ipcRenderer.invoke("humbug:capture", area),
);
