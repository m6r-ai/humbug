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

// The mindspaces opened recently, for the menu bar's Recent Mindspaces.
electron.contextBridge.exposeInMainWorld("__humbugRecentMindspaces", (paths: unknown): void =>
  electron.ipcRenderer.send("humbug:recent", paths),
);

// The system's folder chooser, for the mindspace picker: the folder chosen, or null.
electron.contextBridge.exposeInMainWorld("__humbugChooseFolder", (): Promise<unknown> =>
  electron.ipcRenderer.invoke("humbug:chooseFolder"),
);

// The system's file chooser, for attaching a file to a prompt: the file chosen, or null.
electron.contextBridge.exposeInMainWorld("__humbugChooseFile", (): Promise<unknown> =>
  electron.ipcRenderer.invoke("humbug:chooseFile"),
);

// Where a file the user dragged in from the system is, for attaching it to a prompt.
electron.contextBridge.exposeInMainWorld("__humbugPathOfFile", (file: File): string => electron.webUtils.getPathForFile(file));

// A picture of an area of the window, as a data URL, for the tab overview's cards.
electron.contextBridge.exposeInMainWorld("__humbugCapture", (area: unknown): Promise<unknown> =>
  electron.ipcRenderer.invoke("humbug:capture", area),
);
