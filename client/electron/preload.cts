const electron = require("electron") as typeof import("electron");

// The page's one link to the shell: the backend's address, which the page connects to itself.
const url: unknown = electron.ipcRenderer.sendSync("humbug:url");
if (typeof url === "string") {
  electron.contextBridge.exposeInMainWorld("__HUMBUG_UI_URL__", url);
}
