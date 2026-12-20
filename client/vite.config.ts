import { defineConfig } from "vite";

// The page is loaded from the packaged app on the user's own disk, not over a
// network, so one large bundle (the code editor is most of it) costs nothing
// to fetch and is not split.
export default defineConfig({
  build: { chunkSizeWarningLimit: 4096 },
});
