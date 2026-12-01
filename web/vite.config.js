import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";

export default defineConfig({
  build: {
    rolldownOptions: {
      input: {
        index: fileURLToPath(new URL("./index.html", import.meta.url)),
        nested: fileURLToPath(new URL("./nested.html", import.meta.url)),
        todo: fileURLToPath(new URL("./todo.html", import.meta.url)),
        spreadsheet: fileURLToPath(new URL("./spreadsheet.html", import.meta.url)),
      },
    },
  },
});
