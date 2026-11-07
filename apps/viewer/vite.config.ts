import { fileURLToPath } from "node:url";
import tailwindcss from "@tailwindcss/vite";
import { tanstackRouter } from "@tanstack/router-plugin/vite";
import react from "@vitejs/plugin-react";
import { defineConfig } from "vite-plus";

const api = process.env["FLOWSHOT_API"] ?? "http://127.0.0.1:4100";

export default defineConfig({
  base: "/",
  plugins: [tanstackRouter({ target: "react", autoCodeSplitting: true }), react(), tailwindcss()],
  resolve: {
    alias: { "@": fileURLToPath(new URL("./src", import.meta.url)) },
    conditions: ["source", "module", "browser", "development|production"],
  },
  server: {
    proxy: {
      "/api": api,
      "/shots": api,
    },
  },
  build: {
    outDir: "dist",
    emptyOutDir: true,
  },
});
