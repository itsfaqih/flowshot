import { defineConfig } from "vite-plus";

export default defineConfig({
  pack: {
    entry: [
      "src/index.ts",
      "src/cli.ts",
      "src/mcp.ts",
      "src/playwright.ts",
      "src/manifest.ts",
      "src/flow.ts",
      "src/codeflow-browser.ts",
    ],
    dts: {
      generator: "tsgo",
    },
  },
  test: {
    projects: [
      {
        extends: true,
        test: {
          name: "unit",
          include: ["src/**/*.test.ts"],
          exclude: ["src/**/*.int.test.ts"],
          sequence: { shuffle: true },
        },
      },
      {
        extends: true,
        test: {
          name: "integration",
          include: ["src/**/*.int.test.ts"],
          testTimeout: 60_000,
          hookTimeout: 60_000,
          sequence: { shuffle: true },
        },
      },
    ],
  },
});
