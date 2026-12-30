import { defineConfig } from "vite-plus";

const agentTooling = [
  ".agent/**",
  ".agents/**",
  ".claude/**",
  ".codex/**",
  ".continue/**",
  ".cursor/**",
  ".gemini/**",
  ".opencode/**",
  ".pi/**",
  ".roo/**",
  ".windsurf/**",
];

const vendored = ["tools/oxlint/anti-slop/**"];

const generated = ["**/dist/**", "**/routeTree.gen.ts", "lean/.lake/**"];

export default defineConfig({
  lint: {
    plugins: ["typescript", "unicorn", "oxc", "import", "vitest", "react", "jsx-a11y"],
    jsPlugins: [
      { name: "anti-slop", specifier: "./tools/oxlint/anti-slop/index.ts" },
      { name: "playwright", specifier: "eslint-plugin-playwright" },
    ],
    ignorePatterns: [...agentTooling, ...vendored, ...generated],
    options: {
      typeAware: true,
    },
    rules: {
      "typescript/no-explicit-any": "error",
      "typescript/no-unsafe-assignment": "error",
      "typescript/no-unsafe-member-access": "error",
      "typescript/no-unsafe-call": "error",
      "typescript/no-unsafe-return": "error",
      "typescript/no-unsafe-argument": "error",
      "typescript/no-unsafe-type-assertion": "error",
      "typescript/switch-exhaustiveness-check": "error",

      "vitest/expect-expect": ["error", { assertFunctionNames: ["expect", "fc.assert"] }],
      "vitest/no-conditional-expect": "error",
      "vitest/no-standalone-expect": "error",
      "vitest/no-identical-title": "error",
      "vitest/valid-expect": "error",

      "oxc/no-accumulating-spread": "error",
      "anti-slop/no-array-filter-map": "error",
      "anti-slop/no-reduce-accumulator-copy": "error",
      "anti-slop/no-chained-type-assertions": "error",
      "anti-slop/no-conditional-empty-object-spread": "error",
      "anti-slop/no-known-value-widening": "error",
      "anti-slop/no-module-mocking": "error",
      "anti-slop/no-object-parameters": "error",
      "anti-slop/no-reflect-apply": "error",
      "anti-slop/no-reflect-get": "error",
      "anti-slop/no-runtime-typeof": "error",
      "anti-slop/no-shape-in-symbol-names": "error",
      "anti-slop/no-unknown-parameters": "error",
      "anti-slop/no-unknown-returns": "error",
      "anti-slop/no-unknown-type-aliases": "error",
      "anti-slop/no-unsafe-dictionary-type": "error",
      "anti-slop/no-widen-then-assert": "error",
      "anti-slop/require-readable-spacing": "error",
      "anti-slop/require-safety-comment-for-type-assertion": "error",
    },
    overrides: [
      {
        files: ["apps/viewer/**"],
        rules: {
          "react/rules-of-hooks": "error",
          "react/exhaustive-deps": "error",
        },
      },
      {
        files: ["e2e/**"],
        rules: {
          "playwright/no-wait-for-timeout": "error",
          "playwright/no-networkidle": "error",
          "playwright/no-force-option": "error",
          "playwright/missing-playwright-await": "error",
          "playwright/prefer-web-first-assertions": "error",
          "playwright/no-focused-test": "error",
          "playwright/no-page-pause": "error",
          "typescript/no-floating-promises": "error",
          // Playwright fixtures that use no other fixture must destructure an empty object.
          "no-empty-pattern": "off",
        },
      },
    ],
  },
  fmt: {
    ignorePatterns: [
      ...agentTooling,
      ...vendored,
      ...generated,
      "pnpm-lock.yaml",
      "lean/lake-manifest.json",
    ],
  },
});
