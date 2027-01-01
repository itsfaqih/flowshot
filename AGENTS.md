# Agent instructions

Every check here is a command with a deterministic verdict. A check done by hand (an app walk, a curl, reading output) becomes a test, script, or lint rule before the work is called done.

## Read a doc when

- **Stack**: you pick or swap a tool, or start or restructure a backend, frontend, or infrastructure → `docs/stack.md`
- **Worktrees**: you add a port, path, or env var → `docs/worktrees.md`
- **Lint**: you add a file type or hit a lint finding → `docs/lint.md`
- **Boundaries**: you handle input from outside the program (HTTP, CLI args, MCP tool input, manifest JSON, a page's accessibility snapshot) or branch on a union → `docs/boundaries.md`
- **Testing**: you write or change a unit or integration test, or look for missing tests → `docs/testing.md`
- **Dependencies in tests**: a test needs a browser, a site to crawl, or another process → `docs/hermetic-dependencies.md`
- **Falsifiable tests**: you write or review any test, or fix a bug → `docs/falsifiable-tests.md`
- **E2E**: you add or change a viewer screen or a CLI flow it shows → `docs/e2e.md`
- **App use**: you interact with the running viewer directly → `docs/app-use.md`
- **Screenshots**: you capture an image for a PR or report → `docs/screenshots.md`
- **Pull request**: you open or update a PR → `docs/pull-requests.md`
- **Lessons**: you make the same mistake twice (the user corrects it twice, or a fix undoes earlier work) → `docs/lessons.md`
- **Flows**: you change how screens connect into flows or how the viewer draws them → `docs/flows.md`
- **Lean 4 verified engine**: you change the Zero-Node Lean 4 binary, deterministic BFS state-graph crawler, 17-language Codeflow analyzers, Lean proofs, HTTP viewer server, MCP server, or cross-platform drivers → `docs/lean-engine.md`
- **Template dedup design**: you change how pages are grouped into screens → `docs/research/2026-11-07-template-aware-site-screenshots.md`

## Project facts

- Check timing: commits run format and lint on the staged files. While iterating, run the relevant Lean build/self-test (`cd lean && lake build && ./.lake/build/bin/flowshot self-test`) or viewer check. After a change to how a web page is explored, run `test:web` (its cases run in parallel; `FLOWSHOT_BIN` points it at another build). Once, when the work is done, run `lint`, `test` and `test:e2e`.
- Layout: `lean/` is the Zero-Node native Lean 4 binary (`lean/.lake/build/bin/flowshot` — CLI, crawler, verified BFS explorer, 17-language Codeflow analyzers, static inventory, HTTP viewer server, MCP server, and drivers with zero external Lean dependencies and zero Node runtime dependency). `apps/viewer` is the static React browser UI served by `flowshot view`.
- Dev URLs: `vp run dev` serves the viewer through portless at `https://<branch>.viewer.localhost` (it prints the URL), backed by the Lean 4 `flowshot view --port 0` API for `flowshot-output/` (override with `FLOWSHOT_DIR`).
- E2E tests crawl `e2e/fixture-site.ts`, a local site on port 0, using the compiled Lean 4 `flowshot` binary.
- Tool guides: flowshot's own skill is `skills/flowshot/SKILL.md`.
