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
- **Lean 4 verified engine**: you change the deterministic BFS state-graph crawler, Lean proofs, static coverage audit, or cross-platform driver contract → `docs/lean-engine.md`
- **Template dedup design**: you change how pages are grouped into screens → `docs/research/2026-11-07-template-aware-site-screenshots.md`

## Project facts

- Check timing: commits run format and lint on the staged files. While iterating, run the one test file or package covering your change. Once, when the work is done, run `lint` and the tests for the parts you changed.
- Layout: `packages/flowshot` is the published package (crawler, CLI, MCP server, Playwright fixture, viewer server). `apps/viewer` is the React viewer; its build is copied into `packages/flowshot/dist/viewer` by `vp run build`.
- Dev URLs: `vp run dev` serves the viewer through portless at `https://<branch>.viewer.localhost` (it prints the URL), backed by an API on a free port for `flowshot-output/` (override with `FLOWSHOT_DIR`).
- Integration tests and e2e crawl `packages/flowshot/src/testing/fixture-site.ts`, a local site on port 0. Add a template there when a test needs one.
- Tool guides: agent-browser (`agent-browser skills get core`); flowshot's own skill for agent-browser users is `packages/flowshot/skills/flowshot/SKILL.md`.
