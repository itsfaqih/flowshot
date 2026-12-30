# Stack

The tools this project uses, chosen with the user during setup. The other docs name the job; this table says which tool does it.

| Job                                      | Tool                                                                                                                                                           |
| ---------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Dependency manager                       | pnpm, run through Vite+ (`vp install`, `vp add`)                                                                                                               |
| Task runner                              | Vite+ (`vp run`)                                                                                                                                               |
| Dev-server ports and URLs                | portless                                                                                                                                                       |
| Backend                                  | `node:http`, since the viewer server has three fixed routes and the package stays dependency-light (user's call)                                               |
| MCP server                               | MCP TypeScript SDK v2 (`@modelcontextprotocol/server`), stdio transport                                                                                        |
| Web frontend                             | Vite + React 19 + TanStack Router, built as a static SPA that ships inside the `flowshot` package                                                              |
| Interactive UI primitives                | shadcn components on Base UI (`@base-ui/react`), styled with Tailwind CSS 4; class merging through shadcn's `cn` package                                       |
| Browser automation (product)             | `playwright-core`, a peer dependency, so a Playwright project supplies its own copy                                                                            |
| Verified state-graph exploration engine  | Lean 4 (via `elan` / `lake`, pinned in `lean/lean-toolchain`), compiled to native `lean/.lake/build/bin/flowshot-engine` with zero external Lean packages      |
| Infrastructure as code                   | None, since nothing is deployed                                                                                                                                |
| Linter                                   | Oxlint, type-aware, through Vite+ (`vp lint`), with the anti-slop rule pack vendored at `tools/oxlint/anti-slop/`, and `eslint-plugin-playwright` for `e2e/`   |
| Lean 4 prover & verifier                 | `vp run lint:lean` (`tools/lint-lean.ts`): runs `lake build`, verifies zero `sorryAx` in `lean/Flowshot/Verify.lean`, and executes `flowshot-engine self-test` |
| Workflow linter                          | actionlint 1.7.12, run from its Docker image (`rhysd/actionlint`) so it needs only Docker                                                                      |
| Formatter                                | Oxfmt, through Vite+ (`vp fmt`)                                                                                                                                |
| Type checker                             | tsrs, pinned to an exact version while it is pre-1.0. TypeScript 7 stays a dev dependency only because `vp pack` generates declaration files with it.          |
| Schema validation at boundaries          | Zod 4                                                                                                                                                          |
| Utility library                          | None. The user declined Effect to keep the package light.                                                                                                      |
| Unit and integration runner              | Vitest, through Vite+ (`vp test`)                                                                                                                              |
| Dependency containers                    | None, since no test needs a database or queue                                                                                                                  |
| Third-party and cloud emulation          | None, since the code calls no third party. Tests crawl a local fixture site served on port 0.                                                                  |
| Component test runner                    | None, since the viewer talks to its server and e2e covers it                                                                                                   |
| Web e2e runner                           | Playwright                                                                                                                                                     |
| App driver for agents (web)              | agent-browser                                                                                                                                                  |
| Wide-event logging, log store, analytics | None. The user chose to skip logging: the CLI's crawl summary is the record of a run.                                                                          |
| PR descriptions and evidence             | GitHub CLI (`gh`, 2.101 or later)                                                                                                                              |
| Property-based testing                   | fast-check                                                                                                                                                     |
| Mutation testing                         | None, since a broken release costs a revert. `vp run break-check` (`tools/break-check.ts`) replays the deliberate breaks each test was seen red against.       |
| CI                                       | GitHub Actions, with `voidzero-dev/setup-vp` to install Vite+ and Node (`.github/workflows/ci.yml`)                                                            |
| Pre-commit hooks                         | lefthook                                                                                                                                                       |

Rules:

- **New parts start on the chosen tool; an existing part moves over as it is changed.** Where a part cannot move piecemeal (a web framework's routes, a backend's HTTP layer), it keeps its framework and only new projects use the chosen one.
- **One tool per job.** Adding a second tool for a job already in the table needs the user's approval and a row change.
- **Agent guides stay installed.** When a tool ships an agent guide or skill, it is installed, committed with its lockfile, and pointed at from the instructions file, so every worktree has it.
- **Every tool runs offline.** A tool that needs a paid token or a hosted account to run in a worktree is swapped for one that runs offline, and an unmaintained tool for a maintained one.
- **The published package stays light.** `flowshot`'s runtime dependencies are Zod and the MCP SDK; `playwright-core` is a peer. Adding a runtime dependency needs the user's approval.
- **Package scripts call `node`, not `vp node`.** Inside `vp run`, `vp node` fails with "Command 'node' not found"; the Node that `vp run` puts on `PATH` runs `.ts` files directly.
- **TanStack Router's Vite plugin versions separately from the router.** `@tanstack/router-plugin` sits at its own latest (1.168.x) beside `@tanstack/react-router` 1.170.x; `src/routeTree.gen.ts` is generated and committed.
