# Stack

The tools this project uses, chosen with the user. The other docs name the job; this table says which tool does it.

| Job                                     | Tool                                                                                                                                                                                                       |
| --------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Core product, CLI, crawler, analyzers   | Lean 4 (via `elan` / `lake`, pinned in `lean/lean-toolchain`), compiled to a single Zero-Node native binary (`lean/.lake/build/bin/flowshot`)                                                              |
| Backend viewer HTTP server              | Native Lean 4 HTTP/1.1 server (`Std.Internal.UV.TCP` in `lean/Flowshot/Runtime/Server.lean`) — zero Node runtime dependency                                                                                |
| MCP server                              | Native Lean 4 Code Mode stdio JSON-RPC 2.0 server (`lean/Flowshot/Runtime/Mcp.lean` + `lean/Flowshot/CodeMode/*`, Zero-Node pure Lean JS sandbox)                                                          |
| Browser automation (product)            | Native pure-Lean 4 CDP client (`lean/Flowshot/Runtime/Cdp.lean`) driving system Chromium/Chrome/Brave/Edge/Arc or `--cdp` — zero Node, zero external browser CLI, zero Playwright product dependency       |
| Native desktop / mobile drivers         | Anomaly Rune `--rune-bin`, macOS Accessibility, official `xcrun simctl` + Simulator Accessibility (iOS), official `adb` + `uiautomator` (Android), and external JSON stdio `--driver-cmd` bridge in Lean 4 |
| Web frontend (static browser UI)        | Vite + React 19 + TanStack Router (`apps/viewer`), built to static `apps/viewer/dist` and served by `flowshot view`                                                                                        |
| Interactive UI primitives               | shadcn components on Base UI (`@base-ui/react`), styled with Tailwind CSS 4                                                                                                                                |
| Dependency manager (viewer & dev tools) | pnpm, run through Vite+ (`vp install`, `vp add`)                                                                                                                                                           |
| Task runner                             | Vite+ (`vp run`)                                                                                                                                                                                           |
| Dev-server ports and URLs               | portless                                                                                                                                                                                                   |
| Linter (viewer & scripts)               | Oxlint, type-aware, through Vite+ (`vp lint`), with anti-slop rules at `tools/oxlint/anti-slop/`, and `eslint-plugin-playwright` for `e2e/`                                                                |
| Lean 4 prover & verifier                | `vp run lint:lean` (`tools/lint-lean.ts`): runs `lake build`, verifies 104 theorems have zero `sorryAx` in `Flowshot/Verify.lean`, runs `flowshot self-test`                                               |
| Workflow linter                         | actionlint 1.7.12, run from its Docker image (`rhysd/actionlint`)                                                                                                                                          |
| Shell linter & formatter                | shellcheck 0.11.0 and shfmt 3.14.1, run from their Docker images (`koalaman/shellcheck`, `mvdan/shfmt`) over `install.sh` (`vp run lint:shell`)                                                            |
| Release workflow                        | GitHub Actions matrix building macOS/Linux `arm64`/`x86_64` release tarballs and publishing GitHub Releases with `SHA256SUMS.txt` (`.github/workflows/release.yml`)                                        |
| Formatter                               | Oxfmt, through Vite+ (`vp fmt`)                                                                                                                                                                            |
| Type checker (viewer & scripts)         | tsrs, pinned to an exact version while pre-1.0                                                                                                                                                             |
| Schema validation at viewer boundaries  | Zod 4 (`apps/viewer`)                                                                                                                                                                                      |
| Web e2e runner (viewer QA)              | Playwright (`e2e/`), driving Chromium against the compiled Lean 4 `flowshot` binary and `e2e/fixture-site.ts`                                                                                              |
| CI                                      | GitHub Actions, with `voidzero-dev/setup-vp` and `elan` (`.github/workflows/ci.yml`)                                                                                                                       |
| Pre-commit hooks                        | lefthook                                                                                                                                                                                                   |

Rules:

- **Zero-Node product runtime:** `flowshot` compiles to a single native Lean 4 binary with zero external Lean packages and zero Node runtime dependency.
- **One tool per job.** Adding a second tool for a job already in the table needs the user's approval and a row change.
- **Package scripts call `node`, not `vp node`.** Inside `vp run`, `vp node` fails with "Command 'node' not found"; the Node that `vp run` puts on `PATH` runs `.ts` files directly.
- **TanStack Router's Vite plugin versions separately from the router.** `@tanstack/router-plugin` sits beside `@tanstack/react-router`; `src/routeTree.gen.ts` is generated and committed.
