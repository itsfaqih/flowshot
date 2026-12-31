<img src="assets/icon.svg" width="64" height="64" alt="flowshot icon">

# flowshot

**Formally verified deterministic flow/state explorer, path-finder, causal flight recorder, and static code algorithm/state-machine discovery engine — shipped as a single zero-Node Lean 4 binary and 27-tool MCP server.**

`flowshot` models every software surface — **Web, Electron, Desktop (Anomaly Rune & macOS AX), Mobile (iOS & Android), CLI, TUI, HTTP/REST, WebSocket, MCP, and Static Source Code (16 languages)** — as a deterministic Labeled Transition System backed by **89 machine-checked Lean 4 theorems** (0 `sorryAx`, 0 external Lean dependencies).

## Key Capabilities

- **Exhaustive Automatic Flow & State Discovery** — Deterministically explores reachable states across dropdowns, sidebars, accordions, tabs, radios, forms, scroll-reveal sections, CLI subcommands, TUI keybindings, HTTP endpoints, WebSocket ops, MCP tools/prompts, desktop apps, and mobile apps, while excluding destructive actions.
- **Static Codeflow Algorithm & State-Machine Discovery (16 Languages)** — Extracts inter-procedural control-flow graphs (`if`/`else`, `switch`/`match`/`when`, loops, `try`/`catch`/`finally`, cross-file calls), finite state machines, end-to-end execution/error paths, provably disjoint dead blocks, and Mermaid subgraphs directly from source code (TypeScript, JavaScript, React, React Native, Solid, Vue, Svelte, Go, Java, Kotlin + Compose, Swift + SwiftUI, Python, PHP, Rust, YAML, JSON).
- **Verified Path-Finding & Topology** — Shortest path (proven sound, complete, and minimal), all simple paths, constrained waypoint/avoidance paths, dead-ends, reachability partitions, and cycle witnesses over CLI, TUI, HTTP, WebSocket, and MCP.
- **Causal Flight Recorder (Video, Network, Console & Motion Debugging)** — Records 30/60fps video, 0.25x/0.5x slow-motion, tiled PNG filmstrips, per-step clips, secret-redacted HAR 1.2 + network/WS/SSE logs, console/page errors, WAAPI/CLS/LoAF motion telemetry, reduced-motion checks, and regression diffs.
- **Multi-Persona Auth & RBAC Leak Auditing** — Explores an app across isolated personas (e.g. anonymous vs. member vs. admin) using secret-safe storage states, sessions, or `$ENV_VAR` headers/cookies to build a Cross-Persona Access Matrix and catch privilege/route leaks.

---

## Prerequisites & Installation

### Quick Install (CLI & MCP)

Install the `flowshot` CLI (which also includes the `flowshot mcp` stdio server) from the latest GitHub Release with mandatory SHA256 verification:

```bash
curl -fsSL https://raw.githubusercontent.com/itsfaqih/flowshot/main/install.sh | sh
```

Install the CLI and automatically register the MCP server for detected clients (Claude Code, Codex, Cursor, Claude Desktop, Windsurf):

```bash
curl -fsSL https://raw.githubusercontent.com/itsfaqih/flowshot/main/install.sh | sh -s -- --mcp
```

Pass options after `sh -s --`:

- `--mcp claude,cursor` — target specific MCP clients (`auto`, `claude`, `codex`, `cursor`, `claude-desktop`, `windsurf`, `all`).
- `--version v0.3.0` — pin a release tag (accepts `0.3.0` or `v0.3.0`).
- `--dir /usr/local/bin` — choose the install directory (default: `~/.local/bin`).
- `--from-source` — clone and build the Lean 4 binary locally with `elan` / `lake`.

Release binaries are published for macOS and Linux on both `arm64` and `x86_64`, with `SHA256SUMS.txt` verified before installation.

### Build from Source (Lean 4)

Install [elan](https://github.com/leanprover/elan) (which automatically fetches the pinned Lean toolchain in [`lean/lean-toolchain`](lean/lean-toolchain), `leanprover/lean4:v4.37.1`), then build:

```bash
git clone https://github.com/itsfaqih/flowshot.git
cd flowshot
cd lean && lake build
```

This produces the standalone native binary at:

```text
/absolute/path/to/flowshot/lean/.lake/build/bin/flowshot
```

Verify the build and all 89 formal theorems:

```bash
./lean/.lake/build/bin/flowshot self-test
cd lean && lake env lean Flowshot/Verify.lean
```

### Optional Companion Tools (By Surface)

| Surface / Feature                                      | Optional Tool             | Install                                                    |
| :----------------------------------------------------- | :------------------------ | :--------------------------------------------------------- |
| Web / Electron exploration & recording                 | `agent-browser`           | `vp run setup` (or `npm i -g agent-browser`)               |
| Video, slow-mo, filmstrip PNGs & motion diffs          | `ffmpeg` / `ffprobe`      | `brew install ffmpeg`                                      |
| iOS Simulator / Android Emulator exploration & capture | `agent-device`            | Bound via T3 Code `device_open` or `--agent-device <path>` |
| Interactive Web Viewer (`flowshot view`)               | Node >= 24 + `vp` (Vite+) | `vp install && vp run build`                               |

_(Optional)_ Symlink the binary onto your `PATH` for convenient CLI usage:

```bash
ln -sf "$PWD/lean/.lake/build/bin/flowshot" /usr/local/bin/flowshot
```

---

## Setting Up with AI Agents (MCP)

`flowshot` is designed MCP-first: `flowshot mcp` runs a pure JSON-RPC 2.0 stdio MCP server exposing **27 tools** and **4 workflow prompts**, with session-level workspace memory (`open_workspace`) and cached 16-language Codeflow IR.

> The command path is `flowshot` when it is on your `PATH`, `$HOME/.local/bin/flowshot` after the Quick Install, or `/ABS/PATH/TO/flowshot/lean/.lake/build/bin/flowshot` after a source build.

### Generic `mcpServers` JSON (Cursor, Claude Desktop, Windsurf, Antigravity, etc.)

```json
{
  "mcpServers": {
    "flowshot": {
      "command": "flowshot",
      "args": ["mcp"]
    }
  }
}
```

Use an absolute path such as `$HOME/.local/bin/flowshot` or `/ABS/PATH/TO/flowshot/lean/.lake/build/bin/flowshot` if the client does not inherit your shell `PATH`.

### Claude Code CLI

```bash
claude mcp add --transport stdio flowshot -- flowshot mcp
# or, if ~/.local/bin is not on PATH:
claude mcp add --transport stdio flowshot -- "$HOME/.local/bin/flowshot" mcp
```

### Codex CLI (`~/.codex/config.toml`)

```toml
[mcp_servers.flowshot]
command = "flowshot"
args = ["mcp"]
```

### T3 Code

Register `flowshot` via T3 Code's MCP server manager (or `t3_mcp_server_update`) with:

- **Name:** `flowshot`
- **Transport:** `stdio`
- **Command:** `flowshot` (or `$HOME/.local/bin/flowshot`)
- **Args:** `["mcp"]`

### Read-Only Streamable HTTP MCP (Optional)

When viewing an already-explored workspace with `flowshot view <outputDir> --port 4319`, a hardened read-only MCP endpoint is also served at `POST http://127.0.0.1:4319/mcp` (enforces local `Host`/`Origin`, `Content-Type: application/json`, 4 MB body limit, workspace path pinning, and read-only tools only).

### Recommended Agent Instructions (`AGENTS.md` / `CLAUDE.md`)

Add a short snippet like this to your project's agent instructions so agents use `flowshot` systematically during QA and debugging:

```markdown
## QA & Flow Verification (flowshot MCP)

- To audit a running app without missing flows/states, call `explore_app` (with `sourceDir`), then `audit_coverage` and `analyze_topology`.
- To understand code architecture, branches, finite state machines, or dead code statically, call `discover_code_flows` (or `analyze_code` with `mode: "algorithm"`).
- To verify a PR/change, call `get_code_impact` with `changedPaths` and replay impacted flows with `record_flow`.
- To debug animations, layout shifts, failed requests, or console errors, call `record_flow` (e.g. `fps: 60`, `slowMo: "0.25"`, `checkReducedMotion: true`), then `inspect_trace` and `extract_frames`.
- To verify auth/RBAC boundaries across roles, call `explore_personas`.
```

---

## Usage Guide

### 1. Automatic Flow & State Discovery (`explore` / `crawl`)

Explore any surface into a workspace directory (`manifest.json`, `qa-report.json`, `screens/`, `trace/`, and optional `code-graph.json`):

```bash
# Local web app + static route coverage & 16-language code linking
flowshot explore http://127.0.0.1:3000 --platform web --source ./src -o ./out/web

# Template-deduplicated crawl for large multi-page web apps
flowshot crawl http://127.0.0.1:3000 --source ./src --max-depth 3 -o ./out/crawl

# Signed-in web app reusing an existing agent-browser session or CDP endpoint
flowshot explore http://127.0.0.1:3000 --session my-auth-session -o ./out/auth
flowshot explore http://127.0.0.1:3000 --cdp ws://127.0.0.1:9222/devtools/browser/... -o ./out/electron

# HTTP/REST API (seeds GET endpoints from OpenAPI/Go/TS/etc. when --source is passed)
flowshot explore http://127.0.0.1:8080/ --platform http --source ./apps/api -o ./out/api

# WebSocket server (native RFC 6455 client)
flowshot explore ws://127.0.0.1:4319/ws --platform ws -o ./out/ws

# CLI, TUI, and MCP servers
flowshot explore flowshot --platform cli -o ./out/cli
flowshot explore "flowshot tui ./out/cli" --platform tui -o ./out/tui
flowshot explore "flowshot mcp" --platform mcp -o ./out/mcp

# Desktop (Anomaly Rune binary or macOS Accessibility)
flowshot explore board --platform desktop --rune-bin ./desktop/target/debug/my-app --scene all -o ./out/rune
flowshot explore "My App" --platform desktop -o ./out/macos

# Mobile (iOS Simulator / Android Emulator via agent-device)
flowshot explore com.example.app --platform ios --agent-device /path/to/agent-device -o ./out/ios
```

### 2. Static Codeflow Algorithm & State-Machine Discovery

Discover the inter-procedural algorithm graph, finite state machines (`switch`/`match`/`when`/reducers/state setters), execution paths, error/throw paths, dead/unreachable CFG blocks, and Mermaid subgraphs directly from source code without running the app:

```bash
# Quick JSON or Mermaid algorithm & state-machine discovery
flowshot flows ./src --format json
flowshot flows ./src --focus handleCheckout --format mermaid

# Full static workspace exploration (unlocks `path`, `topology`, `tui`, and `view` on code!)
flowshot explore ./src --platform code -o ./out/code
flowshot topology ./out/code
flowshot path ./out/code --to <nodeId>

# Codeflow Mermaid views (module/call graph, component tree, data tree, or stitched algorithm)
flowshot code ./src --mode code --level 0
flowshot code ./src --mode components --level 0
flowshot code ./src --mode algorithm --focus runOrderFlow
```

### 3. Verified Path-Finding, Topology, TUI & Interactive Viewer

All path queries use the formally verified `Flowshot.Pathfind` engine (you can query states by state ID, route/location, or title):

```bash
# Shortest verified path
flowshot path ./out/web --to /settings

# All acyclic simple paths
flowshot path ./out/web --from / --to /checkout --all

# Constrained path (must pass through waypoints, avoiding forbidden states/actions)
flowshot path ./out/web --to /checkout --must /cart --avoid /error --avoid-action delete

# Global topology diagnostics (reachability partition, dead-ends, cycle witnesses)
flowshot topology ./out/web --json

# Interactive terminal explorer (j/k, arrows, s=start, g=goal, a=all paths, t=topology, q=quit)
flowshot tui ./out/web

# Local HTTP + WebSocket (/ws) + Read-Only HTTP MCP (/mcp) + Web Viewer
flowshot view ./out/web --port 4319
```

### 4. Causal Flight Recorder (Video, Animation/Motion, Network & Console Debugging)

Record synchronized video, slow-motion, filmstrips, per-step clips, secret-redacted HAR 1.2 network logs, console/page errors, and WAAPI/CLS/LoAF motion telemetry:

```bash
# Replay a verified shortest path from an explored workspace at 60fps with 0.25x slow-mo & reduced-motion audit
flowshot record http://127.0.0.1:3000 \
  --workspace ./out/web --from / --to /settings \
  --fps 60 --slow-mo 0.25 --check-reduced-motion \
  -o ./out/trace

# Inspect recorded telemetry
flowshot trace ./out/trace --section summary
flowshot trace ./out/trace --section network --failed
flowshot trace ./out/trace --section console --level error
flowshot trace ./out/trace --section motion
flowshot trace ./out/trace --section bugs

# Extract a single high-res frame or tiled filmstrip PNG for visual inspection
flowshot frames ./out/trace --at 400 -o ./frame.png
flowshot frames ./out/trace --step 0 --frames 6 --cols 3 -o ./step0-strip.png

# Side-by-side motion diff and deterministic baseline regression gate
flowshot diff-motion ./out/trace-before ./out/trace-after -o ./out/motion-diff
flowshot assert-trace ./out/trace-baseline ./out/trace-current
```

### 5. Multi-Persona Auth & RBAC Leak Auditing

Create a secret-safe `personas.json` (credentials use `$ENV_VAR` references or Playwright/browser `storageState` files — raw secrets are never persisted):

```json
[
  {
    "id": "anon",
    "role": "anonymous",
    "authKind": "anonymous",
    "allowedPatterns": ["/sign-in", "/"],
    "forbiddenPatterns": ["/admin/*", "/api/admin/*"]
  },
  {
    "id": "admin",
    "role": "admin",
    "authKind": "headers",
    "headers": [["Authorization", "$ADMIN_BEARER_TOKEN"]],
    "allowedPatterns": ["/admin/users"]
  }
]
```

Run the multi-persona audit:

```bash
ADMIN_BEARER_TOKEN="Bearer ..." flowshot personas http://127.0.0.1:3000 \
  --file ./personas.json --platform web --source ./src -o ./out/personas
```

### 6. Static Inventory, Coverage Audit & Change-Impact QA

```bash
# List all static routes/screens/scenes/endpoints/tools discovered in source
flowshot inventory ./src --platform web

# Offline static-vs-dynamic coverage audit
flowshot audit ./out/web --source ./src --platform web

# Link explored states to source modules & components, then compute impacted flows for changed files
flowshot link ./out/web --source ./src
flowshot impact ./out/web --source ./src --changed src/components/Checkout.tsx
```

---

## MCP Tools & Prompts Reference

### 27 MCP Tools

| Category                  | Tools                                                                                                                              |
| :------------------------ | :--------------------------------------------------------------------------------------------------------------------------------- |
| **Workspace & Discovery** | `open_workspace`, `explore_app`, `crawl_site`, `list_screens`, `get_screen`, `get_qa_checklist`, `audit_coverage`, `get_inventory` |
| **Verified Path-Finding** | `find_path`, `find_all_paths`, `find_constrained_path`, `analyze_topology`                                                         |
| **Codeflow & Algorithms** | `discover_code_flows`, `analyze_code`, `link_code`, `get_screen_code`, `get_code_impact`                                           |
| **Flight Recorder**       | `record_flow`, `record_start`, `record_mark`, `record_stop`, `inspect_trace`, `extract_frames`, `compare_motion`, `assert_trace`   |
| **Multi-Persona / RBAC**  | `explore_personas`, `diff_personas`                                                                                                |

### 4 Built-In MCP Prompts

- `qa_audit_app` — End-to-end exhaustive flow exploration, coverage diff, and topology audit for any surface.
- `code_impact_qa` — Compute states and replay paths impacted by changed source files.
- `debug_motion_and_logs` — Capture high-FPS video, slow-mo, filmstrip, HAR, console, and motion jank audit.
- `audit_rbac_personas` — Run multi-persona exploration and flag forbidden route/data leaks.

---

## Development & Verification

```bash
# Build Lean 4 binary + viewer bundle
vp run build

# Verify all 89 Lean 4 theorems (0 sorryAx) + pure-Lean self-test suite
vp run lint:lean

# Run typecheck, oxlint, and formatting checks
vp run lint:types && vp run lint:oxlint && vp run lint:format

# Run full multi-surface E2E verification suite (CLI, TUI, HTTP, WS, MCP, Codeflow, Flight Recorder, Personas, UI Discovery)
vp run test
```

See [`docs/lean-engine.md`](docs/lean-engine.md) for the formal architecture, Labeled Transition System design, and full list of 89 machine-checked Lean 4 theorems.
