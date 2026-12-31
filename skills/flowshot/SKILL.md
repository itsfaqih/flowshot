---
name: flowshot
description: Formally verified Lean 4 universal path-finder across Web, Electron, Mobile, Desktop, CLI, TUI, HTTP, WebSocket, and MCP — plus 16-language code linking, impact analysis, and interactive viewer/TUI.
---

# flowshot (Zero-Node Lean 4 Native Binary)

`flowshot` is a single native Lean 4 binary (`lean/.lake/build/bin/flowshot`) with zero Node runtime dependencies and 101 machine-checked theorems.

## Universal Path-Finding Across Every Surface

- **Web / Electron**: `flowshot explore http://localhost:3000 --source ./my-app -o flowshot-output` (or template-deduplicated `flowshot crawl <url>`)
- **CLI**: `flowshot explore "./my-cli" --platform cli -o flowshot-output`
- **TUI**: `flowshot explore "./my-tui" --platform tui -o flowshot-output`
- **HTTP / REST**: `flowshot explore http://127.0.0.1:3000/api --platform http --source ./my-app -o flowshot-output`
- **WebSocket (RFC 6455)**: `flowshot explore ws://127.0.0.1:4319/ws --platform ws -o flowshot-output`
- **MCP Server**: `flowshot explore "./my-mcp-server" --platform mcp -o flowshot-output`
- **Anomaly Rune Desktop**: `flowshot explore board --platform desktop --rune-bin ./target/debug/my-app --scene board --source ./my-app`
- **External Mobile / Desktop Driver**: `flowshot explore com.example.app --platform mobile --driver-cmd ./my-driver`

## Querying Verified Paths Across CLI, TUI, HTTP, WebSocket, and MCP

- **CLI**:
  - Shortest path: `flowshot path flowshot-output --from <state> --to <state> [--json]`
  - All simple paths: `flowshot path flowshot-output --to <state> --all`
  - Constrained waypoints/avoidance: `flowshot path flowshot-output --to <state> --must <mid> --avoid <bad> --avoid-action delete`
  - Topology (reachability, dead-ends, cycles): `flowshot topology flowshot-output [--json]`
- **TUI**: `flowshot tui flowshot-output` (interactive ANSI terminal path-finder)
- **HTTP + WebSocket Server**: `flowshot view flowshot-output` serves `/api/path`, `/api/topology`, `/api/states`, `/api/manifest`, `/api/code-graph`, `/api/code-zoom`, and native RFC 6455 WebSocket `ws://127.0.0.1:<port>/ws`.
- **MCP Server (Primary Agent Interface, Code Mode)**: `flowshot mcp` (stdio JSON-RPC 2.0) exposes a single `code` tool backed by a pure Lean 4 sandboxed JavaScript runtime over all 27 `codemode.*` operations (`open_workspace`, `explore_app`, `crawl_site`, `find_path`, `find_all_paths`, `find_constrained_path`, `analyze_topology`, `list_screens`, `get_screen`, `get_qa_checklist`, `audit_coverage`, `get_inventory`, `analyze_code`, `discover_code_flows`, `link_code`, `get_screen_code`, `get_code_impact`, `record_flow`, `record_start`, `record_mark`, `record_stop`, `inspect_trace`, `extract_frames`, `compare_motion`, `assert_trace`, `explore_personas`, `diff_personas`), helpers (`codemode.search`, `codemode.describe`, `codemode.emitImage`), and 4 workflow prompts (`qa_audit_app`, `code_impact_qa`, `debug_motion_and_logs`, `audit_rbac_personas`). Hardened read-only `POST /mcp` over HTTP exposes `code` scoped to 9 workspace-pinned read-only operations (`find_path`, `find_all_paths`, `find_constrained_path`, `analyze_topology`, `list_screens`, `get_screen`, `get_qa_checklist`, `discover_code_flows`, `inspect_trace`).
