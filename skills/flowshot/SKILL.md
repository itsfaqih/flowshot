---
name: flowshot
description: Formally verified Lean 4 universal path-finder across Web, Electron, Mobile, Desktop, CLI, TUI, HTTP, WebSocket, and MCP — plus 17-language code linking, impact analysis, and interactive viewer/TUI.
---

# flowshot (Zero-Node Lean 4 Native Binary)

`flowshot` is a single native Lean 4 binary (`lean/.lake/build/bin/flowshot`) with zero Node runtime dependencies and 104 machine-checked theorems.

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

## Reading a run's result

- `COMPLETE` on its own means every queued action ran and nothing was skipped. `COMPLETE with N error(s)` or `N warning(s)` means parts are missing: read `errors` and `warnings` in `qa-report.json` before you call the app covered.
- A warning names controls that stayed at `opacity: 0` and were not explored, such as buttons that only show on hover.
- On the web, flowshot waits up to about 6 seconds for entrance animations, and retries a click for about 3 seconds when its control has not appeared yet.

## Auditing a Web App

- **Start from the state you want to test**: `--theme light|dark`, `--size 390x844`, `--reduced-motion`, `--init-script <file.js>`, `--storage-state <file.json>`. An unreadable value is an error.
- **Every replay starts clean**: cookies, localStorage and IndexedDB go back to what the first load left, and caches and service workers are removed. Data on your server does not, so pass `--reset-cmd '<shell command>'` when presses save something there.
- **Spend the steps where they count**: `--exclude <text>` leaves alone controls and links by name or target, and `--exclude-within <css>` leaves alone a whole region such as a footer that every page shares. In `crawl`, pages come before buttons.
- **Slow pages**: `--settle-timeout <ms>` (default 10000) is the longest wait for a page to load and for a request to be answered. The report warns about what it stopped waiting for.
- **Pages that draw on a canvas** have no controls to read. Define `window.__flowshotState = () => "level-2"` and `window.__flowshotControls = () => [{ name: "Play", press() { … } }]`, in the app or in an init script.

Read the result honestly:

- `COMPLETE` means no step failed, no budget ran out, and everything found was tried. `INCOMPLETE` says what is missing. `flowshot audit` exits 1 for an incomplete run, and when it recognised no routes in the source.
- `noEffect` in `qa-report.json` lists presses that changed nothing: a broken control, or one that only acts later. `textOnlyChanges` lists presses that changed only text, which do not make a new state, with any message that came and went (`showed for a moment: Copied`), and `markupOnlyChanges` those that changed only a drawing, a class or an attribute. `textVariants` lists presses that reached a known state with other words on it, such as a checkout with another price: two states that differ only in text count as one. `failedRequests` lists the requests that the server answered with an error, and after which press: look there first when a press leads somewhere else in another run.
- `partial: true` means the run is still going or was stopped. The report is rewritten every few seconds.
- Two controls with one name carry the nearest heading as `context`.
- `flowshot impact`: `unmatchedPaths` are changed files that are not in the source directory, and `unknownStateCount` counts screens that could not be cleared. States with `namesChange` are the ones to look at first.

## Recording Written Steps

`flowshot record <url> --steps steps.json` (or `steps` in `record_flow`) runs an array of `{kind, role?, name?, target?, value?}`:

- `navigate` needs `target`. `click` needs `role` and `name` (the role defaults to `button`; use `link` for links), or a CSS `target`. `fill` needs `name`, the field's label, or a CSS `target`, and a `value`.
- Also `press`, `hover`, `scroll`, `wait`, `submit_form`, `offline`, `online`, `reload`, `mark`.
- A step that names nothing to act on is an error. Recording stops at the first step that fails, `passed` is false, `failedStep` says which, and the command exits 1.

## Personas That Log In

`loginSteps` are written steps. Give a secret as `"value": "$ENV_VAR"`, never in the file. Say what a login shows with `expectLocation` (a path) or `expectText`. Without either, a password field that is still on screen counts as a failed login. A failed login is an `auth_error` and fails the run; steps that fail later are `step_errors`, a warning.
