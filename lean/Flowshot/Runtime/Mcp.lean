import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Inventory
import Flowshot.Trace
import Flowshot.Persona
import Flowshot.Codeflow.FlowDiscovery
import Flowshot.Codeflow.Zoom
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Record
import Flowshot.Runtime.PersonaRunner
import Flowshot.Runtime.Engine

namespace Flowshot.Runtime.Mcp

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Inventory
open Flowshot.Trace
open Flowshot.Persona
open Flowshot.Codeflow.FlowDiscovery
open Flowshot.Codeflow.Zoom
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Record
open Flowshot.Runtime.PersonaRunner
open Flowshot.Runtime.Engine

private def okToolResult (text : String) : Json :=
  Json.mkObj [
    ("content", Json.arr #[Json.mkObj [("type", toJson "text"), ("text", toJson text)]]),
    ("isError", toJson false)
  ]

private def okToolContent (items : Array Json) : Json :=
  Json.mkObj [
    ("content", Json.arr items),
    ("isError", toJson false)
  ]

private def errToolResult (msg : String) : Json :=
  Json.mkObj [
    ("content", Json.arr #[Json.mkObj [("type", toJson "text"), ("text", toJson msg)]]),
    ("isError", toJson true)
  ]

private def readOnlyHttpTools : List String :=
  [ "find_path", "find_all_paths", "find_constrained_path", "analyze_topology"
  , "list_screens", "get_screen", "get_qa_checklist", "inspect_trace", "discover_code_flows" ]

private def httpForbiddenPathArgs : List String :=
  [ "outputDir", "sourceDir", "traceDir", "baselineTraceDir", "currentTraceDir", "workspaceDir" ]

private def hasForbiddenHttpPathOverride (args : Json) : Bool :=
  httpForbiddenPathArgs.any fun k =>
    match (args.getObjVal? k).bind Json.getStr? with
    | .ok s => !s.trimAscii.toString.isEmpty
    | .error _ => false

private def toolsManifest : Json :=
  let mkTool (name desc : String) (props : List (String × Json)) (req : List String) : Json :=
    Json.mkObj [
      ("name", toJson name),
      ("description", toJson desc),
      ("inputSchema", Json.mkObj [
        ("type", toJson "object"),
        ("properties", Json.mkObj props),
        ("required", toJson req)
      ])
    ]
  let strProp (d : String) := Json.mkObj [("type", toJson "string"), ("description", toJson d)]
  let numProp (d : String) := Json.mkObj [("type", toJson "number"), ("description", toJson d)]
  let boolProp (d : String) := Json.mkObj [("type", toJson "boolean"), ("description", toJson d)]
  let arrStrProp (d : String) := Json.mkObj [
    ("type", toJson "array"), ("items", Json.mkObj [("type", toJson "string")]), ("description", toJson d)
  ]
  Json.arr #[
    mkTool "open_workspace" "Bind an active crawl output directory (and optional source directory) for this MCP session so subsequent path/screen/code tools omit repeated paths and share cached IR."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("sourceDir", strProp "Optional source repository directory")] ["outputDir"],
    mkTool "explore_app" "Run the Lean 4 verified BFS state-graph explorer across web, electron, desktop (Rune/driver-cmd), mobile, cli, tui, http, ws, mcp, or static code (codeflow algorithm discovery) apps, and set the active workspace."
      [("target", strProp "Start URL, WS URL, CLI/TUI/MCP command, Rune scene name, or source directory (for platform: code)"),
       ("outputDir", strProp "Output directory (default: flowshot-output)"),
       ("sourceDir", strProp "Optional source directory for static coverage diff & 16-language code linking"),
       ("platform", strProp "web | electron | desktop | mobile | ios | android | cli | tui | http | ws | mcp | code"),
       ("focusSymbol", strProp "Optional focus symbol/function name when platform is code"),
       ("maxDepth", numProp "Max BFS depth (default 2)"),
       ("maxStates", numProp "Max states (default 45)"),
       ("maxSteps", numProp "Max steps (default 80)"),
       ("session", strProp "Optional agent-browser session name (for signed-in web apps)"),
       ("cdp", strProp "Optional Chrome/Electron DevTools WebSocket URL"),
       ("runeBin", strProp "Optional Anomaly Rune desktop binary path"),
       ("scene", strProp "Optional Rune scene name (or 'all' for multi-scene discovery)"),
       ("theme", strProp "Optional Rune theme: dark | light"),
       ("size", strProp "Optional Rune viewport WxH (default 1280x800)"),
       ("agentDeviceBin", strProp "Optional bound agent-device CLI path for mobile/ios/android"),
       ("driverCmd", strProp "Optional external JSON-stdio driver binary (custom native drivers)"),
       ("driverArgs", arrStrProp "Optional arguments for driverCmd"),
       ("extraArgs", arrStrProp "Optional arguments for cli/tui/mcp target commands"),
       ("wsMessages", arrStrProp "Optional seed JSON frames for ws platform"),
       ("seedFile", strProp "Optional flowshot.seed.json path")] ["target"],
    mkTool "crawl_site" "Run a template-deduplicated web crawl keeping one screenshot per layout template and recording matched example URLs."
      [("url", strProp "Start URL to crawl"),
       ("outputDir", strProp "Output directory (default: flowshot-output)"),
       ("sourceDir", strProp "Optional source directory for code linking"),
       ("maxDepth", numProp "Max link depth (default 3)"),
       ("maxPages", numProp "Max distinct page loads (default 50)"),
       ("maxSteps", numProp "Max total steps (default 120)"),
       ("samples", numProp "Samples loaded per URL pattern before matching without visit (default 2)"),
       ("session", strProp "Optional agent-browser session name"),
       ("cdp", strProp "Optional Chrome DevTools WebSocket URL")] ["url"],
    mkTool "find_path" "Compute the Lean 4 verified shortest transition path between two states (by state ID, location, or title). Uses active workspace if outputDir is omitted."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("from", strProp "Start state ID, location, or title (defaults to initial state)"),
       ("to", strProp "Goal state ID, location, or title"),
       ("maxDepth", numProp "Optional max hops")] ["to"],
    mkTool "find_all_paths" "Enumerate all Lean 4 verified acyclic simple transition paths between two states."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("from", strProp "Start state ID, location, or title (defaults to initial state)"),
       ("to", strProp "Goal state ID, location, or title"),
       ("maxDepth", numProp "Optional max hops (default 8)"),
       ("maxPaths", numProp "Optional max paths returned (default 16)")] ["to"],
    mkTool "find_constrained_path" "Find a Lean 4 verified path passing through required waypoints while avoiding forbidden states or actions."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("from", strProp "Start state ID, location, or title"),
       ("to", strProp "Goal state ID, location, or title"),
       ("mustVisit", arrStrProp "Ordered checkpoint states to visit"),
       ("avoidStates", arrStrProp "States to avoid"),
       ("avoidActions", arrStrProp "Action substrings to avoid")] ["to"],
    mkTool "analyze_topology" "Compute Lean 4 verified graph topology: reachability partition, dead-ends, cycle witnesses, eccentricity, and terminal journeys."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("start", strProp "Optional start state ID/location (defaults to initial state)")] [],
    mkTool "list_screens" "List all discovered screens from manifest.json in an output directory."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)")] [],
    mkTool "get_screen" "Fetch a specific screen/state by ID, location, or title — returns metadata, transitions, optional text capture, and inline PNG screenshot."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("stateId", strProp "Screen/state ID, location, or title query"),
       ("includeImage", boolProp "Include inline base64 PNG image content block (default true)")] ["stateId"],
    mkTool "get_qa_checklist" "Read the Lean 4 verified QA checklist, transitions, errors, and coverage report from qa-report.json."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)")] [],
    mkTool "audit_coverage" "Run an offline Lean 4 static-vs-dynamic coverage audit comparing discovered states against source routes/scenes/endpoints."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("sourceDir", strProp "Optional source code directory (defaults to active workspace)"),
       ("platform", strProp "web | electron | mobile | desktop | cli | tui | http | ws | mcp")] [],
    mkTool "get_inventory" "Extract static routes, screens, scenes, CLI commands, HTTP/WS endpoints, and MCP tools from a local repository."
      [("sourceDir", strProp "Optional source code directory (defaults to active workspace)"),
       ("platform", strProp "web | electron | mobile | desktop | cli | tui | http | ws | mcp")] [],
    mkTool "analyze_code" "Deterministically analyze source code across 16 languages (cached per session) and return Mermaid diagram (including inter-procedural algorithm mode) or Codeflow IR."
      [("sourceDir", strProp "Optional directory to analyze (defaults to active workspace)"),
       ("mode", strProp "code | components | data | algorithm | flows"),
       ("level", numProp "0 | 1 | 2"),
       ("focusId", strProp "Optional focus node ID or symbol name"),
       ("format", strProp "mermaid | ir")] [],
    mkTool "discover_code_flows" "Automatically discover the complete inter-procedural algorithm graph, static finite state machines (switch/match/reducer/state-setter transitions), end-to-end execution paths, error/throw paths, dead/unreachable CFG blocks, cycle witnesses, and cyclomatic complexity across all 16 languages."
      [("sourceDir", strProp "Optional source directory to analyze (defaults to active workspace)"),
       ("focusSymbol", strProp "Optional function/method/class name or file substring to start discovery from"),
       ("maxCallDepth", numProp "Max inter-procedural call stitching depth (default 6)"),
       ("maxNodes", numProp "Max algorithm CFG nodes to include (default 300)"),
       ("maxPaths", numProp "Max execution/error paths to enumerate (default 24)"),
       ("format", strProp "json | mermaid | both (default json)")] [],
    mkTool "link_code" "Link discovered screens/states to source modules & components across 16 languages and persist code-graph.json."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("sourceDir", strProp "Optional source code directory (defaults to active workspace)")] [],
    mkTool "get_screen_code" "Compute Lean 4 verified screen-to-code links (entry modules, reachable components, orphan components)."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("sourceDir", strProp "Optional source code directory (defaults to active workspace)"),
       ("stateId", strProp "Optional specific screen/state ID")] [],
    mkTool "get_code_impact" "Compute Lean 4 verified UI/API/CLI/TUI/WS/MCP states and deterministic replay paths impacted by changed source files."
      [("outputDir", strProp "Optional crawl/explore output directory (defaults to active workspace)"),
       ("sourceDir", strProp "Optional source code directory (defaults to active workspace)"),
       ("changedPaths", arrStrProp "Changed file paths")] ["changedPaths"],
    mkTool "record_flow" "Record a synchronized Causal Trace (30/60fps video, filmstrip PNG, slow-mo 0.25x/0.5x, secret-redacted network/HAR, console/pageerrors, WS/SSE frames, WAAPI/CLS/LoAF motion telemetry, and Codeflow bug bundles) across Web, Electron, iOS, Android, or Rune desktop. Accepts either a verified graph path (`from`/`to`) or explicit `steps`, optional `persona` auth, fault injection (`offline`/`mockRoutes`), and `baselineTraceDir` regression check."
      [("target", strProp "Start URL or Rune scene name (optional if inferred from workspaceDir)"),
       ("outputDir", strProp "Trace output directory (default: flowshot-trace)"),
       ("workspaceDir", strProp "Optional explored workspace directory for `from`/`to` verified path replay"),
       ("sourceDir", strProp "Optional source repo directory to attach Codeflow links to bug bundles"),
       ("platform", strProp "web | electron | ios | android | mobile | desktop"),
       ("from", strProp "Optional start state ID/location for verified path replay"),
       ("to", strProp "Optional goal state ID/location for verified path replay"),
       ("mustVisit", arrStrProp "Optional ordered checkpoint states for constrained path replay"),
       ("avoidStates", arrStrProp "Optional states to avoid during path replay"),
       ("steps", Json.mkObj [("type", toJson "array"), ("description", toJson "Optional explicit Action objects [{kind, role, name, target, value?}]")]),
       ("video", boolProp "Record video (default true)"),
       ("fps", numProp "Capture FPS 1-60 (default 30; use 60 for motion/animation debugging)"),
       ("cursor", boolProp "Render animated pointer overlay in video (default true)"),
       ("slowMo", strProp "Optional slow-motion export factor: 0.25 | 0.5 | 0.1"),
       ("filmstrip", boolProp "Generate timestamped filmstrip PNG contact sheet and return inline (default true)"),
       ("filmstripFrames", numProp "Number of frames in filmstrip (default 6)"),
       ("clipSteps", boolProp "Slice per-step transition video clips under media/clips/ (default true)"),
       ("har", boolProp "Export secret-redacted HAR 1.2 network archive (default true)"),
       ("motionTelemetry", boolProp "Collect WAAPI/CSS animations, CLS layout shifts, LoAF, and WS/SSE frames (default true)"),
       ("playbackRate", strProp "Optional CDP Animation.setPlaybackRate slowdown (e.g. '0.25') for ultra-fast animations"),
       ("reducedMotion", boolProp "Emulate prefers-reduced-motion: reduce (default false)"),
       ("checkReducedMotion", boolProp "Run a second reduced-motion pass and flag animations >150ms (default false)"),
       ("offline", boolProp "Simulate offline network (default false)"),
       ("mockRoutes", Json.mkObj [("type", toJson "array"), ("description", toJson "Network fault injection rules [{urlPattern, abort?, body?}]")]),
       ("settleMs", numProp "Post-action settle wait in ms (default 300)"),
       ("session", strProp "Optional agent-browser session name"),
       ("cdp", strProp "Optional Chrome/Electron CDP WebSocket URL"),
       ("iosUdid", strProp "Optional iOS Simulator UDID (or 'booted') for native video + OS logs"),
       ("androidSerial", strProp "Optional Android Emulator serial for native screenrecord + logcat"),
       ("runeBin", strProp "Optional Anomaly Rune desktop binary path"),
       ("scene", strProp "Optional Rune scene name"),
       ("persona", Json.mkObj [("type", toJson "object"), ("description", toJson "Optional PersonaSpec for authenticated recording")]),
       ("baselineTraceDir", strProp "Optional baseline trace directory for automatic regression gating")] [],
    mkTool "record_start" "Start a live interactive Causal Trace recording session (video + network + HAR + console + WS/SSE + motion telemetry) on Web, Electron, iOS, or Android."
      [("target", strProp "Optional URL to open when starting recording"),
       ("outputDir", strProp "Trace output directory (default: flowshot-trace)"),
       ("platform", strProp "web | electron | ios | android | mobile"),
       ("fps", numProp "Capture FPS 1-60 (default 30)"),
       ("cursor", boolProp "Render animated pointer overlay (default true)"),
       ("video", boolProp "Record video (default true)"),
       ("har", boolProp "Record HAR archive (default true)"),
       ("slowMo", strProp "Optional slow-mo export factor on stop (0.25 | 0.5)"),
       ("playbackRate", strProp "Optional CDP Animation.setPlaybackRate slowdown"),
       ("reducedMotion", boolProp "Emulate prefers-reduced-motion: reduce"),
       ("offline", boolProp "Simulate offline network"),
       ("session", strProp "Optional agent-browser session name"),
       ("cdp", strProp "Optional Chrome/Electron CDP URL"),
       ("iosUdid", strProp "Optional iOS Simulator UDID"),
       ("androidSerial", strProp "Optional Android Emulator serial")] [],
    mkTool "record_mark" "Insert a named timeline checkpoint (and optionally execute an action) during an active live recording."
      [("label", strProp "Human-readable marker label (e.g. 'open-drawer')"),
       ("action", Json.mkObj [("type", toJson "object"), ("description", toJson "Optional Action {kind, role, name, target, value?} to execute inside this marker window")]),
       ("settleMs", numProp "Post-action settle wait in ms (default 150)")] ["label"],
    mkTool "record_stop" "Stop the active live recording, finalize video/filmstrip/slow-mo/HAR/logs, attribute events causally, build bug bundles, and return summary + inline filmstrip PNG."
      [("baselineTraceDir", strProp "Optional baseline trace directory for regression comparison")] [],
    mkTool "inspect_trace" "Inspect a recorded Causal Trace Bundle (or passive explore_app trace): filter network requests (by status/method/url/failed/step), console logs (by level/text/step), motion/CLS audit, anomalies with curl repros, and causal bug bundles."
      [("traceDir", strProp "Trace directory or explore output directory (defaults to active trace/workspace)"),
       ("section", strProp "summary | network | console | motion | anomalies | bugs | steps | all"),
       ("status", strProp "Network status filter: e.g. '500', '4xx', '5xx', '4xx+', '2xx'"),
       ("method", strProp "HTTP method filter: GET | POST | PUT | PATCH | DELETE"),
       ("url", strProp "URL substring filter"),
       ("failedOnly", boolProp "Only failed or 4xx/5xx network entries"),
       ("level", strProp "Console level filter: log | info | warn | error | pageerror"),
       ("text", strProp "Console message/source substring filter"),
       ("stepIndex", numProp "Filter events causally attributed to a specific stepIndex"),
       ("limit", numProp "Max entries returned (default 100)")] [],
    mkTool "extract_frames" "Extract either a single high-res PNG frame at an exact timestamp (`atMs`) or a tiled PNG filmstrip across a step or time window from a recorded video, returned inline as an MCP image for visual motion inspection."
      [("traceDir", strProp "Trace directory or direct path to .mp4/.webm video (defaults to active trace)"),
       ("atMs", numProp "Exact timestamp in ms to extract a single frame"),
       ("startMs", numProp "Window start ms for filmstrip extraction"),
       ("endMs", numProp "Window end ms for filmstrip extraction"),
       ("stepIndex", numProp "Extract filmstrip centered on a specific recorded stepIndex"),
       ("frames", numProp "Number of frames in filmstrip (default 6)"),
       ("cols", numProp "Grid columns in filmstrip (default 3)")] [],
    mkTool "compare_motion" "Align two recorded traces (`beforeTraceDir` vs `afterTraceDir`) on a trigger step, render a side-by-side comparison MP4 + comparison filmstrip PNG (returned inline), and compute duration/CLS/jank/error deltas."
      [("beforeTraceDir", strProp "Path to Before trace directory"),
       ("afterTraceDir", strProp "Path to After trace directory"),
       ("outputDir", strProp "Directory for side-by-side video, filmstrip, and motion-diff.json"),
       ("stepIndex", numProp "Optional step index to align t=0 on both recordings")] ["beforeTraceDir", "afterTraceDir", "outputDir"],
    mkTool "assert_trace" "Deterministically compare a current trace against a clean baseline trace, failing on any new console errors, new failed requests, or new motion/jank regressions (plus reporting slow/duplicate N+1 warnings)."
      [("baselineTraceDir", strProp "Path to clean baseline trace directory"),
       ("currentTraceDir", strProp "Path to current trace directory (defaults to active trace)"),
       ("slowThresholdMs", numProp "Slow request threshold in ms (default 1500)")] ["baselineTraceDir"],
    mkTool "explore_personas" "Run isolated multi-persona state-graph exploration (e.g. anonymous vs member vs admin) using secret-safe storage states, sessions, $ENV_VAR headers/cookies, or login steps; produces a Cross-Persona Access Matrix and verified RBAC Leak Audit."
      [("target", strProp "Target base URL"),
       ("outputDir", strProp "Output directory for personas/* and persona-matrix.json"),
       ("personas", Json.mkObj [("type", toJson "array"), ("description", toJson "Array of PersonaSpec objects {id, role, authKind?, storageStatePath?, sessionName?, headers?, cookies?, loginSteps?, startTarget?, allowedPatterns?, forbiddenPatterns?}")]),
       ("personasFile", strProp "Alternative JSON file path containing personas array"),
       ("platform", strProp "web | electron | http (default web)"),
       ("sourceDir", strProp "Optional source directory for coverage & code links"),
       ("maxDepth", numProp "Max BFS depth per persona (default 2)"),
       ("maxStates", numProp "Max states per persona (default 35)"),
       ("maxSteps", numProp "Max steps per persona (default 60)"),
       ("cdp", strProp "Optional Chrome/Electron CDP URL")] ["target"],
    mkTool "diff_personas" "Compute an offline Cross-Persona Access Matrix and verified RBAC Leak Audit across already-explored persona output directories."
      [("personas", Json.mkObj [("type", toJson "array"), ("description", toJson "Array of {id, role?, outputDir, allowedPatterns?, forbiddenPatterns?}")]),
       ("target", strProp "Optional label/target URL"),
       ("platform", strProp "web | electron | http")] ["personas"]
  ]

private def promptsManifest : Json :=
  Json.arr #[
    Json.mkObj [
      ("name", toJson "qa_audit_app"),
      ("description", toJson "Run a full deterministic Lean 4 QA audit across an app, verify coverage against static inventory, inspect topology/dead-ends, and review screenshots."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "target"), ("description", toJson "Start URL, WS URL, CLI/TUI/MCP command, or Rune scene"), ("required", toJson true)],
        Json.mkObj [("name", toJson "sourceDir"), ("description", toJson "Local repository source path"), ("required", toJson true)],
        Json.mkObj [("name", toJson "platform"), ("description", toJson "web | electron | desktop | mobile | cli | tui | http | ws | mcp"), ("required", toJson false)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "code_impact_qa"),
      ("description", toJson "Trace edited source files to every impacted UI/protocol state and compute the exact shortest verified replay paths to re-test."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "outputDir"), ("description", toJson "Explored output directory"), ("required", toJson true)],
        Json.mkObj [("name", toJson "sourceDir"), ("description", toJson "Local repository source path"), ("required", toJson true)],
        Json.mkObj [("name", toJson "changedPaths"), ("description", toJson "Comma-separated changed file paths"), ("required", toJson true)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "debug_motion_and_logs"),
      ("description", toJson "Record a 60fps Causal Trace (video + filmstrip + slow-mo + HAR + console + CLS/jank telemetry) along a flow and inspect anomalies."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "target"), ("description", toJson "App URL or target"), ("required", toJson true)],
        Json.mkObj [("name", toJson "outputDir"), ("description", toJson "Trace output directory"), ("required", toJson false)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "audit_rbac_personas"),
      ("description", toJson "Explore an app across multiple authenticated personas (e.g. anon, member, admin) and audit RBAC leaks and exclusive UI controls."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "target"), ("description", toJson "App URL"), ("required", toJson true)],
        Json.mkObj [("name", toJson "personasFile"), ("description", toJson "Path to personas JSON config"), ("required", toJson true)]
      ])
    ]
  ]

private def getPromptMessages (name : String) (args : Json) : Except (Int × String) Json :=
  let getArg (k d : String) := (args.getObjVal? k).bind Json.getStr? |>.toOption |>.getD d
  match name with
  | "qa_audit_app" =>
      let target := getArg "target" "http://127.0.0.1:3000"
      let src := getArg "sourceDir" "."
      let plat := getArg "platform" "web"
      let text :=
        s!"Perform a deterministic Lean 4 QA audit of `{target}` (platform `{plat}`, source `{src}`):\n" ++
        "1. Call `explore_app` with `target`, `sourceDir`, and `platform` (this binds the active session workspace).\n" ++
        "2. Call `get_qa_checklist` and `analyze_topology` to verify zero errors, zero uncovered static targets, and check dead-end states.\n" ++
        "3. Call `get_screen` on key discovered states to visually inspect screenshots and replay paths.\n" ++
        "4. Report any uncovered routes, runtime errors, orphan components, or dead-end states with exact replay paths."
      .ok (Json.mkObj [
        ("description", toJson "Deterministic Lean 4 QA audit workflow"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "code_impact_qa" =>
      let outDir := getArg "outputDir" "flowshot-output"
      let src := getArg "sourceDir" "."
      let changed := getArg "changedPaths" ""
      let text :=
        s!"Run change-impact QA for `{changed}` in `{src}` against `{outDir}`:\n" ++
        "1. Call `open_workspace` with `outputDir` and `sourceDir`.\n" ++
        "2. Call `get_code_impact` with `changedPaths`.\n" ++
        "3. For each impacted state, call `find_path` and `get_screen` to inspect the affected state and exact replay sequence.\n" ++
        "4. Summarize the minimal regression verification plan."
      .ok (Json.mkObj [
        ("description", toJson "Verified code change-impact QA workflow"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "debug_motion_and_logs" =>
      let target := getArg "target" "http://127.0.0.1:3000"
      let outDir := getArg "outputDir" "flowshot-trace"
      let text :=
        s!"Record and debug motion, network, and console telemetry for `{target}` (output `{outDir}`):\n" ++
        "1. Call `record_flow` with `fps: 60`, `cursor: true`, `filmstrip: true`, `slowMo: \"0.25\"`, `har: true`, `motionTelemetry: true`.\n" ++
        "2. Inspect the returned inline filmstrip PNG and `motionAudit` / `anomalies`.\n" ++
        "3. Call `inspect_trace` with `section: \"network\"` (`failedOnly: true`) and `section: \"console\"` (`level: \"error\"`) plus `section: \"bugs\"`.\n" ++
        "4. Use `extract_frames` on any suspect `stepIndex` or timestamp `atMs` to inspect individual frames."
      .ok (Json.mkObj [
        ("description", toJson "Motion, network, and console Causal Trace debugging workflow"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "audit_rbac_personas" =>
      let target := getArg "target" "http://127.0.0.1:3000"
      let pf := getArg "personasFile" "personas.json"
      let text :=
        s!"Run a multi-persona RBAC & state-matrix audit on `{target}` using `{pf}`:\n" ++
        "1. Call `explore_personas` with `target` and `personasFile`.\n" ++
        "2. Inspect every `forbidden_leak` and `missing_expected` finding along with exact replay paths.\n" ++
        "3. Review `locationRows` to confirm privileged routes and controls are strictly isolated."
      .ok (Json.mkObj [
        ("description", toJson "Multi-persona authenticated flow & RBAC audit workflow"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | other => .error (-32602, s!"Unknown prompt: {other}")

private def getOptStr (args : Json) (key : String) : Option String :=
  (args.getObjVal? key).bind Json.getStr? |>.toOption

private def getStrArray (args : Json) (key : String) : List String :=
  match (args.getObjVal? key).bind Json.getArr? with
  | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
  | .error _ => []

private def dispatchToolCall (ctx : EngineContext) (name : String) (args : Json) : IO Json := do
  try
    let outDir? := getOptStr args "outputDir"
    let srcDir? := getOptStr args "sourceDir"
    match name with
    | "open_workspace" =>
        let outDir ← match outDir? with
          | some s => pure s | none => throw (IO.userError "Missing required `outputDir`")
        let summary ← openWorkspace ctx outDir srcDir?
        pure (okToolResult summary.pretty)
    | "find_path" =>
        let toQ ← match getOptStr args "to" with
          | some s => pure s | none => throw (IO.userError "Missing required `to`")
        let (_, payload) ← queryPath ctx {
          outDir?, fromQ := (getOptStr args "from").getD "", toQ,
          maxDepth? := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption
        }
        pure (okToolResult payload.pretty)
    | "find_all_paths" =>
        let toQ ← match getOptStr args "to" with
          | some s => pure s | none => throw (IO.userError "Missing required `to`")
        let (_, payload) ← queryPath ctx {
          outDir?, fromQ := (getOptStr args "from").getD "", toQ, allMode := true,
          maxDepth? := some ((args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 8),
          maxPaths := (args.getObjVal? "maxPaths").bind Json.getNat? |>.toOption |>.getD 16
        }
        pure (okToolResult payload.pretty)
    | "find_constrained_path" =>
        let toQ ← match getOptStr args "to" with
          | some s => pure s | none => throw (IO.userError "Missing required `to`")
        let (_, payload) ← queryPath ctx {
          outDir?, fromQ := (getOptStr args "from").getD "", toQ,
          mustQs := getStrArray args "mustVisit",
          avoidQs := getStrArray args "avoidStates",
          avoidActions := getStrArray args "avoidActions"
        }
        pure (okToolResult payload.pretty)
    | "analyze_topology" =>
        let topo ← queryTopology ctx outDir? ((getOptStr args "start").getD "")
        pure (okToolResult (toJson topo).pretty)
    | "get_screen" =>
        let query ← match getOptStr args "stateId" with
          | some s => pure s | none => throw (IO.userError "Missing required `stateId`")
        let includeImg := (args.getObjVal? "includeImage").bind Json.getBool? |>.toOption |>.getD true
        let det ← queryScreen ctx outDir? query includeImg
        let metaObj := Json.mkObj [
          ("state", toJson det.state),
          ("incomingTransitions", toJson det.incoming),
          ("outgoingTransitions", toJson det.outgoing),
          ("screenshotPath", match det.screenshotPath with | some p => toJson p | none => Json.null),
          ("textCapture", match det.textCapture with | some t => toJson t | none => Json.null)
        ]
        let mut items : Array Json := #[Json.mkObj [("type", toJson "text"), ("text", toJson metaObj.pretty)]]
        if let some b64 := det.screenshotBase64 then
          items := items.push (Json.mkObj [
            ("type", toJson "image"), ("data", toJson b64), ("mimeType", toJson "image/png")
          ])
        pure (okToolContent items)
    | "audit_coverage" =>
        let report ← queryCoverage ctx outDir? srcDir? ((getOptStr args "platform").getD "web")
        pure (okToolResult (toJson report).pretty)
    | "link_code" =>
        let (_, linkRep) ← queryCodeLinks ctx outDir? srcDir? true
        pure (okToolResult (toJson linkRep).pretty)
    | "analyze_code" =>
        let srcDir ← resolveSourceDir ctx srcDir?
        let mode := (getOptStr args "mode").getD "code"
        let level := (args.getObjVal? "level").bind Json.getNat? |>.toOption |>.getD 0
        let focus? := getOptStr args "focusId"
        let fmt := (getOptStr args "format").getD "mermaid"
        let ir ← getOrAnalyzeIr ctx srcDir
        if fmt == "ir" then pure (okToolResult (toJson ir).pretty)
        else pure (okToolResult (emitMermaid ir level focus? mode).code)
    | "discover_code_flows" =>
        let opts : FlowDiscoveryOptions := {
          focusSymbol? := getOptStr args "focusSymbol"
          maxCallDepth := (args.getObjVal? "maxCallDepth").bind Json.getNat? |>.toOption |>.getD 6
          maxNodes := (args.getObjVal? "maxNodes").bind Json.getNat? |>.toOption |>.getD 300
          maxPaths := (args.getObjVal? "maxPaths").bind Json.getNat? |>.toOption |>.getD 24
        }
        let report ←
          match srcDir? with
          | some _ => queryCodeFlows ctx srcDir? opts
          | none =>
              match ← ctx.activeSourceDir.get with
              | some _ => queryCodeFlows ctx none opts
              | none =>
                  let outDir ← resolveOutDir ctx outDir?
                  match ← queryCodeFlowsFromOutDir ctx outDir opts with
                  | some r => pure r
                  | none => throw (IO.userError "Missing required `sourceDir` (or explore with `--platform code` / `--source` first)")
        let fmt := (getOptStr args "format").getD "json"
        if fmt == "mermaid" then
          pure (okToolResult (emitAlgorithmMermaid report opts.maxNodes))
        else if fmt == "both" then
          let combined := Json.mkObj [
            ("report", toJson report),
            ("mermaid", toJson (emitAlgorithmMermaid report opts.maxNodes))
          ]
          pure (okToolResult combined.pretty)
        else
          pure (okToolResult (toJson report).pretty)
    | "get_screen_code" =>
        let outDir ← resolveOutDir ctx outDir?
        let (_, linkRep) ← queryCodeLinks ctx outDir? srcDir? false
        match getOptStr args "stateId" with
        | some sid =>
            let bundle ← loadGraphBundle outDir
            let resolved := resolveOrKeep bundle.states sid
            match linkRep.links.find? (fun l => l.stateId == resolved) with
            | some lnk => pure (okToolResult (toJson lnk).pretty)
            | none => pure (errToolResult s!"Screen {sid} not found")
        | none => pure (okToolResult (toJson linkRep).pretty)
    | "get_code_impact" =>
        let impact ← queryCodeImpact ctx outDir? srcDir? (getStrArray args "changedPaths")
        pure (okToolResult (toJson impact).pretty)
    | "get_qa_checklist" =>
        let outDir ← resolveOutDir ctx outDir?
        let raw ← IO.FS.readFile (outDir / "qa-report.json")
        pure (okToolResult raw)
    | "list_screens" =>
        let outDir ← resolveOutDir ctx outDir?
        let raw ← IO.FS.readFile (outDir / "manifest.json")
        pure (okToolResult raw)
    | "get_inventory" =>
        let srcDir ← resolveSourceDir ctx srcDir?
        let plat := (getOptStr args "platform").getD "web"
        let all ← extractStaticInventory srcDir
        pure (okToolResult (toJson (filterInventoryForPlatform all plat)).pretty)
    | "crawl_site" =>
        let url ← match getOptStr args "url" with
          | some s => pure s | none => throw (IO.userError "Missing required `url`")
        let outDir ← resolveOutDir ctx outDir?
        let summary ← runExplore ctx {
          target := url, outDir, sourceDir? := srcDir?.map System.FilePath.mk, platform := "web",
          maxDepth := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 3,
          maxStates := (args.getObjVal? "maxPages").bind Json.getNat? |>.toOption |>.getD 50,
          maxSteps := (args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 120,
          samples := (args.getObjVal? "samples").bind Json.getNat? |>.toOption |>.getD 2,
          templateDedup := true, quiet := true,
          session? := getOptStr args "session", cdp? := getOptStr args "cdp"
        }
        pure (okToolResult (Json.mkObj [
          ("outDir", toJson summary.outDir.toString), ("platform", toJson "web"),
          ("discoveredCount", toJson summary.discoveredCount), ("transitionCount", toJson summary.transitionCount),
          ("stepsExecuted", toJson summary.stepsExecuted), ("errorCount", toJson summary.errorCount),
          ("budgetExhausted", toJson summary.budgetExhausted),
          ("mappedScreens", toJson summary.mappedScreens), ("orphanComponents", toJson summary.orphanComponents)
        ]).pretty)
    | "record_flow" =>
        let parseMockRoutes : List MockRouteRule :=
          match (args.getObjVal? "mockRoutes").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap fun item =>
              match (item.getObjVal? "urlPattern").bind Json.getStr? with
              | .ok pat =>
                  some {
                    urlPattern := pat
                    abort := (item.getObjVal? "abort").bind Json.getBool? |>.toOption |>.getD false
                    body := (item.getObjVal? "body").bind Json.getStr? |>.toOption
                  }
              | .error _ => none
          | .error _ => []
        let parseSteps : List Action :=
          match (args.getObjVal? "steps").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
          | .error _ => []
        let persona? : Option PersonaSpec :=
          match args.getObjVal? "persona" with
          | .ok pj => (fromJson? pj).toOption
          | .error _ => none
        let outPath := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-trace")
        let (payload, stripB64?) ← runRecordFlow ctx {
          target := (getOptStr args "target").getD ""
          outDir := outPath
          workspaceDir? := getOptStr args "workspaceDir"
          sourceDir? := srcDir?
          platform := (getOptStr args "platform").getD "web"
          fromQ? := getOptStr args "from"
          toQ? := getOptStr args "to"
          mustQs := getStrArray args "mustVisit"
          avoidQs := getStrArray args "avoidStates"
          steps := parseSteps
          video := (args.getObjVal? "video").bind Json.getBool? |>.toOption |>.getD true
          fps := (args.getObjVal? "fps").bind Json.getNat? |>.toOption |>.getD 30
          cursor := (args.getObjVal? "cursor").bind Json.getBool? |>.toOption |>.getD true
          slowMo? := getOptStr args "slowMo"
          filmstrip := (args.getObjVal? "filmstrip").bind Json.getBool? |>.toOption |>.getD true
          filmstripFrames := (args.getObjVal? "filmstripFrames").bind Json.getNat? |>.toOption |>.getD 6
          clipSteps := (args.getObjVal? "clipSteps").bind Json.getBool? |>.toOption |>.getD true
          har := (args.getObjVal? "har").bind Json.getBool? |>.toOption |>.getD true
          motionTelemetry := (args.getObjVal? "motionTelemetry").bind Json.getBool? |>.toOption |>.getD true
          playbackRate? := getOptStr args "playbackRate"
          reducedMotion := (args.getObjVal? "reducedMotion").bind Json.getBool? |>.toOption |>.getD false
          checkReducedMotion := (args.getObjVal? "checkReducedMotion").bind Json.getBool? |>.toOption |>.getD false
          offline := (args.getObjVal? "offline").bind Json.getBool? |>.toOption |>.getD false
          mockRoutes := parseMockRoutes
          settleMs := (args.getObjVal? "settleMs").bind Json.getNat? |>.toOption |>.getD 300
          session? := getOptStr args "session"
          cdp? := getOptStr args "cdp"
          iosUdid? := getOptStr args "iosUdid"
          androidSerial? := getOptStr args "androidSerial"
          runeBin? := getOptStr args "runeBin"
          scene? := getOptStr args "scene"
          persona?
          baselineTraceDir? := (getOptStr args "baselineTraceDir").map System.FilePath.mk
        }
        let mut items : Array Json := #[Json.mkObj [("type", toJson "text"), ("text", toJson payload.pretty)]]
        if let some b64 := stripB64? then
          items := items.push (Json.mkObj [("type", toJson "image"), ("data", toJson b64), ("mimeType", toJson "image/png")])
        pure (okToolContent items)
    | "record_start" =>
        let res ← runRecordStart ctx {
          target := (getOptStr args "target").getD ""
          outDir := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-trace")
          platform := (getOptStr args "platform").getD "web"
          fps := (args.getObjVal? "fps").bind Json.getNat? |>.toOption |>.getD 30
          cursor := (args.getObjVal? "cursor").bind Json.getBool? |>.toOption |>.getD true
          video := (args.getObjVal? "video").bind Json.getBool? |>.toOption |>.getD true
          har := (args.getObjVal? "har").bind Json.getBool? |>.toOption |>.getD true
          slowMo? := getOptStr args "slowMo"
          playbackRate? := getOptStr args "playbackRate"
          reducedMotion := (args.getObjVal? "reducedMotion").bind Json.getBool? |>.toOption |>.getD false
          offline := (args.getObjVal? "offline").bind Json.getBool? |>.toOption |>.getD false
          session? := getOptStr args "session"
          cdp? := getOptStr args "cdp"
          iosUdid? := getOptStr args "iosUdid"
          androidSerial? := getOptStr args "androidSerial"
        }
        pure (okToolResult res.pretty)
    | "record_mark" =>
        let label ← match getOptStr args "label" with
          | some s => pure s | none => throw (IO.userError "Missing required `label`")
        let act? : Option Action := match args.getObjVal? "action" with
          | .ok aj => (fromJson? aj).toOption
          | .error _ => none
        let settle := (args.getObjVal? "settleMs").bind Json.getNat? |>.toOption |>.getD 150
        let mk ← runRecordMark ctx label act? settle
        pure (okToolResult mk.pretty)
    | "record_stop" =>
        let (payload, stripB64?) ← runRecordStop ctx ((getOptStr args "baselineTraceDir").map System.FilePath.mk)
        let mut items : Array Json := #[Json.mkObj [("type", toJson "text"), ("text", toJson payload.pretty)]]
        if let some b64 := stripB64? then
          items := items.push (Json.mkObj [("type", toJson "image"), ("data", toJson b64), ("mimeType", toJson "image/png")])
        pure (okToolContent items)
    | "inspect_trace" =>
        let res ← queryTrace ctx {
          traceDir? := (getOptStr args "traceDir").orElse (fun _ => outDir?)
          sectionName := (getOptStr args "section").getD "summary"
          status? := getOptStr args "status"
          method? := getOptStr args "method"
          url? := getOptStr args "url"
          failedOnly := (args.getObjVal? "failedOnly").bind Json.getBool? |>.toOption |>.getD false
          level? := getOptStr args "level"
          text? := getOptStr args "text"
          stepIndex? := (args.getObjVal? "stepIndex").bind Json.getNat? |>.toOption
          limit := (args.getObjVal? "limit").bind Json.getNat? |>.toOption |>.getD 100
        }
        pure (okToolResult res.pretty)
    | "extract_frames" =>
        let targetPath ← match getOptStr args "traceDir" with
          | some s => pure (System.FilePath.mk s)
          | none => resolveTraceTargetDir ctx none
        let extr ← extractTraceFrames targetPath none
          ((args.getObjVal? "atMs").bind Json.getNat? |>.toOption)
          ((args.getObjVal? "startMs").bind Json.getNat? |>.toOption)
          ((args.getObjVal? "endMs").bind Json.getNat? |>.toOption)
          ((args.getObjVal? "stepIndex").bind Json.getNat? |>.toOption)
          ((args.getObjVal? "frames").bind Json.getNat? |>.toOption |>.getD 6)
          ((args.getObjVal? "cols").bind Json.getNat? |>.toOption |>.getD 3)
        let metaObj := Json.mkObj [("imagePath", toJson extr.imagePath.toString), ("mode", toJson extr.mode)]
        pure (okToolContent #[
          Json.mkObj [("type", toJson "text"), ("text", toJson metaObj.pretty)],
          Json.mkObj [("type", toJson "image"), ("data", toJson extr.imageBase64), ("mimeType", toJson "image/png")]
        ])
    | "compare_motion" =>
        let bDir ← match getOptStr args "beforeTraceDir" with
          | some s => pure (System.FilePath.mk s) | none => throw (IO.userError "Missing required `beforeTraceDir`")
        let aDir ← match getOptStr args "afterTraceDir" with
          | some s => pure (System.FilePath.mk s) | none => throw (IO.userError "Missing required `afterTraceDir`")
        let oDir ← match getOptStr args "outputDir" with
          | some s => pure (System.FilePath.mk s) | none => throw (IO.userError "Missing required `outputDir`")
        let (rep, stripB64?) ← compareMotionTraces bDir aDir oDir ((args.getObjVal? "stepIndex").bind Json.getNat? |>.toOption)
        let mut items : Array Json := #[Json.mkObj [("type", toJson "text"), ("text", toJson rep.pretty)]]
        if let some b64 := stripB64? then
          items := items.push (Json.mkObj [("type", toJson "image"), ("data", toJson b64), ("mimeType", toJson "image/png")])
        pure (okToolContent items)
    | "assert_trace" =>
        let bDir ← match getOptStr args "baselineTraceDir" with
          | some s => pure (System.FilePath.mk s) | none => throw (IO.userError "Missing required `baselineTraceDir`")
        let cDir ← match getOptStr args "currentTraceDir" with
          | some s => pure (System.FilePath.mk s)
          | none => resolveTraceTargetDir ctx none
        let slowMs := (args.getObjVal? "slowThresholdMs").bind Json.getNat? |>.toOption |>.getD 1500
        let diff ← queryAssertTrace bDir cDir slowMs
        pure (okToolResult (toJson diff).pretty)
    | "explore_personas" =>
        let target ← match getOptStr args "target" with
          | some s => pure s | none => throw (IO.userError "Missing required `target`")
        let outDir := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-personas")
        let personas : List PersonaSpec ←
          match getOptStr args "personasFile" with
          | some pf => loadPersonasFile (System.FilePath.mk pf)
          | none =>
              match (args.getObjVal? "personas").bind Json.getArr? with
              | .ok arr => arr.toList.mapM fun item =>
                  match fromJson? item with
                  | .ok p => pure p
                  | .error e => throw (IO.userError s!"Invalid PersonaSpec: {e}")
              | .error _ => throw (IO.userError "Provide either `personas` array or `personasFile`")
        let matrix ← runExplorePersonas ctx target personas outDir
          ((getOptStr args "platform").getD "web")
          (srcDir?.map System.FilePath.mk)
          ((args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 2)
          ((args.getObjVal? "maxStates").bind Json.getNat? |>.toOption |>.getD 35)
          ((args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 60)
          (getOptStr args "cdp") true
        pure (okToolResult (toJson matrix).pretty)
    | "diff_personas" =>
        let entries : List (PersonaSpec × System.FilePath) ←
          match (args.getObjVal? "personas").bind Json.getArr? with
          | .ok arr => arr.toList.mapM fun item => do
              let sp ← match fromJson? item with
                | .ok p => pure p
                | .error e => throw (IO.userError s!"Invalid persona entry: {e}")
              let dirStr ← match (item.getObjVal? "outputDir").bind Json.getStr? with
                | .ok d => pure d
                | .error _ => throw (IO.userError s!"Persona `{sp.id}` missing `outputDir`")
              pure (sp, System.FilePath.mk dirStr)
          | .error _ => throw (IO.userError "Missing required `personas` array")
        let matrix ← diffExploredPersonas entries ((getOptStr args "target").getD "") ((getOptStr args "platform").getD "web")
        pure (okToolResult (toJson matrix).pretty)
    | "explore_app" =>
        let target ← match getOptStr args "target" with
          | some s => pure s | none => throw (IO.userError "Missing required `target`")
        let outDir ← resolveOutDir ctx outDir?
        let summary ← runExplore ctx {
          target, outDir, sourceDir? := srcDir?.map System.FilePath.mk,
          platform := (getOptStr args "platform").getD "web",
          maxDepth := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 2,
          maxStates := (args.getObjVal? "maxStates").bind Json.getNat? |>.toOption |>.getD 45,
          maxSteps := (args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 80,
          quiet := true,
          session? := getOptStr args "session", cdp? := getOptStr args "cdp",
          runeBin? := getOptStr args "runeBin", scene? := getOptStr args "scene",
          theme := (getOptStr args "theme").getD "dark", size := (getOptStr args "size").getD "1280x800",
          agentDeviceBin? := getOptStr args "agentDeviceBin",
          driverCmd? := getOptStr args "driverCmd", driverArgs := (getStrArray args "driverArgs").toArray,
          extraArgs := (getStrArray args "extraArgs").toArray, wsMessages := getStrArray args "wsMessages",
          seedFile? := (getOptStr args "seedFile").map System.FilePath.mk,
          focusSymbol? := getOptStr args "focusSymbol"
        }
        pure (okToolResult (Json.mkObj [
          ("outDir", toJson summary.outDir.toString), ("platform", toJson summary.platform),
          ("discoveredCount", toJson summary.discoveredCount), ("transitionCount", toJson summary.transitionCount),
          ("stepsExecuted", toJson summary.stepsExecuted), ("errorCount", toJson summary.errorCount),
          ("complete", toJson summary.complete), ("budgetExhausted", toJson summary.budgetExhausted),
          ("mappedScreens", toJson summary.mappedScreens), ("orphanComponents", toJson summary.orphanComponents)
        ]).pretty)
    | other => pure (errToolResult s!"Unknown tool: {other}")
  catch err =>
    pure (errToolResult (toString err))

/-- Handle a single MCP JSON-RPC 2.0 message against `ctx` (shared by stdio `flowshot mcp`
    and Streamable HTTP `POST /mcp`). When `readOnlyMode := true`, command-spawning and
    filesystem-writing tools are disabled to eliminate local-HTTP CSRF/RCE exposure. -/
def handleJsonRpcMessage (ctx : EngineContext) (req : Json) (readOnlyMode : Bool := false) : IO (Option Json) := do
  match req with
  | .obj _ => pure ()
  | _ =>
      return some (Json.mkObj [
        ("jsonrpc", toJson "2.0"), ("id", Json.null),
        ("error", Json.mkObj [("code", toJson (-32600 : Int)), ("message", toJson "Invalid Request: expected JSON object")])
      ])
  let id? := (req.getObjVal? "id").toOption
  let method? := (req.getObjVal? "method").bind Json.getStr? |>.toOption
  match method? with
  | none =>
      return some (Json.mkObj [
        ("jsonrpc", toJson "2.0"), ("id", id?.getD Json.null),
        ("error", Json.mkObj [("code", toJson (-32600 : Int)), ("message", toJson "Invalid Request: missing string method")])
      ])
  | some method =>
      if method.startsWith "notifications/" || id?.isNone then
        return none
      let respBody : Except (Int × String) Json ←
        match method with
        | "initialize" =>
            pure (.ok (Json.mkObj [
              ("protocolVersion", toJson "2024-11-05"),
              ("serverInfo", Json.mkObj [("name", toJson "flowshot"), ("version", toJson "0.3.0")]),
              ("capabilities", Json.mkObj [
                ("tools", Json.mkObj []),
                ("prompts", Json.mkObj [])
              ])
            ]))
        | "ping" => pure (.ok (Json.mkObj []))
        | "tools/list" =>
            if readOnlyMode then
              let filtered :=
                match toolsManifest with
                | .arr xs => Json.arr (xs.filter fun t =>
                    let nm := (t.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
                    readOnlyHttpTools.contains nm)
                | other => other
              pure (.ok (Json.mkObj [("tools", filtered)]))
            else
              pure (.ok (Json.mkObj [("tools", toolsManifest)]))
        | "tools/call" =>
            let params := (req.getObjVal? "params").toOption.getD (Json.mkObj [])
            let tname := (params.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
            let targs := (params.getObjVal? "arguments").toOption.getD (Json.mkObj [])
            if readOnlyMode && !readOnlyHttpTools.contains tname then
              pure (.error (-32601, s!"Tool `{tname}` is disabled on HTTP /mcp (use local stdio `flowshot mcp`)"))
            else if readOnlyMode && hasForbiddenHttpPathOverride targs then
              pure (.error (-32602, "Directory path overrides are disabled on HTTP /mcp; queries are pinned to the active workspace"))
            else
              let result ← dispatchToolCall ctx tname targs
              pure (.ok result)
        | "prompts/list" => pure (.ok (Json.mkObj [("prompts", promptsManifest)]))
        | "prompts/get" =>
            let params := (req.getObjVal? "params").toOption.getD (Json.mkObj [])
            let pname := (params.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
            let pargs := (params.getObjVal? "arguments").toOption.getD (Json.mkObj [])
            pure (getPromptMessages pname pargs)
        | other => pure (.error (-32601, s!"Method not found: {other}"))
      let idVal := id?.getD Json.null
      match respBody with
      | .ok res =>
          pure (some (Json.mkObj [("jsonrpc", toJson "2.0"), ("id", idVal), ("result", res)]))
      | .error (code, msg) =>
          pure (some (Json.mkObj [
            ("jsonrpc", toJson "2.0"), ("id", idVal),
            ("error", Json.mkObj [("code", toJson code), ("message", toJson msg)])
          ]))

/-- Run the native Lean 4 MCP stdio JSON-RPC 2.0 server (`flowshot mcp`).
    Ensures any active live recording is stopped cleanly on EOF so no browser or mobile
    recorder processes leak if the MCP client disconnects mid-session. -/
partial def runMcpServer : IO UInt32 := do
  let ctx ← createContext
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let rec loop : IO UInt32 := do
    let line ← stdin.getLine
    if line.isEmpty then
      if (← ctx.activeRecording.get).isSome then
        let _ ← try runRecordStop ctx none catch _ => pure (Json.null, none)
      pure 0
    else
      let trimmed := line.trimAscii.toString
      if trimmed.isEmpty then loop
      else
        match Json.parse trimmed with
        | .error e =>
            let errObj := Json.mkObj [
              ("jsonrpc", toJson "2.0"), ("id", Json.null),
              ("error", Json.mkObj [("code", toJson (-32700 : Int)), ("message", toJson s!"Parse error: {e}")])
            ]
            stdout.putStrLn errObj.compress; stdout.flush
            loop
        | .ok j =>
            if let some resp ← handleJsonRpcMessage ctx j false then
              stdout.putStrLn resp.compress; stdout.flush
            loop
  loop

end Flowshot.Runtime.Mcp
