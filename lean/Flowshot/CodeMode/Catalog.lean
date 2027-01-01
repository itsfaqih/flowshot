import Lean.Data.Json

namespace Flowshot.CodeMode

open Lean (Json ToJson toJson)

/-- Kind of a single operation parameter, used for argument validation and TypeScript emission. -/
inductive ParamKind
  | string
  | nat
  | bool
  | stringArray
  | json
  deriving Repr, DecidableEq, Inhabited

/-- Whether a parameter is an ordinary argument or a filesystem path override pinned on HTTP. -/
inductive ParamRole
  | ordinary
  | pathOverride
  deriving Repr, DecidableEq, Inhabited

/-- Whether an operation only reads, mutates local state, or spawns external processes. -/
inductive AccessKind
  | readOnly
  | mutates
  | spawns
  deriving Repr, DecidableEq, Inhabited

/-- Whether an operation is safe to expose on the read-only HTTP /mcp transport. -/
inductive HttpPolicy
  | allowed
  | localOnly
  deriving Repr, DecidableEq, Inhabited

structure ParamSpec where
  name : String
  kind : ParamKind
  required : Bool := false
  doc : String
  role : ParamRole := .ordinary
  deriving Repr, DecidableEq, Inhabited

structure OperationMeta where
  name : String
  category : String
  summary : String
  params : List ParamSpec
  access : AccessKind
  http : HttpPolicy
  returnsImage : Bool := false
  deriving Repr, DecidableEq, Inhabited

private def strP (name doc : String) (required : Bool := false) (role : ParamRole := .ordinary) : ParamSpec :=
  { name := name, kind := .string, required := required, doc := doc, role := role }

private def pathP (name doc : String) (required : Bool := false) : ParamSpec :=
  { name := name, kind := .string, required := required, doc := doc, role := .pathOverride }

private def natP (name doc : String) (required : Bool := false) : ParamSpec :=
  { name := name, kind := .nat, required := required, doc := doc }

private def boolP (name doc : String) (required : Bool := false) : ParamSpec :=
  { name := name, kind := .bool, required := required, doc := doc }

private def arrP (name doc : String) (required : Bool := false) : ParamSpec :=
  { name := name, kind := .stringArray, required := required, doc := doc }

private def jsonP (name doc : String) (required : Bool := false) : ParamSpec :=
  { name := name, kind := .json, required := required, doc := doc }

/-- How a page is opened and what is left alone in it, for the operations that drive a web page. -/
private def webPs : List ParamSpec := [
  strP "theme" "Color scheme: light | dark (for desktop: the Rune theme)",
  strP "size" "Viewport WxH (default 1280x800)",
  pathP "initScript" "Optional JavaScript file that runs before the page's own scripts on every load",
  pathP "storageState" "Optional storage state file (cookies and localStorage) to start from",
  natP "settleTimeoutMs" "Longest wait for a page to stop changing (default 10000)",
  arrP "exclude" "Leave alone controls and links whose name or target contains one of these",
  strP "excludeWithin" "Leave alone everything inside the region this CSS selector matches"
]

private def reducedMotionP : ParamSpec :=
  boolP "reducedMotion" "Emulate prefers-reduced-motion: reduce (default false)"

private def resetCmdP : ParamSpec :=
  strP "resetCmd" "Shell command that puts the app's own data back (server database, files) before each replay"

private def stepDoc : String :=
  "{kind, role?, name?, target?, value?}. kind: navigate | click | fill | press | hover | scroll | wait | " ++
  "submit_form | offline | online | reload | mark. click needs role + name (role defaults to button) or a CSS target; " ++
  "fill needs name (the field's label) or a CSS target, plus value; navigate needs target. " ++
  "A step that names nothing to act on is an error"

/-- Single source of truth for all 27 flowshot operations exposed through Code Mode MCP. -/
def catalogOps : List OperationMeta := [
  {
    name := "open_workspace"
    category := "workspace"
    summary := "Bind an active crawl output directory (and optional source directory) for this MCP session so subsequent path/screen/code tools omit repeated paths and share cached IR."
    params := [
      pathP "outputDir" "Crawl/explore output directory" (required := true),
      pathP "sourceDir" "Optional source repository directory"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "explore_app"
    category := "explore"
    summary := "Run the Lean 4 verified BFS state-graph explorer across web, electron, desktop (Rune/driver-cmd), mobile, cli, tui, http, ws, mcp, or static code (codeflow algorithm discovery) apps, and set the active workspace."
    params := [
      strP "target" "Start URL, WS URL, CLI/TUI/MCP command, Rune scene name, or source directory (for platform: code)" (required := true),
      pathP "outputDir" "Output directory (default: flowshot-output)",
      pathP "sourceDir" "Optional source directory for static coverage diff & 17-language code linking",
      strP "platform" "web | electron | desktop | mobile | ios | android | cli | tui | http | ws | mcp | code",
      strP "focusSymbol" "Optional focus symbol/function name when platform is code",
      natP "maxDepth" "Max BFS depth (default 2)",
      natP "maxStates" "Max states (default 45)",
      natP "maxSteps" "Max steps (default 80)",
      strP "session" "Optional persistent Chromium profile session name (for signed-in web apps)",
      strP "cdp" "Optional Chrome/Electron DevTools WebSocket URL",
      strP "runeBin" "Optional Anomaly Rune desktop binary path",
      strP "scene" "Optional Rune scene name (or 'all' for multi-scene discovery)",
      strP "iosUdid" "Optional iOS Simulator UDID (or 'booted') for mobile/ios exploration",
      strP "androidSerial" "Optional Android Emulator/device serial for mobile/android exploration",
      strP "driverCmd" "Optional external JSON-stdio driver binary (custom native drivers)",
      arrP "driverArgs" "Optional arguments for driverCmd",
      arrP "extraArgs" "Optional arguments for cli/tui/mcp target commands",
      arrP "wsMessages" "Optional seed JSON frames for ws platform",
      strP "seedFile" "Optional flowshot.seed.json path",
      reducedMotionP, resetCmdP
    ] ++ webPs
    access := .spawns
    http := .localOnly
  },
  {
    name := "crawl_site"
    category := "explore"
    summary := "Run a template-deduplicated web crawl keeping one screenshot per layout template and recording matched example URLs."
    params := [
      strP "url" "Start URL to crawl" (required := true),
      pathP "outputDir" "Output directory (default: flowshot-output)",
      pathP "sourceDir" "Optional source directory for code linking",
      natP "maxDepth" "Max link depth (default 3)",
      natP "maxPages" "Max distinct page loads (default 50)",
      natP "maxSteps" "Max total steps (default 120)",
      natP "samples" "Samples loaded per URL pattern before matching without visit (default 2)",
      strP "session" "Optional persistent Chromium profile session name",
      strP "cdp" "Optional Chrome DevTools WebSocket URL",
      reducedMotionP, resetCmdP
    ] ++ webPs
    access := .spawns
    http := .localOnly
  },
  {
    name := "find_path"
    category := "graph"
    summary := "Compute the Lean 4 verified shortest transition path between two states (by state ID, location, or title). Uses active workspace if outputDir is omitted."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      strP "from" "Start state ID, location, or title (defaults to initial state)",
      strP "to" "Goal state ID, location, or title" (required := true),
      natP "maxDepth" "Optional max hops"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "find_all_paths"
    category := "graph"
    summary := "Enumerate all Lean 4 verified acyclic simple transition paths between two states."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      strP "from" "Start state ID, location, or title (defaults to initial state)",
      strP "to" "Goal state ID, location, or title" (required := true),
      natP "maxDepth" "Optional max hops (default 8)",
      natP "maxPaths" "Optional max paths returned (default 16)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "find_constrained_path"
    category := "graph"
    summary := "Find a Lean 4 verified path passing through required waypoints while avoiding forbidden states or actions."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      strP "from" "Start state ID, location, or title",
      strP "to" "Goal state ID, location, or title" (required := true),
      arrP "mustVisit" "Ordered checkpoint states to visit",
      arrP "avoidStates" "States to avoid",
      arrP "avoidActions" "Action substrings to avoid"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "analyze_topology"
    category := "graph"
    summary := "Compute Lean 4 verified graph topology: reachability partition, dead-ends, cycle witnesses, eccentricity, and terminal journeys."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      strP "start" "Optional start state ID/location (defaults to initial state)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "list_screens"
    category := "screens"
    summary := "List all discovered screens from manifest.json in an output directory."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "get_screen"
    category := "screens"
    summary := "Fetch a specific screen/state by ID, location, or title — returns metadata, transitions, optional text capture, and inline PNG screenshot."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      strP "stateId" "Screen/state ID, location, or title query" (required := true),
      boolP "includeImage" "Include inline base64 PNG image content block (default true)"
    ]
    access := .readOnly
    http := .allowed
    returnsImage := true
  },
  {
    name := "get_qa_checklist"
    category := "screens"
    summary := "Read the Lean 4 verified QA checklist, transitions, errors, and coverage report from qa-report.json. With a source directory, its coverage is checked against that source; `coverageSource` says which source was used."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      pathP "sourceDir" "Optional source code directory to check coverage against (defaults to active workspace)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "audit_coverage"
    category := "code"
    summary := "Run an offline Lean 4 static-vs-dynamic coverage audit comparing discovered states against source routes/scenes/endpoints."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      pathP "sourceDir" "Optional source code directory (defaults to active workspace)",
      strP "platform" "web | electron | mobile | desktop | cli | tui | http | ws | mcp"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "get_inventory"
    category := "code"
    summary := "Extract static routes, screens, scenes, CLI commands, HTTP/WS endpoints, and MCP tools from a local repository."
    params := [
      pathP "sourceDir" "Optional source code directory (defaults to active workspace)",
      strP "platform" "web | electron | mobile | desktop | cli | tui | http | ws | mcp"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "analyze_code"
    category := "code"
    summary := "Deterministically analyze source code across 17 languages (cached per session) and return Mermaid diagram (including inter-procedural algorithm mode) or Codeflow IR."
    params := [
      pathP "sourceDir" "Optional directory to analyze (defaults to active workspace)",
      strP "mode" "code | components | data | algorithm | flows",
      natP "level" "0 | 1 | 2",
      strP "focusId" "Optional focus node ID or symbol name",
      strP "format" "mermaid | ir"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "discover_code_flows"
    category := "code"
    summary := "Automatically discover the complete inter-procedural algorithm graph, static finite state machines (switch/match/reducer/state-setter transitions), end-to-end execution paths, error/throw paths, dead/unreachable CFG blocks, cycle witnesses, and cyclomatic complexity across all 17 languages."
    params := [
      pathP "sourceDir" "Optional source directory to analyze (defaults to active workspace)",
      strP "focusSymbol" "Optional function/method/class name or file substring to start discovery from",
      natP "maxCallDepth" "Max inter-procedural call stitching depth (default 6)",
      natP "maxNodes" "Max algorithm CFG nodes to include (default 300)",
      natP "maxPaths" "Max execution/error paths to enumerate (default 24)",
      strP "format" "json | mermaid | both (default json)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "link_code"
    category := "code"
    summary := "Link discovered screens/states to source modules & components across 17 languages and persist code-graph.json."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      pathP "sourceDir" "Optional source code directory (defaults to active workspace)"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "get_screen_code"
    category := "code"
    summary := "Compute Lean 4 verified screen-to-code links (entry modules, reachable components, orphan components)."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      pathP "sourceDir" "Optional source code directory (defaults to active workspace)",
      strP "stateId" "Optional specific screen/state ID"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "get_code_impact"
    category := "code"
    summary := "Compute Lean 4 verified UI/API/CLI/TUI/WS/MCP states and deterministic replay paths impacted by changed source files."
    params := [
      pathP "outputDir" "Optional crawl/explore output directory (defaults to active workspace)",
      pathP "sourceDir" "Optional source code directory (defaults to active workspace)",
      arrP "changedPaths" "Changed file paths" (required := true)
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "record_flow"
    category := "trace"
    summary := "Record a synchronized Causal Trace (30/60fps video, filmstrip PNG, slow-mo 0.25x/0.5x, secret-redacted network/HAR, console/pageerrors, WS/SSE frames, WAAPI/CLS/LoAF motion telemetry, and Codeflow bug bundles) across Web, Electron, iOS, Android, or Rune desktop. Accepts either a verified graph path (`from`/`to`) or explicit `steps`, optional `persona` auth, fault injection (`offline`/`mockRoutes`), and `baselineTraceDir` regression check."
    params := [
      strP "target" "Start URL or Rune scene name (optional if inferred from workspaceDir)",
      pathP "outputDir" "Trace output directory (default: flowshot-trace)",
      pathP "workspaceDir" "Optional explored workspace directory for `from`/`to` verified path replay",
      pathP "sourceDir" "Optional source repo directory to attach Codeflow links to bug bundles",
      strP "platform" "web | electron | ios | android | mobile | desktop",
      strP "from" "Optional start state ID/location for verified path replay",
      strP "to" "Optional goal state ID/location for verified path replay",
      arrP "mustVisit" "Optional ordered checkpoint states for constrained path replay",
      arrP "avoidStates" "Optional states to avoid during path replay",
      jsonP "steps" ("Optional explicit steps, an array of " ++ stepDoc ++ ". Recording stops at the first step that fails, and `passed` is false"),
      boolP "video" "Record video (default true)",
      natP "fps" "Capture FPS 1-60 (default 30; use 60 for motion/animation debugging)",
      boolP "cursor" "Render animated pointer overlay in video (default true)",
      strP "slowMo" "Optional slow-motion export factor: 0.25 | 0.5 | 0.1",
      boolP "filmstrip" "Generate timestamped filmstrip PNG contact sheet and return inline (default true)",
      natP "filmstripFrames" "Number of frames in filmstrip (default 6)",
      boolP "clipSteps" "Slice per-step transition video clips under media/clips/ (default true)",
      boolP "har" "Export secret-redacted HAR 1.2 network archive (default true)",
      boolP "motionTelemetry" "Collect WAAPI/CSS animations, CLS layout shifts, LoAF, and WS/SSE frames (default true)",
      strP "playbackRate" "Optional CDP Animation.setPlaybackRate slowdown (e.g. '0.25') for ultra-fast animations",
      boolP "reducedMotion" "Emulate prefers-reduced-motion: reduce (default false)",
      boolP "checkReducedMotion" "Run a second reduced-motion pass and flag animations >150ms (default false)",
      boolP "offline" "Simulate offline network (default false)",
      jsonP "mockRoutes" "Network fault injection rules [{urlPattern, abort?, body?}]",
      natP "settleMs" "Post-action settle wait in ms (default 300)",
      strP "session" "Optional persistent Chromium profile session name",
      strP "cdp" "Optional Chrome/Electron CDP WebSocket URL",
      strP "iosUdid" "Optional iOS Simulator UDID (or 'booted') for native video + OS logs",
      strP "androidSerial" "Optional Android Emulator serial for native screenrecord + logcat",
      strP "runeBin" "Optional Anomaly Rune desktop binary path",
      strP "scene" "Optional Rune scene name",
      jsonP "persona" "Optional PersonaSpec for authenticated recording",
      pathP "baselineTraceDir" "Optional baseline trace directory for automatic regression gating"
    ] ++ webPs.filter (fun p => p.name != "exclude" && p.name != "excludeWithin")
    access := .spawns
    http := .localOnly
    returnsImage := true
  },
  {
    name := "record_start"
    category := "trace"
    summary := "Start a live interactive Causal Trace recording session (video + network + HAR + console + WS/SSE + motion telemetry) on Web, Electron, iOS, or Android."
    params := [
      strP "target" "Optional URL to open when starting recording",
      pathP "outputDir" "Trace output directory (default: flowshot-trace)",
      strP "platform" "web | electron | ios | android | mobile",
      natP "fps" "Capture FPS 1-60 (default 30)",
      boolP "cursor" "Render animated pointer overlay in video (default true)",
      boolP "video" "Record video (default true)",
      boolP "har" "Record HAR archive (default true)",
      strP "slowMo" "Optional slow-mo export factor on stop (0.25 | 0.5)",
      strP "playbackRate" "Optional CDP Animation.setPlaybackRate slowdown",
      boolP "reducedMotion" "Emulate prefers-reduced-motion: reduce",
      boolP "offline" "Simulate offline network",
      strP "session" "Optional persistent Chromium profile session name",
      strP "cdp" "Optional Chrome/Electron CDP URL",
      strP "iosUdid" "Optional iOS Simulator UDID",
      strP "androidSerial" "Optional Android Emulator serial"
    ]
    access := .spawns
    http := .localOnly
  },
  {
    name := "record_mark"
    category := "trace"
    summary := "Insert a named timeline checkpoint (and optionally execute an action) during an active live recording."
    params := [
      strP "label" "Human-readable marker label (e.g. 'open-drawer')" (required := true),
      jsonP "action" ("Optional step to run inside this marker window: " ++ stepDoc),
      natP "settleMs" "Post-action settle wait in ms (default 150)"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "record_stop"
    category := "trace"
    summary := "Stop the active live recording, finalize video/filmstrip/slow-mo/HAR/logs, attribute events causally, build bug bundles, and return summary + inline filmstrip PNG."
    params := [
      pathP "baselineTraceDir" "Optional baseline trace directory for regression comparison"
    ]
    access := .spawns
    http := .localOnly
    returnsImage := true
  },
  {
    name := "inspect_trace"
    category := "trace"
    summary := "Inspect a recorded Causal Trace Bundle (or passive explore_app trace): filter network requests (by status/method/url/failed/step), console logs (by level/text/step), motion/CLS audit, anomalies with curl repros, and causal bug bundles."
    params := [
      pathP "traceDir" "Trace directory or explore output directory (defaults to active trace/workspace)",
      strP "section" "summary | network | console | motion | anomalies | bugs | steps | all",
      strP "status" "Network status filter: e.g. '500', '4xx', '5xx', '4xx+', '2xx'",
      strP "method" "HTTP method filter: GET | POST | PUT | PATCH | DELETE",
      strP "url" "URL substring filter",
      boolP "failedOnly" "Only failed or 4xx/5xx network entries",
      strP "level" "Console level filter: log | info | warn | error | pageerror",
      strP "text" "Console message/source substring filter",
      natP "stepIndex" "Filter events causally attributed to a specific stepIndex",
      natP "limit" "Max entries returned (default 100)"
    ]
    access := .readOnly
    http := .allowed
  },
  {
    name := "extract_frames"
    category := "trace"
    summary := "Extract either a single high-res PNG frame at an exact timestamp (`atMs`) or a tiled PNG filmstrip across a step or time window from a recorded video, returned inline as an MCP image for visual motion inspection."
    params := [
      pathP "traceDir" "Trace directory or direct path to .mp4/.webm video (defaults to active trace)",
      natP "atMs" "Exact timestamp in ms to extract a single frame",
      natP "startMs" "Window start ms for filmstrip extraction",
      natP "endMs" "Window end ms for filmstrip extraction",
      natP "stepIndex" "Extract filmstrip centered on a specific recorded stepIndex",
      natP "frames" "Number of frames in filmstrip (default 6)",
      natP "cols" "Grid columns in filmstrip (default 3)"
    ]
    access := .spawns
    http := .localOnly
    returnsImage := true
  },
  {
    name := "compare_motion"
    category := "trace"
    summary := "Align two recorded traces (`beforeTraceDir` vs `afterTraceDir`) on a trigger step, render a side-by-side comparison MP4 + comparison filmstrip PNG (returned inline), and compute duration/CLS/jank/error deltas."
    params := [
      pathP "beforeTraceDir" "Path to Before trace directory" (required := true),
      pathP "afterTraceDir" "Path to After trace directory" (required := true),
      pathP "outputDir" "Directory for side-by-side video, filmstrip, and motion-diff.json" (required := true),
      natP "stepIndex" "Optional step index to align t=0 on both recordings"
    ]
    access := .spawns
    http := .localOnly
    returnsImage := true
  },
  {
    name := "assert_trace"
    category := "trace"
    summary := "Deterministically compare a current trace against a clean baseline trace, failing on any new console errors, new failed requests, or new motion/jank regressions (plus reporting slow/duplicate N+1 warnings)."
    params := [
      pathP "baselineTraceDir" "Path to clean baseline trace directory" (required := true),
      pathP "currentTraceDir" "Path to current trace directory (defaults to active trace)",
      natP "slowThresholdMs" "Slow request threshold in ms (default 1500)"
    ]
    access := .mutates
    http := .localOnly
  },
  {
    name := "explore_personas"
    category := "persona"
    summary := "Run isolated multi-persona state-graph exploration (e.g. anonymous vs member vs admin) using secret-safe storage states, sessions, $ENV_VAR headers/cookies, or login steps; produces a Cross-Persona Access Matrix and verified RBAC Leak Audit."
    params := [
      strP "target" "Target base URL" (required := true),
      pathP "outputDir" "Output directory for personas/* and persona-matrix.json",
      jsonP "personas" "Array of PersonaSpec objects {id, role, authKind?, storageStatePath?, sessionName?, headers?, cookies?, loginSteps?, expectLocation?, expectText?, startTarget?, allowedPatterns?, forbiddenPatterns?}. loginSteps are steps as in record_flow. expectLocation (path) or expectText (text on the page) says what a successful login shows; without either, a password field still on screen counts as a failed login",
      pathP "personasFile" "Alternative JSON file path containing personas array",
      strP "platform" "web | electron | http (default web)",
      pathP "sourceDir" "Optional source directory for coverage & code links",
      natP "maxDepth" "Max BFS depth per persona (default 2)",
      natP "maxStates" "Max states per persona (default 35)",
      natP "maxSteps" "Max steps per persona (default 60)",
      strP "cdp" "Optional Chrome/Electron CDP URL",
      reducedMotionP
    ] ++ webPs
    access := .spawns
    http := .localOnly
  },
  {
    name := "diff_personas"
    category := "persona"
    summary := "Compute an offline Cross-Persona Access Matrix and verified RBAC Leak Audit across already-explored persona output directories."
    params := [
      jsonP "personas" "Array of {id, role?, outputDir, allowedPatterns?, forbiddenPatterns?}" (required := true),
      strP "target" "Optional label/target URL",
      strP "platform" "web | electron | http"
    ]
    access := .mutates
    http := .localOnly
  }
]

/-- Operations visible on the current transport (all 27 on stdio, only HTTP-safe ones on HTTP). -/
def visibleOps (readOnlyMode : Bool) : List OperationMeta :=
  if readOnlyMode then catalogOps.filter (fun op => op.http == .allowed) else catalogOps

def findOpMeta (name : String) : Option OperationMeta :=
  catalogOps.find? (fun op => op.name == name)

/-- Human-readable parameter type name used in JSON descriptions. -/
def paramKindName : ParamKind → String
  | .string => "string"
  | .nat => "number"
  | .bool => "boolean"
  | .stringArray => "string[]"
  | .json => "any"

private def tsType : ParamKind → String
  | .string => "string"
  | .nat => "number"
  | .bool => "boolean"
  | .stringArray => "string[]"
  | .json => "any"

private def renderTsParam (p : ParamSpec) : String :=
  let opt := if p.required then "" else "?"
  s!"{p.name}{opt}: {tsType p.kind}"

private def renderTsOp (op : OperationMeta) : String :=
  let argsTy :=
    if op.params.isEmpty then "args?: Record<string, never>"
    else "args: { " ++ String.intercalate "; " (op.params.map renderTsParam) ++ " }"
  s!"  {op.name}({argsTy}): Promise<any>;"

/-- Generate compact TypeScript declarations for the Code Mode sandbox `codemode` object. -/
def renderTsDeclarations (readOnlyMode : Bool) : String :=
  let ops := visibleOps readOnlyMode
  let lines := ops.map renderTsOp ++ [
    "  search(query?: string): Promise<Array<{ name: string; category: string; summary: string; params: string[] }>>;",
    "  describe(name: string): Promise<any>;",
    "  emitImage(ref: ImageHandle | { image?: ImageHandle }): void;"
  ]
  String.intercalate "\n" (
    ["type ImageHandle = { handle: string; mimeType: string };", "declare const codemode: {"] ++
    lines ++ ["};"]
  )

private def containsCI (haystack needleLower : String) : Bool :=
  needleLower.isEmpty || (haystack.toLower).contains needleLower

/-- Search the visible operation catalog (name, category, summary, parameter names). -/
def searchCatalog (readOnlyMode : Bool) (query? : Option String) : Lean.Json :=
  let ops := visibleOps readOnlyMode
  let q := (query?.getD "").trimAscii.toString.toLower
  let matched := ops.filter fun op =>
    containsCI op.name q || containsCI op.category q || containsCI op.summary q ||
    op.params.any (fun p => containsCI p.name q)
  Json.arr (matched.map fun op =>
    Json.mkObj [
      ("name", toJson op.name),
      ("category", toJson op.category),
      ("summary", toJson op.summary),
      ("params", toJson (op.params.map (fun p => p.name)).toArray)
    ]).toArray

/-- Return the full JSON specification of one visible operation. -/
def describeOperation (readOnlyMode : Bool) (name : String) : Except String Lean.Json :=
  match (visibleOps readOnlyMode).find? (fun op => op.name == name) with
  | none => .error s!"Unknown operation `{name}`"
  | some op =>
      let paramsJson := op.params.map fun p => Json.mkObj [
        ("name", toJson p.name),
        ("type", toJson (paramKindName p.kind)),
        ("required", toJson p.required),
        ("description", toJson p.doc),
        ("pathOverride", toJson (p.role == .pathOverride))
      ]
      let accessStr := match op.access with
        | .readOnly => "readOnly" | .mutates => "mutates" | .spawns => "spawns"
      let httpStr := match op.http with
        | .allowed => "allowed" | .localOnly => "localOnly"
      .ok (Json.mkObj [
        ("name", toJson op.name),
        ("category", toJson op.category),
        ("summary", toJson op.summary),
        ("readOnly", toJson (op.access == .readOnly)),
        ("access", toJson accessStr),
        ("http", toJson httpStr),
        ("returnsImage", toJson op.returnsImage),
        ("params", Json.arr paramsJson.toArray)
      ])

private def isOk {α : Type} (e : Except String α) : Bool :=
  match e with
  | .ok _ => true
  | .error _ => false

/-- Validate operation arguments: JSON object (null treated as `{}`), required params present and
    non-null, and every present known parameter matching its declared `ParamKind`. -/
def validateArgs (op : OperationMeta) (args : Lean.Json) : Except String Unit := do
  let obj ← match args with
    | .null => pure (Json.mkObj [])
    | .obj _ => pure args
    | _ => throw "arguments must be a JSON object"
  if let .obj fields := obj then
    for (key, _) in fields.toList do
      if !op.params.any (·.name == key) then
        throw s!"Unknown parameter `{key}` of {op.name}. It takes: {String.intercalate ", " (op.params.map (·.name))}"
  for p in op.params do
    let v? : Option Json := match obj.getObjVal? p.name with
      | .ok v => some v
      | .error _ => none
    if p.required then
      match v? with
      | none => throw s!"Missing required parameter `{p.name}`"
      | some .null => throw s!"Missing required parameter `{p.name}`"
      | some _ => pure ()
    match v? with
    | none => pure ()
    | some .null => pure ()
    | some v =>
        let ok := match p.kind with
          | .string => isOk v.getStr?
          | .nat => isOk v.getNat?
          | .bool => isOk v.getBool?
          | .stringArray =>
              match v.getArr? with
              | .ok arr => arr.toList.all (fun x => isOk x.getStr?)
              | .error _ => false
          | .json => true
        if !ok then
          throw s!"Invalid parameter `{p.name}`: expected {paramKindName p.kind}"

end Flowshot.CodeMode
