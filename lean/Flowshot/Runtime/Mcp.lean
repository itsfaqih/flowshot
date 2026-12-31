import Lean.Data.Json
import Flowshot.Coverage
import Flowshot.Pathfind
import Flowshot.Inventory
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Codeflow.Zoom
import Flowshot.Protocol
import Flowshot.Runtime.Net
import Flowshot.Runtime.Driver
import Flowshot.Runtime.SurfaceDrivers
import Flowshot.Runtime.Explore
import Flowshot.Runtime.Tui

namespace Flowshot.Runtime.Mcp

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Coverage
open Flowshot.Pathfind
open Flowshot.Inventory
open Flowshot.Codeflow
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyze
open Flowshot.Codeflow.Zoom
open Flowshot.Protocol
open Flowshot.Runtime.Net
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore
open Flowshot.Runtime.Tui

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

private def isSafeScreenId (sid : String) : Bool :=
  !sid.isEmpty && !sid.contains '/' && !sid.contains '\\' && !sid.contains '\x00' &&
  sid != "." && sid != ".." && (sid.splitOn "..").length == 1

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
    mkTool "explore_app" "Run the Lean 4 verified BFS state-graph explorer across web, electron, desktop (Rune/driver-cmd), mobile, cli, tui, http, ws, or mcp apps."
      [("target", strProp "Start URL, WS URL, CLI/TUI/MCP command, or Rune scene name"),
       ("outputDir", strProp "Output directory (default: flowshot-output)"),
       ("sourceDir", strProp "Optional source directory for static coverage diff & 16-language code linking"),
       ("platform", strProp "web | electron | desktop | mobile | cli | tui | http | ws | mcp"),
       ("maxDepth", numProp "Max BFS depth (default 2)"),
       ("maxStates", numProp "Max states (default 45)"),
       ("maxSteps", numProp "Max steps (default 80)"),
       ("session", strProp "Optional agent-browser session name (for signed-in web apps)"),
       ("cdp", strProp "Optional Chrome/Electron DevTools WebSocket URL"),
       ("runeBin", strProp "Optional Anomaly Rune desktop binary path"),
       ("scene", strProp "Optional Rune scene name"),
       ("theme", strProp "Optional Rune theme: dark | light"),
       ("size", strProp "Optional Rune viewport WxH (default 1280x800)"),
       ("driverCmd", strProp "Optional external JSON-stdio driver binary (mobile/native desktop)"),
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
    mkTool "find_path" "Compute the Lean 4 verified shortest transition path between two states (by state ID, location, or title)."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("from", strProp "Start state ID, location, or title (defaults to initial state)"),
       ("to", strProp "Goal state ID, location, or title"),
       ("maxDepth", numProp "Optional max hops")] ["outputDir", "to"],
    mkTool "find_all_paths" "Enumerate all Lean 4 verified acyclic simple transition paths between two states."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("from", strProp "Start state ID, location, or title (defaults to initial state)"),
       ("to", strProp "Goal state ID, location, or title"),
       ("maxDepth", numProp "Optional max hops (default 8)"),
       ("maxPaths", numProp "Optional max paths returned (default 16)")] ["outputDir", "to"],
    mkTool "find_constrained_path" "Find a Lean 4 verified path passing through required waypoints while avoiding forbidden states or actions."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("from", strProp "Start state ID, location, or title"),
       ("to", strProp "Goal state ID, location, or title"),
       ("mustVisit", arrStrProp "Ordered checkpoint states to visit"),
       ("avoidStates", arrStrProp "States to avoid"),
       ("avoidActions", arrStrProp "Action substrings to avoid")] ["outputDir", "to"],
    mkTool "analyze_topology" "Compute Lean 4 verified graph topology: reachability partition, dead-ends, cycle witnesses, eccentricity, and terminal journeys."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("start", strProp "Optional start state ID/location (defaults to initial state)")] ["outputDir"],
    mkTool "list_screens" "List all discovered screens from manifest.json in an output directory."
      [("outputDir", strProp "Crawl/explore output directory")] ["outputDir"],
    mkTool "get_screen" "Fetch a specific screen/state by ID, location, or title — returns metadata, replay path, optional text capture, and inline PNG screenshot."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("stateId", strProp "Screen/state ID, location, or title query"),
       ("includeImage", boolProp "Include inline base64 PNG image content block (default true)")] ["outputDir", "stateId"],
    mkTool "get_qa_checklist" "Read the Lean 4 verified QA checklist, transitions, errors, and coverage report from qa-report.json."
      [("outputDir", strProp "Crawl/explore output directory")] ["outputDir"],
    mkTool "audit_coverage" "Run an offline Lean 4 static-vs-dynamic coverage audit comparing discovered states against source routes/scenes/endpoints."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("sourceDir", strProp "Source code directory"),
       ("platform", strProp "web | electron | mobile | desktop | cli | tui | http | ws | mcp")] ["outputDir", "sourceDir"],
    mkTool "get_inventory" "Extract static routes, screens, scenes, CLI commands, HTTP/WS endpoints, and MCP tools from a local repository."
      [("sourceDir", strProp "Source code directory"),
       ("platform", strProp "web | electron | mobile | desktop | cli | tui | http | ws | mcp")] ["sourceDir"],
    mkTool "analyze_code" "Deterministically analyze source code across 16 languages and return Mermaid diagram or Codeflow IR."
      [("sourceDir", strProp "Directory to analyze"),
       ("mode", strProp "code | components | data"),
       ("level", numProp "0 | 1 | 2"),
       ("focusId", strProp "Optional focus node ID"),
       ("format", strProp "mermaid | ir")] ["sourceDir"],
    mkTool "link_code" "Link discovered screens/states to source modules & components across 16 languages and write code-graph.json."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("sourceDir", strProp "Source code directory")] ["outputDir", "sourceDir"],
    mkTool "get_screen_code" "Compute Lean 4 verified screen-to-code links (entry modules, reachable components, orphan components)."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("sourceDir", strProp "Source code directory"),
       ("stateId", strProp "Optional specific screen/state ID")] ["outputDir", "sourceDir"],
    mkTool "get_code_impact" "Compute Lean 4 verified UI/API/CLI/TUI/WS/MCP states and deterministic replay paths impacted by changed source files."
      [("outputDir", strProp "Crawl/explore output directory"),
       ("sourceDir", strProp "Source code directory"),
       ("changedPaths", arrStrProp "Changed file paths")] ["outputDir", "sourceDir", "changedPaths"]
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
        "1. Call `explore_app` with `target`, `sourceDir`, and `platform` into a fresh `outputDir`.\n" ++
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
        "1. Call `get_code_impact` with `outputDir`, `sourceDir`, and `changedPaths`.\n" ++
        "2. For each impacted state, call `find_path` (from start to state) and `get_screen` to inspect the affected state and exact replay sequence.\n" ++
        "3. Summarize the minimal regression verification plan."
      .ok (Json.mkObj [
        ("description", toJson "Verified code change-impact QA workflow"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | other => .error (-32602, s!"Unknown prompt: {other}")

private def resolveOrKeep (states : List Flowshot.Graph.DiscoveredState) (q : String) : String :=
  (resolveStateQuery states q).getD q

private def getStrArray (args : Json) (key : String) : List String :=
  match (args.getObjVal? key).bind Json.getArr? with
  | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
  | .error _ => []

private def dispatchToolCall (name : String) (args : Json) : IO Json := do
  try
    match name with
    | "find_path" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let toQ ← match (args.getObjVal? "to").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let fromQ := (args.getObjVal? "from").bind Json.getStr? |>.toOption |>.getD ""
        let bundle ← loadGraphBundle outDir
        let startId := if fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD "" else resolveOrKeep bundle.states fromQ
        let goalId := resolveOrKeep bundle.states toQ
        let maxD := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD (max bundle.transitions.length 32)
        let p? := findShortestPath bundle.transitions startId goalId maxD
        pure (okToolResult (pathToJson startId goalId p?).pretty)
    | "find_all_paths" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let toQ ← match (args.getObjVal? "to").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let fromQ := (args.getObjVal? "from").bind Json.getStr? |>.toOption |>.getD ""
        let bundle ← loadGraphBundle outDir
        let startId := if fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD "" else resolveOrKeep bundle.states fromQ
        let goalId := resolveOrKeep bundle.states toQ
        let maxD := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 8
        let maxP := (args.getObjVal? "maxPaths").bind Json.getNat? |>.toOption |>.getD 16
        let ps := findAllPaths bundle.transitions startId goalId maxD maxP
        pure (okToolResult (allPathsToJson startId goalId ps).pretty)
    | "find_constrained_path" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let toQ ← match (args.getObjVal? "to").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let fromQ := (args.getObjVal? "from").bind Json.getStr? |>.toOption |>.getD ""
        let mustQs := getStrArray args "mustVisit"
        let avoidQs := getStrArray args "avoidStates"
        let avoidActs := getStrArray args "avoidActions"
        let bundle ← loadGraphBundle outDir
        let startId := if fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD "" else resolveOrKeep bundle.states fromQ
        let goalId := resolveOrKeep bundle.states toQ
        let p? := findConstrainedPath bundle.transitions startId goalId
          (mustQs.map (resolveOrKeep bundle.states))
          (avoidQs.map (resolveOrKeep bundle.states))
          avoidActs (max bundle.transitions.length 32)
        pure (okToolResult (pathToJson startId goalId p?).pretty)
    | "analyze_topology" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let startQ := (args.getObjVal? "start").bind Json.getStr? |>.toOption |>.getD ""
        let bundle ← loadGraphBundle outDir
        let startId := if startQ.isEmpty then (bundle.states.head?.map (·.id)).getD "" else resolveOrKeep bundle.states startQ
        let topo := analyzeTopology bundle.states bundle.transitions startId
        pure (okToolResult (toJson topo).pretty)
    | "get_screen" =>
        let outDirStr ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let query ← match (args.getObjVal? "stateId").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let includeImg := (args.getObjVal? "includeImage").bind Json.getBool? |>.toOption |>.getD true
        let outDir := System.FilePath.mk outDirStr
        let bundle ← loadGraphBundle outDir
        let targetId := resolveOrKeep bundle.states query
        if !isSafeScreenId targetId then
          return errToolResult s!"Invalid screen ID: {targetId}"
        match bundle.states.find? (fun s => s.id == targetId) with
        | none => pure (errToolResult s!"Screen `{query}` not found in {outDirStr}")
        | some st =>
            let outs := bundle.transitions.filter (fun tr => tr.fromState == st.id)
            let ins := bundle.transitions.filter (fun tr => tr.toState == st.id)
            let imgPath := outDir / "screens" / (st.id ++ ".png")
            let txtPath := outDir / "screens" / (st.id ++ ".png.txt")
            let textCapture? ←
              if ← txtPath.pathExists then
                some <$> IO.FS.readFile txtPath
              else pure none
            let metaObj := Json.mkObj [
              ("state", toJson st),
              ("incomingTransitions", toJson ins),
              ("outgoingTransitions", toJson outs),
              ("screenshotPath", toJson imgPath.toString),
              ("textCapture", match textCapture? with | some t => toJson t | none => Json.null)
            ]
            let mut items : Array Json := #[
              Json.mkObj [("type", toJson "text"), ("text", toJson metaObj.pretty)]
            ]
            if includeImg && (← imgPath.pathExists) then
              let pngBytes ← IO.FS.readBinFile imgPath
              items := items.push (Json.mkObj [
                ("type", toJson "image"),
                ("data", toJson (base64Encode pngBytes)),
                ("mimeType", toJson "image/png")
              ])
            pure (okToolContent items)
    | "audit_coverage" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let plat := (args.getObjVal? "platform").bind Json.getStr? |>.toOption |>.getD "web"
        let bundle ← loadGraphBundle outDir
        let allTargets ← extractStaticInventory srcDir
        let targets := filterInventoryForPlatform allTargets plat
        let report := auditCoverage targets bundle.states bundle.transitions false
        pure (okToolResult (toJson report).pretty)
    | "link_code" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let bundle ← loadGraphBundle outDir
        let targets ← extractStaticInventory srcDir
        let (_, linkRep) ← writeCodeGraphBundle outDir srcDir targets bundle.states
        pure (okToolResult (toJson linkRep).pretty)
    | "analyze_code" =>
        let src ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let mode := (args.getObjVal? "mode").bind Json.getStr? |>.toOption |>.getD "code"
        let level := (args.getObjVal? "level").bind Json.getNat? |>.toOption |>.getD 0
        let focus? := (args.getObjVal? "focusId").bind Json.getStr? |>.toOption
        let fmt := (args.getObjVal? "format").bind Json.getStr? |>.toOption |>.getD "mermaid"
        let ir ← analyzeDirectory src
        if fmt == "ir" then pure (okToolResult (toJson ir).pretty)
        else
          let em := emitMermaid ir level focus? mode
          pure (okToolResult em.code)
    | "get_screen_code" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let stateId? := (args.getObjVal? "stateId").bind Json.getStr? |>.toOption
        let bundle ← loadGraphBundle outDir
        let targets ← extractStaticInventory srcDir
        let ir ← analyzeDirectory srcDir [outDir]
        let linkRep := linkScreensToCode targets (irToCodeGraph ir) bundle.states
        match stateId? with
        | some sid =>
            let resolved := resolveOrKeep bundle.states sid
            match linkRep.links.find? (fun l => l.stateId == resolved) with
            | some lnk => pure (okToolResult (toJson lnk).pretty)
            | none => pure (errToolResult s!"Screen {sid} not found")
        | none => pure (okToolResult (toJson linkRep).pretty)
    | "get_code_impact" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let changed := getStrArray args "changedPaths"
        let bundle ← loadGraphBundle outDir
        let targets ← extractStaticInventory srcDir
        let ir ← analyzeDirectory srcDir [outDir]
        let cg := irToCodeGraph ir
        let linkRep := linkScreensToCode targets cg bundle.states
        let impact := computeCodeImpact changed cg linkRep.links
        pure (okToolResult (toJson impact).pretty)
    | "get_qa_checklist" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let raw ← IO.FS.readFile (System.FilePath.mk outDir / "qa-report.json")
        pure (okToolResult raw)
    | "list_screens" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let raw ← IO.FS.readFile (System.FilePath.mk outDir / "manifest.json")
        pure (okToolResult raw)
    | "get_inventory" =>
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let plat := (args.getObjVal? "platform").bind Json.getStr? |>.toOption |>.getD "web"
        let all ← extractStaticInventory srcDir
        let filtered := filterInventoryForPlatform all plat
        pure (okToolResult (toJson filtered).pretty)
    | "crawl_site" =>
        let url ← match (args.getObjVal? "url").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let outDir := (args.getObjVal? "outputDir").bind Json.getStr? |>.toOption |>.getD "flowshot-output"
        let srcDir := (args.getObjVal? "sourceDir").bind Json.getStr? |>.toOption |>.map System.FilePath.mk
        let maxDepth := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 3
        let maxPages := (args.getObjVal? "maxPages").bind Json.getNat? |>.toOption |>.getD 50
        let maxSteps := (args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 120
        let samples := (args.getObjVal? "samples").bind Json.getNat? |>.toOption |>.getD 2
        let sess? := (args.getObjVal? "session").bind Json.getStr? |>.toOption
        let cdp? := (args.getObjVal? "cdp").bind Json.getStr? |>.toOption
        let driver ← createAgentBrowserDriver url "web" sess? cdp? none sess?.isSome
        let summary ← exploreApp driver {
          outDir, sourceDir := srcDir, maxDepth, maxStates := maxPages, maxSteps,
          samplesPerPattern := samples, templateDedup := true, quiet := true
        }
        pure (okToolResult (Json.mkObj [
          ("outDir", toJson summary.outDir.toString),
          ("platform", toJson "web"),
          ("discoveredCount", toJson summary.discoveredCount),
          ("transitionCount", toJson summary.transitionCount),
          ("stepsExecuted", toJson summary.stepsExecuted),
          ("errorCount", toJson summary.errorCount),
          ("budgetExhausted", toJson summary.budgetExhausted),
          ("mappedScreens", toJson summary.mappedScreens),
          ("orphanComponents", toJson summary.orphanComponents)
        ]).pretty)
    | "explore_app" =>
        let target ← match (args.getObjVal? "target").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let outDir := (args.getObjVal? "outputDir").bind Json.getStr? |>.toOption |>.getD "flowshot-output"
        let srcDir := (args.getObjVal? "sourceDir").bind Json.getStr? |>.toOption |>.map System.FilePath.mk
        let platform := (args.getObjVal? "platform").bind Json.getStr? |>.toOption |>.getD "web"
        let maxDepth := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 2
        let maxStates := (args.getObjVal? "maxStates").bind Json.getNat? |>.toOption |>.getD 45
        let maxSteps := (args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 80
        let extraArgs := (getStrArray args "extraArgs").toArray
        let wsMsgs := getStrArray args "wsMessages"
        let seed? ← match (args.getObjVal? "seedFile").bind Json.getStr? |>.toOption with
          | some sp => some <$> readSeedConfig (System.FilePath.mk sp)
          | none => pure none
        let runeBin? := (args.getObjVal? "runeBin").bind Json.getStr? |>.toOption
        let driverCmd? := (args.getObjVal? "driverCmd").bind Json.getStr? |>.toOption
        let driver ←
          match runeBin?, driverCmd? with
          | some rbin, _ =>
              let scene := (args.getObjVal? "scene").bind Json.getStr? |>.toOption |>.getD target
              let theme := (args.getObjVal? "theme").bind Json.getStr? |>.toOption |>.getD "dark"
              let size := (args.getObjVal? "size").bind Json.getStr? |>.toOption |>.getD "1280x800"
              createRuneDesktopDriver rbin scene theme size
          | none, some dcmd =>
              let dargs := (getStrArray args "driverArgs").toArray
              createExternalCmdDriver dcmd dargs platform target
          | none, none =>
              if platform == "cli" then createCliDriver target extraArgs
              else if platform == "tui" then createTuiDriver target extraArgs
              else if platform == "http" then
                let staticRoutes ← match srcDir with
                  | some sd => do
                      let inv ← extractStaticInventory sd
                      pure ((filterInventoryForPlatform inv "http").filterMap fun t =>
                        if t.pattern.startsWith "GET " then some ((t.pattern.drop 4).toString) else none)
                  | none => pure []
                createHttpDriver target seed? staticRoutes
              else if platform == "ws" then createWsDriver target wsMsgs
              else if platform == "mcp" then createMcpDriver target extraArgs
              else
                let sess? := (args.getObjVal? "session").bind Json.getStr? |>.toOption
                let cdp? := (args.getObjVal? "cdp").bind Json.getStr? |>.toOption
                createAgentBrowserDriver target platform sess? cdp? seed? sess?.isSome
        let kw := (seed?.bind (·.destructiveKeywords)).getD ({} : Flowshot.Graph.ExplorerConfig).destructiveKeywords
        -- IMPORTANT: `quiet := true` keeps MCP stdio stdout 100% pure JSON-RPC 2.0!
        let summary ← exploreApp driver {
          outDir, sourceDir := srcDir, maxDepth, maxStates, maxSteps,
          quiet := true, destructiveKeywords := kw
        }
        pure (okToolResult (Json.mkObj [
          ("outDir", toJson summary.outDir.toString),
          ("platform", toJson summary.platform),
          ("discoveredCount", toJson summary.discoveredCount),
          ("transitionCount", toJson summary.transitionCount),
          ("stepsExecuted", toJson summary.stepsExecuted),
          ("errorCount", toJson summary.errorCount),
          ("complete", toJson summary.complete),
          ("budgetExhausted", toJson summary.budgetExhausted),
          ("mappedScreens", toJson summary.mappedScreens),
          ("orphanComponents", toJson summary.orphanComponents)
        ]).pretty)
    | other => pure (errToolResult s!"Unknown tool: {other}")
  catch err =>
    pure (errToolResult (toString err))

/-- Handle a single MCP JSON-RPC 2.0 message (shared by stdio `flowshot mcp` and Streamable HTTP `POST /mcp`). -/
def handleJsonRpcMessage (req : Json) : IO (Option Json) := do
  let id? := (req.getObjVal? "id").toOption
  let method := (req.getObjVal? "method").bind Json.getStr? |>.toOption |>.getD ""
  if method.startsWith "notifications/" then
    return none
  let respBody : Except (Int × String) Json ←
    match method with
    | "initialize" =>
        pure (.ok (Json.mkObj [
          ("protocolVersion", toJson "2024-11-05"),
          ("serverInfo", Json.mkObj [("name", toJson "flowshot"), ("version", toJson "0.2.0")]),
          ("capabilities", Json.mkObj [
            ("tools", Json.mkObj []),
            ("prompts", Json.mkObj [])
          ])
        ]))
    | "ping" => pure (.ok (Json.mkObj []))
    | "tools/list" => pure (.ok (Json.mkObj [("tools", toolsManifest)]))
    | "tools/call" =>
        let params := (req.getObjVal? "params").toOption.getD (Json.mkObj [])
        let tname := (params.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
        let targs := (params.getObjVal? "arguments").toOption.getD (Json.mkObj [])
        let result ← dispatchToolCall tname targs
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

/-- Run the native Lean 4 MCP stdio JSON-RPC 2.0 server (`flowshot mcp`). -/
partial def runMcpServer : IO UInt32 := do
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let rec loop : IO UInt32 := do
    let line ← stdin.getLine
    if line.isEmpty then pure 0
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
            if let some resp ← handleJsonRpcMessage j then
              stdout.putStrLn resp.compress; stdout.flush
            loop
  loop

end Flowshot.Runtime.Mcp
