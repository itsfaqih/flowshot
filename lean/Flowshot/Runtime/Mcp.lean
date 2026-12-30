import Lean.Data.Json
import Flowshot.Coverage
import Flowshot.Pathfind
import Flowshot.Inventory
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Codeflow.Zoom
import Flowshot.Protocol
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
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore
open Flowshot.Runtime.Tui

private def okToolResult (text : String) : Json :=
  Json.mkObj [
    ("content", Json.arr #[Json.mkObj [("type", toJson "text"), ("text", toJson text)]]),
    ("isError", toJson false)
  ]

private def errToolResult (msg : String) : Json :=
  Json.mkObj [
    ("content", Json.arr #[Json.mkObj [("type", toJson "text"), ("text", toJson msg)]]),
    ("isError", toJson true)
  ]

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
  let arrStrProp (d : String) := Json.mkObj [
    ("type", toJson "array"), ("items", Json.mkObj [("type", toJson "string")]), ("description", toJson d)
  ]
  Json.arr #[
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
    mkTool "analyze_code" "Deterministically analyze source code across 16 languages and return Mermaid or IR."
      [("sourceDir", strProp "Directory to analyze"), ("mode", strProp "code | components | data"),
       ("level", numProp "0 | 1 | 2"), ("focusId", strProp "Optional focus node ID"),
       ("format", strProp "mermaid | ir")] ["sourceDir"],
    mkTool "get_screen_code" "Compute Lean 4 verified screen-to-code links for an explored output directory."
      [("outputDir", strProp "Crawl output directory"), ("sourceDir", strProp "Source code directory"),
       ("stateId", strProp "Optional specific screen/state ID")] ["outputDir", "sourceDir"],
    mkTool "get_code_impact" "Compute Lean 4 verified UI screens and replay paths impacted by changed source files."
      [("outputDir", strProp "Crawl output directory"), ("sourceDir", strProp "Source code directory"),
       ("changedPaths", arrStrProp "Changed file paths")] ["outputDir", "sourceDir", "changedPaths"],
    mkTool "get_qa_checklist" "Read the Lean 4 verified QA checklist and coverage report from an output directory."
      [("outputDir", strProp "Crawl output directory")] ["outputDir"],
    mkTool "list_screens" "List all discovered screens from manifest.json in an output directory."
      [("outputDir", strProp "Crawl output directory")] ["outputDir"],
    mkTool "get_inventory" "Extract static routes, screens, scenes, CLI commands, HTTP/WS endpoints, and MCP tools from a local repository."
      [("sourceDir", strProp "Source code directory"),
       ("platform", strProp "web | electron | mobile | desktop | cli | tui | http | ws | mcp")] ["sourceDir"],
    mkTool "explore_app" "Run the Lean 4 verified BFS state-graph path-finder across web, electron, desktop, mobile, cli, tui, http, ws, or mcp apps."
      [("target", strProp "Start URL, WS URL, CLI/TUI/MCP command, or Rune scene name"),
       ("outputDir", strProp "Output directory"),
       ("sourceDir", strProp "Optional source directory for coverage & code links"),
       ("platform", strProp "web | electron | desktop | mobile | cli | tui | http | ws | mcp"),
       ("maxDepth", numProp "Max BFS depth"), ("maxStates", numProp "Max states"), ("maxSteps", numProp "Max steps")] ["target"]
  ]

private def resolveOrKeep (states : List Flowshot.Graph.DiscoveredState) (q : String) : String :=
  (resolveStateQuery states q).getD q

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
        let mustQs : List String := match (args.getObjVal? "mustVisit").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption) | .error _ => []
        let avoidQs : List String := match (args.getObjVal? "avoidStates").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption) | .error _ => []
        let avoidActs : List String := match (args.getObjVal? "avoidActions").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption) | .error _ => []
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
            match linkRep.links.find? (fun l => l.stateId == sid) with
            | some lnk => pure (okToolResult (toJson lnk).pretty)
            | none => pure (errToolResult s!"Screen {sid} not found")
        | none => pure (okToolResult (toJson linkRep).pretty)
    | "get_code_impact" =>
        let outDir ← match (args.getObjVal? "outputDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let srcDir ← match (args.getObjVal? "sourceDir").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let changed : List String :=
          match (args.getObjVal? "changedPaths").bind Json.getArr? with
          | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
          | .error _ => []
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
    | "explore_app" =>
        let target ← match (args.getObjVal? "target").bind Json.getStr? with
          | .ok s => pure s | .error e => throw (IO.userError e)
        let outDir := (args.getObjVal? "outputDir").bind Json.getStr? |>.toOption |>.getD "flowshot-output"
        let srcDir := (args.getObjVal? "sourceDir").bind Json.getStr? |>.toOption |>.map System.FilePath.mk
        let platform := (args.getObjVal? "platform").bind Json.getStr? |>.toOption |>.getD "web"
        let maxDepth := (args.getObjVal? "maxDepth").bind Json.getNat? |>.toOption |>.getD 2
        let maxStates := (args.getObjVal? "maxStates").bind Json.getNat? |>.toOption |>.getD 45
        let maxSteps := (args.getObjVal? "maxSteps").bind Json.getNat? |>.toOption |>.getD 80
        let driver ←
          if platform == "cli" then createCliDriver target
          else if platform == "tui" then createTuiDriver target
          else if platform == "http" then createHttpDriver target
          else if platform == "ws" then createWsDriver target
          else if platform == "mcp" then createMcpDriver target
          else createAgentBrowserDriver target platform
        let summary ← exploreApp driver { outDir, sourceDir := srcDir, maxDepth, maxStates, maxSteps }
        pure (okToolResult (Json.mkObj [
          ("outDir", toJson summary.outDir.toString),
          ("platform", toJson summary.platform),
          ("discoveredCount", toJson summary.discoveredCount),
          ("transitionCount", toJson summary.transitionCount),
          ("stepsExecuted", toJson summary.stepsExecuted),
          ("errorCount", toJson summary.errorCount),
          ("complete", toJson summary.complete),
          ("mappedScreens", toJson summary.mappedScreens),
          ("orphanComponents", toJson summary.orphanComponents)
        ]).pretty)
    | other => pure (errToolResult s!"Unknown tool: {other}")
  catch err =>
    pure (errToolResult (toString err))

private def handleJsonRpcMessage (req : Json) : IO (Option Json) := do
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
          ("capabilities", Json.mkObj [("tools", Json.mkObj [])])
        ]))
    | "ping" => pure (.ok (Json.mkObj []))
    | "tools/list" => pure (.ok (Json.mkObj [("tools", toolsManifest)]))
    | "tools/call" =>
        let params := (req.getObjVal? "params").toOption.getD (Json.mkObj [])
        let tname := (params.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
        let targs := (params.getObjVal? "arguments").toOption.getD (Json.mkObj [])
        let result ← dispatchToolCall tname targs
        pure (.ok result)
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
