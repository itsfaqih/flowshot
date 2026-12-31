import Lean.Data.Json
import Flowshot.Inventory
import Flowshot.Codeflow.Zoom
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Engine

namespace Flowshot.Runtime.Mcp

open Lean (Json ToJson toJson)
open Flowshot.Inventory
open Flowshot.Codeflow.Zoom
open Flowshot.Runtime.Fs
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
  , "list_screens", "get_screen", "get_qa_checklist", "audit_coverage"
  , "get_inventory", "analyze_code", "get_screen_code", "get_code_impact" ]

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
    mkTool "explore_app" "Run the Lean 4 verified BFS state-graph explorer across web, electron, desktop (Rune/driver-cmd), mobile, cli, tui, http, ws, or mcp apps, and set the active workspace."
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
    mkTool "analyze_code" "Deterministically analyze source code across 16 languages (cached per session) and return Mermaid diagram or Codeflow IR."
      [("sourceDir", strProp "Optional directory to analyze (defaults to active workspace)"),
       ("mode", strProp "code | components | data"),
       ("level", numProp "0 | 1 | 2"),
       ("focusId", strProp "Optional focus node ID"),
       ("format", strProp "mermaid | ir")] [],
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
       ("changedPaths", arrStrProp "Changed file paths")] ["changedPaths"]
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
          driverCmd? := getOptStr args "driverCmd", driverArgs := (getStrArray args "driverArgs").toArray,
          extraArgs := (getStrArray args "extraArgs").toArray, wsMessages := getStrArray args "wsMessages",
          seedFile? := (getOptStr args "seedFile").map System.FilePath.mk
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
              ("serverInfo", Json.mkObj [("name", toJson "flowshot"), ("version", toJson "0.2.0")]),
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

/-- Run the native Lean 4 MCP stdio JSON-RPC 2.0 server (`flowshot mcp`). -/
partial def runMcpServer : IO UInt32 := do
  let ctx ← createContext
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
            if let some resp ← handleJsonRpcMessage ctx j false then
              stdout.putStrLn resp.compress; stdout.flush
            loop
  loop

end Flowshot.Runtime.Mcp
