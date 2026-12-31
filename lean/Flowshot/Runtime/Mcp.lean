import Lean.Data.Json
import Flowshot.Runtime.Engine
import Flowshot.Runtime.Record
import Flowshot.CodeMode.Bridge

namespace Flowshot.Runtime.Mcp

open Lean (Json ToJson toJson)
open Flowshot.Runtime.Engine
open Flowshot.Runtime.Record
open Flowshot.CodeMode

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

private def promptsManifest : Json :=
  Json.arr #[
    Json.mkObj [
      ("name", toJson "qa_audit_app"),
      ("description", toJson "Run a full deterministic Lean 4 QA audit across an app using Code Mode (`code` tool + `codemode.*`), verify coverage against static inventory, inspect topology/dead-ends, and review screenshots."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "target"), ("description", toJson "Start URL, WS URL, CLI/TUI/MCP command, or Rune scene"), ("required", toJson true)],
        Json.mkObj [("name", toJson "sourceDir"), ("description", toJson "Local repository source path"), ("required", toJson true)],
        Json.mkObj [("name", toJson "platform"), ("description", toJson "web | electron | desktop | mobile | cli | tui | http | ws | mcp"), ("required", toJson false)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "code_impact_qa"),
      ("description", toJson "Trace edited source files to every impacted UI/protocol state and compute the exact shortest verified replay paths via Code Mode."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "outputDir"), ("description", toJson "Explored output directory"), ("required", toJson true)],
        Json.mkObj [("name", toJson "sourceDir"), ("description", toJson "Local repository source path"), ("required", toJson true)],
        Json.mkObj [("name", toJson "changedPaths"), ("description", toJson "Comma-separated changed file paths"), ("required", toJson true)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "debug_motion_and_logs"),
      ("description", toJson "Record a 60fps Causal Trace (video + filmstrip + slow-mo + HAR + console + CLS/jank telemetry) via Code Mode and inspect anomalies."),
      ("arguments", Json.arr #[
        Json.mkObj [("name", toJson "target"), ("description", toJson "App URL or target"), ("required", toJson true)],
        Json.mkObj [("name", toJson "outputDir"), ("description", toJson "Trace output directory"), ("required", toJson false)]
      ])
    ],
    Json.mkObj [
      ("name", toJson "audit_rbac_personas"),
      ("description", toJson "Explore an app across multiple authenticated personas (e.g. anon, member, admin) via Code Mode and audit RBAC leaks and exclusive UI controls."),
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
        "Perform a deterministic Lean 4 QA audit of `" ++ target ++ "` (platform `" ++ plat ++ "`, source `" ++ src ++ "`) using the `code` MCP tool:\n" ++
        "```js\n" ++
        "async () => {\n" ++
        "  const summary = await codemode.explore_app({ target: " ++ (toJson target).compress ++ ", sourceDir: " ++ (toJson src).compress ++ ", platform: " ++ (toJson plat).compress ++ " });\n" ++
        "  const checklist = await codemode.get_qa_checklist({});\n" ++
        "  const topology = await codemode.analyze_topology({});\n" ++
        "  const screens = await codemode.list_screens({});\n" ++
        "  return { summary, checklist, topology, screenCount: (screens.screens || []).length };\n" ++
        "}\n" ++
        "```\n" ++
        "Then call `code` with `async () => await codemode.get_screen({ stateId: \"...\" })` on key states (up to 4 images per execution) to visually inspect screenshots and report uncovered routes, runtime errors, orphan components, or dead-end states with exact replay paths."
      .ok (Json.mkObj [
        ("description", toJson "Deterministic Lean 4 QA audit workflow (Code Mode)"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "code_impact_qa" =>
      let outDir := getArg "outputDir" "flowshot-output"
      let src := getArg "sourceDir" "."
      let changed := getArg "changedPaths" ""
      let changedArr := (changed.splitOn ",").filterMap fun s =>
        let t := s.trimAscii.toString
        if t.isEmpty then none else some t
      let text :=
        "Run change-impact QA for `" ++ changed ++ "` in `" ++ src ++ "` against `" ++ outDir ++ "` using the `code` MCP tool:\n" ++
        "```js\n" ++
        "async () => {\n" ++
        "  await codemode.open_workspace({ outputDir: " ++ (toJson outDir).compress ++ ", sourceDir: " ++ (toJson src).compress ++ " });\n" ++
        "  const impact = await codemode.get_code_impact({ changedPaths: " ++ (toJson changedArr).compress ++ " });\n" ++
        "  const paths = [];\n" ++
        "  for (const s of (impact.impactedStates || []).slice(0, 8)) {\n" ++
        "    const p = await codemode.find_path({ to: s.stateId || s });\n" ++
        "    paths.push({ state: s, path: p });\n" ++
        "  }\n" ++
        "  return { impact, paths };\n" ++
        "}\n" ++
        "```\n" ++
        "Inspect affected screenshots via `codemode.get_screen({ stateId: ... })` (returning the handle attaches the PNG) and summarize the minimal regression verification plan."
      .ok (Json.mkObj [
        ("description", toJson "Verified code change-impact QA workflow (Code Mode)"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "debug_motion_and_logs" =>
      let target := getArg "target" "http://127.0.0.1:3000"
      let outDir := getArg "outputDir" "flowshot-trace"
      let text :=
        "Record and debug motion, network, and console telemetry for `" ++ target ++ "` (output `" ++ outDir ++ "`) using the `code` MCP tool:\n" ++
        "```js\n" ++
        "async () => {\n" ++
        "  const rec = await codemode.record_flow({\n" ++
        "    target: " ++ (toJson target).compress ++ ", outputDir: " ++ (toJson outDir).compress ++ ",\n" ++
        "    fps: 60, cursor: true, filmstrip: true, slowMo: \"0.25\", har: true, motionTelemetry: true\n" ++
        "  });\n" ++
        "  const failedNetwork = await codemode.inspect_trace({ section: \"network\", failedOnly: true });\n" ++
        "  const errors = await codemode.inspect_trace({ section: \"console\", level: \"error\" });\n" ++
        "  const bugs = await codemode.inspect_trace({ section: \"bugs\" });\n" ++
        "  return { rec, failedNetwork, errors, bugs };\n" ++
        "}\n" ++
        "```\n" ++
        "Returning `rec` automatically attaches the filmstrip PNG. Follow up with `codemode.extract_frames({ stepIndex: N })` or `atMs` on any suspect transition."
      .ok (Json.mkObj [
        ("description", toJson "Motion, network, and console Causal Trace debugging workflow (Code Mode)"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | "audit_rbac_personas" =>
      let target := getArg "target" "http://127.0.0.1:3000"
      let pf := getArg "personasFile" "personas.json"
      let text :=
        "Run a multi-persona RBAC & state-matrix audit on `" ++ target ++ "` using `" ++ pf ++ "` via the `code` MCP tool:\n" ++
        "```js\n" ++
        "async () => {\n" ++
        "  const matrix = await codemode.explore_personas({ target: " ++ (toJson target).compress ++ ", personasFile: " ++ (toJson pf).compress ++ " });\n" ++
        "  return {\n" ++
        "    leaks: (matrix.findings || []).filter(f => f.kind === \"forbidden_leak\" || f.kind === \"missing_expected\"),\n" ++
        "    locationRows: matrix.locationRows\n" ++
        "  };\n" ++
        "}\n" ++
        "```\n" ++
        "Confirm privileged routes and controls are strictly isolated across personas and cite exact replay paths for every finding."
      .ok (Json.mkObj [
        ("description", toJson "Multi-persona authenticated flow & RBAC audit workflow (Code Mode)"),
        ("messages", Json.arr #[Json.mkObj [
          ("role", toJson "user"),
          ("content", Json.mkObj [("type", toJson "text"), ("text", toJson text)])
        ]])
      ])
  | other => .error (-32602, s!"Unknown prompt: {other}")

private def getOptStr (args : Json) (key : String) : Option String :=
  (args.getObjVal? key).bind Json.getStr? |>.toOption

/-- Handle a single MCP JSON-RPC 2.0 message against `ctx` (shared by stdio `flowshot mcp`
    and Streamable HTTP `POST /mcp`). Exposes a single Cloudflare-style `code` tool backed by
    the pure Lean 4 Code Mode JavaScript sandbox. When `readOnlyMode := true`, command-spawning,
    filesystem-writing, and path-override operations are denied inside the Code Mode policy gate. -/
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
            pure (.ok (Json.mkObj [("tools", Json.arr #[codeToolDefinition readOnlyMode])]))
        | "tools/call" =>
            let params := (req.getObjVal? "params").toOption.getD (Json.mkObj [])
            let tname := (params.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
            let targs := (params.getObjVal? "arguments").toOption.getD (Json.mkObj [])
            if tname != "code" then
              if readOnlyMode then
                pure (.error (-32601, s!"Tool `{tname}` is not exposed on HTTP /mcp; use the read-only `code` tool"))
              else
                pure (.ok (errToolResult s!"Unknown tool `{tname}`. Flowshot MCP uses Code Mode: call the `code` tool with JavaScript invoking `codemode.{tname}(...)`."))
            else
              match getOptStr targs "code" with
              | none => pure (.ok (errToolResult "Missing required `code` string parameter"))
              | some code =>
                  if code.trimAscii.toString.isEmpty then
                    pure (.ok (errToolResult "Missing required `code` string parameter"))
                  else
                    match ← executeCodeMode ctx readOnlyMode code with
                    | .error msg => pure (.ok (errToolResult msg))
                    | .ok (text, images) =>
                        let mut items : Array Json := #[
                          Json.mkObj [("type", toJson "text"), ("text", toJson text)]
                        ]
                        for img in images do
                          items := items.push (Json.mkObj [
                            ("type", toJson "image"),
                            ("data", toJson img.data),
                            ("mimeType", toJson img.mimeType)
                          ])
                        pure (.ok (okToolContent items))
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
