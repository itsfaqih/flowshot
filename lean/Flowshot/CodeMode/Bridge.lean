import Lean.Data.Json
import Flowshot.Runtime.Engine
import Flowshot.CodeMode.Catalog
import Flowshot.CodeMode.Policy
import Flowshot.CodeMode.Output
import Flowshot.CodeMode.Images
import Flowshot.CodeMode.Operations
import Flowshot.CodeMode.JsEval

namespace Flowshot.CodeMode

open Lean (Json ToJson toJson)

private def attachImageHandles (val : Json) (handles : Array ImageHandle) : Json :=
  if h0 : handles.size = 0 then val
  else if handles.size = 1 then
    let hJson := toJson handles[0]
    match val with
    | .obj _ => val.setObjVal! "image" hJson
    | _ => Json.mkObj [("value", val), ("image", hJson)]
  else
    let firstJson := toJson handles[0]
    let allJson := Json.arr (handles.map toJson)
    match val with
    | .obj _ => (val.setObjVal! "image" firstJson).setObjVal! "images" allJson
    | _ => Json.mkObj [("value", val), ("image", firstJson), ("images", allJson)]

/-- Execute a sandboxed Code Mode JavaScript script against the shared Flowshot engine context.
    Base64 image payloads are stored in an execution-local `ImageStore`; scripts only ever see
    opaque `{ handle, mimeType }` descriptors, and emitted/returned handles resolve back to MCP
    image attachments (capped at `maxEmittedImages`). -/
def executeCodeMode (ctx : Flowshot.Runtime.Engine.EngineContext) (readOnlyMode : Bool)
    (code : String) (limits : ExecLimits := {}) :
    IO (Except String (String × Array ImageAttachment)) := do
  let storeRef ← IO.mkRef ({} : ImageStore)
  let handler : HostHandler := fun effect => do
    match effect with
    | .callOp opName args =>
        match findOpMeta opName with
        | none => pure (.error s!"Unknown operation: {opName}")
        | some spec =>
            match authorizeOp (modeOfReadOnly readOnlyMode) spec args with
            | .error perr => pure (.error perr.message)
            | .ok () =>
                match validateArgs spec args with
                | .error msg => pure (.error msg)
                | .ok () =>
                    try
                      let outcome ← dispatchOperation ctx opName args
                      let mut handles : Array ImageHandle := #[]
                      for img in outcome.images do
                        let st ← storeRef.get
                        let (h, st') := registerImage st img
                        storeRef.set st'
                        handles := handles.push h
                      pure (.ok (attachImageHandles outcome.value handles))
                    catch err =>
                      pure (.error (toString err))
    | .searchOps query? =>
        pure (.ok (searchCatalog readOnlyMode query?))
    | .describeOp name =>
        pure (describeOperation readOnlyMode name)
    | .emitImage refJson =>
        match extractHandleId refJson with
        | none =>
            pure (.error "emitImage requires an image handle returned by a codemode operation")
        | some id =>
            let st ← storeRef.get
            match emitHandle st id with
            | .error e => pure (.error e)
            | .ok st' =>
                storeRef.set st'
                pure (.ok (Json.mkObj [("emitted", toJson id)]))
    | .log _ _ =>
        pure (.ok Json.null)
  match ← runScript limits handler code with
  | .error e => pure (.error e)
  | .ok out =>
      let text := formatExecText out.consoleLines out.returnValue out.returnIsString out.returnRawString out.returnIsUndefined
      let finalImages := resolveFinalImages (← storeRef.get) out.returnValue
      pure (.ok (text, finalImages))

/-- Single Cloudflare-style Code Mode MCP tool schema (`code`), tailored to the active transport
    (all 27 operations on stdio, or 9 read-only workspace-pinned operations on HTTP `/mcp`). -/
def codeToolDefinition (readOnlyMode : Bool) : Lean.Json :=
  let scopeLine :=
    if readOnlyMode then
      "Transport scope: HTTP `/mcp` read-only mode (9 workspace-pinned operations; directory path overrides and command-spawning operations are disabled)."
    else
      "Transport scope: local stdio `flowshot mcp` (all 27 Flowshot operations)."
  let decls := renderTsDeclarations readOnlyMode
  let desc :=
    "Execute sandboxed JavaScript against Flowshot's `codemode` API instead of invoking many individual MCP tools.\n" ++
    scopeLine ++ "\n\n" ++
    "Usage:\n" ++
    "- Pass either `async () => { ... }` (auto-invoked) or top-level statements with `await` and `return`.\n" ++
    "- Call `await codemode.search(query?)` to discover operations and `await codemode.describe(name)` for full parameter docs.\n" ++
    "- Image-producing operations return opaque `{ handle, mimeType }` descriptors (never base64). Returning a handle automatically attaches its PNG as an MCP image block (up to 4 per execution), or call `codemode.emitImage(ref)`.\n" ++
    "- Text output is capped at 24,000 characters (~6,000 estimated tokens) and suffixed with `--- TRUNCATED ---` when truncated.\n\n" ++
    "```ts\n" ++ decls ++ "\n```"
  Json.mkObj [
    ("name", toJson "code"),
    ("description", toJson desc),
    ("inputSchema", Json.mkObj [
      ("type", toJson "object"),
      ("properties", Json.mkObj [
        ("code", Json.mkObj [
          ("type", toJson "string"),
          ("description", toJson "JavaScript code to execute against the `codemode` namespace. Supports `async () => { ... }` or top-level `await`/`return`.")
        ])
      ]),
      ("required", toJson (["code"] : List String))
    ]),
    ("annotations", Json.mkObj [
      ("readOnlyHint", toJson readOnlyMode),
      ("destructiveHint", toJson false),
      ("openWorldHint", toJson (!readOnlyMode))
    ])
  ]

end Flowshot.CodeMode
