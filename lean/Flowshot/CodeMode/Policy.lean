import Lean.Data.Json
import Flowshot.CodeMode.Catalog

namespace Flowshot.CodeMode

open Lean (Json)

/-- Transport mode for Code Mode authorization decisions. -/
inductive TransportMode
  | localStdio
  | readOnlyHttp
  deriving Repr, DecidableEq, Inhabited

def modeOfReadOnly (readOnlyMode : Bool) : TransportMode :=
  if readOnlyMode then .readOnlyHttp else .localStdio

/-- Directory/file path override keys that are forbidden on the read-only HTTP transport. -/
def httpForbiddenPathKeys : List String :=
  [ "outputDir", "sourceDir", "traceDir", "baselineTraceDir", "currentTraceDir"
  , "workspaceDir", "beforeTraceDir", "afterTraceDir", "personasFile" ]

/-- Return the first path-override key carrying a non-empty string value, if any. Checks both
    parameters marked `pathOverride` on the operation and the fixed HTTP forbidden key list. -/
def pathOverrideViolation (op : OperationMeta) (args : Lean.Json) : Option String :=
  let paramKeys := (op.params.filter (fun p => p.role == .pathOverride)).map (fun p => p.name)
  let keys := httpForbiddenPathKeys ++ paramKeys
  keys.find? fun k =>
    match (args.getObjVal? k).bind Json.getStr? with
    | .ok s => !s.trimAscii.toString.isEmpty
    | .error _ => false

/-- Structured authorization failures for Code Mode operation dispatch. -/
inductive PolicyError
  | unknownOp (name : String)
  | forbiddenOnHttp (name : String)
  | pathOverrideForbidden (param : String)
  deriving Repr, DecidableEq, Inhabited

def PolicyError.message : PolicyError → String
  | .unknownOp name => s!"Unknown operation: {name}"
  | .forbiddenOnHttp name =>
      s!"Operation `{name}` is disabled on HTTP /mcp (use local stdio `flowshot mcp`)"
  | .pathOverrideForbidden param =>
      s!"Directory path override `{param}` is disabled on HTTP /mcp; queries are pinned to the active workspace"

/-- Authorize an operation on a transport: HTTP allows only `http := .allowed` operations with
    no non-empty path-override arguments; local stdio allows every catalog operation. -/
def authorizeOp (mode : TransportMode) (op : OperationMeta) (args : Lean.Json) :
    Except PolicyError Unit :=
  match mode with
  | .localStdio => .ok ()
  | .readOnlyHttp =>
      if op.http != .allowed then
        .error (.forbiddenOnHttp op.name)
      else
        match pathOverrideViolation op args with
        | some param => .error (.pathOverrideForbidden param)
        | none => .ok ()

end Flowshot.CodeMode
