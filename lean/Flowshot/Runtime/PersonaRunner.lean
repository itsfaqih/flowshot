import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Persona
import Flowshot.Codeflow
import Flowshot.Inventory
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Driver
import Flowshot.Runtime.SurfaceDrivers
import Flowshot.Runtime.Explore

namespace Flowshot.Runtime.PersonaRunner

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Persona
open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Inventory
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore

private def safePersonaSlug (rawId : String) : String :=
  let cleaned := String.ofList (rawId.toList.map fun c => if c.isAlphanum || c == '-' || c == '_' then c else '_')
  let base := if cleaned.isEmpty then "persona" else cleaned
  if base == rawId && !rawId.isEmpty then base
  else base ++ "-" ++ (fnv1a64Hex rawId |>.take 6).toString

/-- Resolve `$ENV_VAR` tokens inside auth header values or login form inputs at runtime
    without ever writing resolved secret values to disk. -/
def resolveEnvRef (raw : String) : IO String := do
  let trimmed := raw.trimAscii.toString
  if trimmed.startsWith "$" then
    let varName := (trimmed.drop 1).toString.trimAscii.toString
    match ← IO.getEnv varName with
    | some v => pure v
    | none => throw (IO.userError s!"Environment variable `${varName}` is not set for persona auth")
  else if (trimmed.splitOn "$").length > 1 then
    -- Support inline prefixes like `"Bearer $ADMIN_TOKEN"`
    let parts := trimmed.splitOn "$"
    match parts with
    | first :: rest =>
        let mut out := first
        for seg in rest do
          let varChars := seg.toList.takeWhile (fun c => c.isAlphanum || c == '_')
          let tailChars := seg.toList.dropWhile (fun c => c.isAlphanum || c == '_')
          let varName := String.ofList varChars
          if varName.isEmpty then
            out := out ++ "$" ++ seg
          else
            match ← IO.getEnv varName with
            | some v => out := out ++ v ++ String.ofList tailChars
            | none => throw (IO.userError s!"Environment variable `${varName}` is not set for persona auth")
        pure out
    | [] => pure trimmed
  else
    pure raw

/-- Resolve all `$ENV_VAR` references in a persona's HTTP headers at runtime. -/
def resolvePersonaHeaders (p : PersonaSpec) : IO (List (String × String)) := do
  let mut out : Array (String × String) := #[]
  for (k, v) in p.headers do
    let resolved ← resolveEnvRef v
    out := out.push (k, resolved)
  pure out.toList

/-- Build a `WebBootstrapConfig` from a persona, resolving `$ENV_VAR` references inside header
    values and login form inputs at runtime (resolved secrets stay in memory, never on disk). -/
def personaWebBootstrap (persona : PersonaSpec) (defaultTarget : String) : IO WebBootstrapConfig := do
  let target := persona.startTarget.getD defaultTarget
  if persona.authKind == "session" && persona.sessionName.isNone then
    throw (IO.userError s!"Persona `{persona.id}` has authKind `session` but missing `sessionName`")
  let resolvedHeaders ← resolvePersonaHeaders persona
  let mut cookies : List (String × String) := []
  for (name, rawValue) in persona.cookies do
    let value ← resolveEnvRef rawValue
    cookies := cookies ++ [(name, value)]
  let mut loginSteps : List Action := []
  for step in persona.loginSteps do
    if step.kind == "fill" then
      let val ← resolveEnvRef (step.value.getD "")
      loginSteps := loginSteps ++ [{ step with value := some val }]
    else
      loginSteps := loginSteps ++ [step]
  pure {
    extraHeaders := resolvedHeaders
    cookies
    storageStatePath? := persona.storageStatePath.map System.FilePath.mk
    loginSteps
    expectLocation? := persona.expectLocation
    expectText? := persona.expectText
    loginTarget? := (if persona.loginSteps.isEmpty then none else some target)
  }

/-- Load `PersonaSpec` list from a JSON file (`{ "personas": [...] }` or `[...]`). -/
def loadPersonasFile (path : System.FilePath) : IO (List PersonaSpec) := do
  let raw ← IO.FS.readFile path
  match Json.parse raw with
  | .error e => throw (IO.userError s!"Invalid personas JSON `{path}`: {e}")
  | .ok j =>
      let arr? : Option (Array Json) :=
        ((j.getObjVal? "personas").bind Json.getArr?).toOption
        |>.orElse fun _ => j.getArr?.toOption
      match arr? with
      | none => throw (IO.userError s!"Expected personas array in `{path}`")
      | some arr =>
          arr.toList.mapM fun item =>
            match fromJson? item with
            | .ok p => pure p
            | .error e => throw (IO.userError s!"Invalid PersonaSpec: {e}")

/-- Run isolated multi-persona exploration across all personas and compute the verified
    Cross-Persona Access Matrix & RBAC Audit Report (`outDir/persona-matrix.json`). -/
def runMultiPersonaExplore (target : String) (personas : List PersonaSpec)
    (outDir : System.FilePath) (platform : String := "web")
    (sourceDir? : Option System.FilePath := none)
    (maxDepth : Nat := 2) (maxStates : Nat := 35) (maxSteps : Nat := 60)
    (cdp? : Option String := none) (quiet : Bool := true) (web : WebOptions := {})
    (destructiveKeywords : List String := ({} : ExplorerConfig).destructiveKeywords) :
    IO (PersonaMatrixReport × List PersonaGraphSummary) := do
  if personas.isEmpty then
    throw (IO.userError "At least one persona is required for multi-persona exploration")
  IO.FS.createDirAll (outDir / "personas")
  -- Write secret-sanitized persona manifest (`personas.json`)
  let sanitized := personas.map sanitizePersonaSpec
  IO.FS.writeFile (outDir / "personas.json") (Json.mkObj [("personas", toJson sanitized)]).pretty

  let staticHttpRoutes ←
    if platform == "http" then
      match sourceDir? with
      | some sd => do
          let inv ← extractStaticInventory sd
          pure ((filterInventoryForPlatform inv "http").filterMap fun t =>
            if t.pattern.startsWith "GET " then some ((t.pattern.drop 4).toString) else none)
      | none => pure []
    else pure []

  let mut summaries : Array PersonaGraphSummary := #[]
  for p in personas do
    let safeId := safePersonaSlug p.id
    let pOut := outDir / "personas" / safeId
    let pTarget := p.startTarget.getD target
    try
      let drv ←
        if platform == "http" then
          let hdrs ← resolvePersonaHeaders p
          createHttpDriver pTarget none staticHttpRoutes hdrs
        else
          -- Non-session personas use an ephemeral Chromium profile directory deleted on close so
          -- cookies and storage never leak across personas or repeated runs.
          let sessName? ←
            match p.authKind with
            | "session" =>
                match p.sessionName with
                | some s => pure (some s)
                | none => throw (IO.userError s!"Persona `{p.id}` has authKind `session` but missing `sessionName`")
            | _ => pure none
          let bootstrap? ←
            if p.authKind == "session" then pure none
            else some <$> personaWebBootstrap p target
          createCdpWebDriver pTarget platform sessName? cdp? none true bootstrap? web
      let _ ← exploreApp drv {
        outDir := pOut, sourceDir := sourceDir?, maxDepth, maxStates, maxSteps, quiet, destructiveKeywords
      }
      let bundle ← loadGraphBundle pOut
      let errs : List String ←
        try
          let raw ← IO.FS.readFile (pOut / "qa-report.json")
          match Json.parse raw with
          | .ok j => match (j.getObjVal? "errors").bind Json.getArr? with
              | .ok arr => pure (arr.toList.filterMap (fun v => v.getStr?.toOption))
              | .error _ => pure []
          | .error _ => pure []
        catch _ => pure []
      summaries := summaries.push {
        personaId := p.id, role := p.role, authKind := p.authKind,
        outDir := pOut.toString, discovered := bundle.states, transitions := bundle.transitions, stepErrors := errs
      }
    catch err =>
      summaries := summaries.push {
        personaId := p.id, role := p.role, authKind := p.authKind,
        outDir := pOut.toString, discovered := [], transitions := [], errors := [toString err]
      }

  let sumList := summaries.toList
  let matrix := auditPersonaAccess personas sumList target platform
  IO.FS.writeFile (outDir / "persona-matrix.json") (toJson matrix).pretty
  pure (matrix, sumList)

/-- Compute a Cross-Persona Access Matrix & RBAC Audit offline from existing explored directories
    (each entry is `(personaSpec, exploredDir)`). -/
def diffExploredPersonas (entries : List (PersonaSpec × System.FilePath))
    (target : String := "") (platform : String := "web") : IO PersonaMatrixReport := do
  let mut runs : Array PersonaGraphSummary := #[]
  for (sp, dir) in entries do
    let bundle ← loadGraphBundle dir
    runs := runs.push {
      personaId := sp.id, role := sp.role, authKind := sp.authKind,
      outDir := dir.toString, discovered := bundle.states, transitions := bundle.transitions
    }
  pure (auditPersonaAccess (entries.map (·.1)) runs.toList target platform)

end Flowshot.Runtime.PersonaRunner
