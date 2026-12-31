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

/-- Bootstrap an isolated `agent-browser` session for `persona` (guaranteed zero cookie/storage
    contamination between personas). Returns `(sessionName, shouldCloseOnFinish)`. -/
def preparePersonaWebSession (persona : PersonaSpec) (defaultTarget : String) (cdp? : Option String := none) :
    IO (String × Bool) := do
  let target := persona.startTarget.getD defaultTarget
  match persona.authKind with
  | "session" =>
      match persona.sessionName with
      | some s => pure (s, false) -- user-managed session, do not close
      | none => throw (IO.userError s!"Persona `{persona.id}` has authKind `session` but missing `sessionName`")
  | _ =>
      let safeId := safePersonaSlug persona.id
      let sess := s!"flowshot-p-{safeId}"
      -- Always start from a clean slate so no prior cookies/storage leak across personas
      let _ ← runAgentBrowser (some sess) cdp? #["close"]
      try
        if let some stPath := persona.storageStatePath then
          let (code, _, err) ← runAgentBrowser (some sess) cdp? #["state", "load", stPath]
          if code != 0 then
            throw (IO.userError s!"Persona `{persona.id}` state load `{stPath}` failed: {err.trimAscii}")
        if !persona.headers.isEmpty then
          let resolvedHdrs ← resolvePersonaHeaders persona
          let hdrJson := Json.mkObj (resolvedHdrs.map fun (k, v) => (k, toJson v))
          let (code, _, _) ← runAgentBrowser (some sess) cdp? #["set", "headers", hdrJson.compress]
          if code != 0 then
            throw (IO.userError s!"Persona `{persona.id}` set headers failed (exit {code})")
        if !persona.cookies.isEmpty then
          for (ck, cv) in persona.cookies do
            let resolvedV ← resolveEnvRef cv
            let (code, _, _) ← runAgentBrowser (some sess) cdp? #["cookies", "set", ck, resolvedV, "--url", target]
            if code != 0 then
              throw (IO.userError s!"Persona `{persona.id}` cookies set `{ck}` failed (exit {code})")
        if !persona.loginSteps.isEmpty then
          let (oCode, _, oErr) ← runAgentBrowser (some sess) cdp? #["open", target]
          if oCode != 0 then
            throw (IO.userError s!"Persona `{persona.id}` login open failed: {oErr.trimAscii}")
          waitForPageSettle (some sess) cdp?
          for step in persona.loginSteps do
            if step.kind == "navigate" then
              let (nCode, _, nErr) ← runAgentBrowser (some sess) cdp? #["open", step.target]
              if nCode != 0 then
                throw (IO.userError s!"Persona `{persona.id}` login navigate `{step.target}` failed: {nErr.trimAscii}")
              waitForPageSettle (some sess) cdp?
            else if step.kind == "fill" then
              let rawVal := step.value.getD ""
              let val ← resolveEnvRef rawVal
              let (code, _, _) ← runAgentBrowser (some sess) cdp? #["fill", step.target, val]
              if code != 0 then
                throw (IO.userError s!"Persona `{persona.id}` login fill `{step.target}` failed (exit {code})")
            else if step.kind == "press" then
              let (code, _, _) ← runAgentBrowser (some sess) cdp? #["press", step.target]
              if code != 0 then
                throw (IO.userError s!"Persona `{persona.id}` login press `{step.target}` failed (exit {code})")
            else if step.kind == "wait" then
              let ms := step.target.toNat?.getD 300
              let _ ← runAgentBrowser (some sess) cdp? #["wait", toString ms]
              pure ()
            else
              if step.target.contains ':' && !step.target.startsWith "#" && !step.target.startsWith "." then
                let (cCode, cOut, cErr) ← runAgentBrowser (some sess) cdp? #["eval", clickByTargetJs step.target]
                if cCode != 0 || (cOut.splitOn "ERR:").length > 1 then
                  throw (IO.userError s!"Persona `{persona.id}` login click `{step.target}` failed: {cErr.trimAscii}")
              else
                let (cCode, _, cErr) ← runAgentBrowser (some sess) cdp? #["click", step.target]
                if cCode != 0 then
                  throw (IO.userError s!"Persona `{persona.id}` login click `{step.target}` failed: {cErr.trimAscii}")
              waitForPageSettle (some sess) cdp? 4
        pure (sess, true)
      catch err =>
        try
          let _ ← runAgentBrowser (some sess) cdp? #["close"]
          pure ()
        catch _ => pure ()
        throw err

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
    (cdp? : Option String := none) (quiet : Bool := true) :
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
    let mut sessToClose? : Option String := none
    try
      let drv ←
        if platform == "http" then
          let hdrs ← resolvePersonaHeaders p
          createHttpDriver pTarget none staticHttpRoutes hdrs
        else
          let (sess, shouldClose) ← preparePersonaWebSession p target cdp?
          if shouldClose then sessToClose? := some sess
          createAgentBrowserDriver pTarget platform (some sess) cdp? none true
      let _ ← exploreApp drv {
        outDir := pOut, sourceDir := sourceDir?, maxDepth, maxStates, maxSteps, quiet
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
        outDir := pOut.toString, discovered := bundle.states, transitions := bundle.transitions, errors := errs
      }
    catch err =>
      summaries := summaries.push {
        personaId := p.id, role := p.role, authKind := p.authKind,
        outDir := pOut.toString, discovered := [], transitions := [], errors := [toString err]
      }
    if let some s := sessToClose? then
      let _ ← runAgentBrowser (some s) cdp? #["close"]
      pure ()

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
