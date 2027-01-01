import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Trace
import Flowshot.Protocol
import Flowshot.UrlPattern

namespace Flowshot.Persona

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Trace (redactedPlaceholder isSensitiveHeader)
open Flowshot.UrlPattern

-- ============================================================================
-- 1. First-Principles Multi-Persona Product State Graph Model (P × S)
-- ============================================================================

/-- Secret-safe persona identity and authentication strategy.
    Raw credentials are never persisted to disk; headers/login inputs reference `$ENV_VAR`
    or local `storageState` files and are redacted in all serialized reports. -/
structure PersonaSpec where
  id : String
  role : String := "user"            -- e.g. "anonymous" | "viewer" | "member" | "admin"
  authKind : String := "anonymous"   -- "anonymous" | "storage_state" | "session" | "headers" | "login_steps"
  storageStatePath : Option String := none
  sessionName : Option String := none
  headers : List (String × String) := []        -- values may use "$ENV_VAR" resolved at runtime
  cookies : List (String × String) := []
  loginSteps : List Action := []                -- fill values may use "$ENV_VAR" resolved at runtime
  expectLocation : Option String := none        -- where the login must end, like "/home"
  expectText : Option String := none            -- text the page must show once logged in
  startTarget : Option String := none           -- optional persona-specific landing URL
  allowedPatterns : List String := []           -- routes/locations this persona MUST be able to reach
  forbiddenPatterns : List String := []         -- routes/locations this persona MUST NOT reach (RBAC boundary)
  deriving Repr, BEq, Inhabited

/-- Summary of a single persona's isolated state-graph exploration. -/
structure PersonaGraphSummary where
  personaId : String
  role : String
  authKind : String
  outDir : String
  discovered : List DiscoveredState
  transitions : List Transition
  /-- What kept the persona from being explored at all: the login or the first page failed. -/
  errors : List String := []
  /-- Errors met on the way in a run that did work. -/
  stepErrors : List String := []
  deriving Repr, BEq, Inhabited

/-- One row in the cross-persona Access Matrix for a canonical location/route. -/
structure LocationAccessRow where
  location : String
  reachableBy : List String
  unreachableBy : List String
  exclusiveTo : Option String := none           -- `some p` when only persona `p` can reach this location
  controlsByPersona : List (String × List String) := []
  /-- Personas that reached this location while none of its controls were tried: it lies at the depth
      or step limit, or has no controls. Nothing is known about what they can do here. -/
  controlsNotTried : List String := []
  deriving Repr, BEq, Inhabited

/-- A verified RBAC / authorization or auth-gate finding across personas. -/
structure AccessFinding where
  severity : String      -- "critical" | "warning" | "info"
  kind : String          -- "forbidden_leak" | "missing_expected" | "role_exclusive_diff" | "auth_error" | "step_errors"
  personaId : String
  location : String
  summary : String
  replayPath : List Action := []
  deriving Repr, BEq, Inhabited

/-- Complete cross-persona differential matrix and RBAC audit report. -/
structure PersonaMatrixReport where
  version : Nat := 1
  target : String
  platform : String
  personas : List String
  locationRows : List LocationAccessRow
  findings : List AccessFinding
  passed : Bool
  deriving Repr, BEq, Inhabited

-- ============================================================================
-- 2. Verified Secret Sanitization for Persona Configs
-- ============================================================================

/-- True iff `v` is strictly a `$ENV_VAR` reference (`$` followed by `[A-Za-z_][A-Za-z0-9_]*`).
    Rejects arbitrary `$`-prefixed literals like `$ecret123!` or bcrypt hashes `$2b$10$...`. -/
def isStrictEnvVarRef (v : String) : Bool :=
  match v.toList with
  | '$' :: first :: rest =>
      (first.isAlpha || first == '_') && rest.all (fun c => c.isAlphanum || c == '_')
  | _ => false

private def sanitizeSecretVal (v : String) : String :=
  if isStrictEnvVarRef v then v else redactedPlaceholder

/-- Strip all raw secrets from a `PersonaSpec` before writing reports/manifests to disk.
    Preserves `$ENV_VAR` references while replacing literal header/cookie/fill values with `[REDACTED]`. -/
def sanitizePersonaSpec (p : PersonaSpec) : PersonaSpec :=
  { p with
    headers := p.headers.map fun (k, v) =>
      if isSensitiveHeader k then (k, sanitizeSecretVal v) else (k, v)
    cookies := p.cookies.map fun (k, v) => (k, sanitizeSecretVal v)
    loginSteps := p.loginSteps.map fun a =>
      if a.kind == "fill" then
        { a with value := a.value.map sanitizeSecretVal }
      else a
  }

-- ============================================================================
-- 3. Pure Verified Multi-Persona Diff Matrix & RBAC Auditor
-- ============================================================================

private def stripHttpMethodPrefix (s : String) : String :=
  match s.splitOn " " with
  | [m, rest] =>
      let mu := m.toUpper
      if ["GET", "POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"].contains mu && rest.startsWith "/" then rest
      else s
  | _ => s

/-- Check whether a discovered location matches an expected/forbidden pattern
    (exact match, prefix match on segment boundary, wildcard `*`, or HTTP method-optional path match). -/
def locationMatchesAccessPattern (loc pattern : String) : Bool :=
  let lRaw := loc.trimAscii.toString
  let pRaw := pattern.trimAscii.toString
  -- If pattern omits HTTP method (starts with `/`) while location has `"GET /..."`, compare path portions cleanly
  let (l, p) :=
    if pRaw.startsWith "/" && !lRaw.startsWith "/" then (stripHttpMethodPrefix lRaw, pRaw)
    else (lRaw, pRaw)
  if p.isEmpty then false
  else if l == p then true
  else if p.endsWith "/*" then
    let pref := (p.dropEnd 2).toString
    l == pref || l.startsWith (pref ++ "/")
  else if p.endsWith "*" then
    let pref := (p.dropEnd 1).toString
    l.startsWith pref
  else
    -- Segment-wise pattern match supporting `:id` / `:slug` / `:param`
    let lSegs := (l.splitOn "/").filter (!·.isEmpty)
    let pSegs := (p.splitOn "/").filter (!·.isEmpty)
    lSegs.length == pSegs.length &&
      (lSegs.zip pSegs).all fun (ls, ps) =>
        ps.startsWith ":" || ls == ps

private def dedupStrings (xs : List String) : List String :=
  let sorted := (xs.toArray.qsort (· < ·)).toList
  sorted.foldl (fun acc x => if acc.contains x then acc else acc ++ [x]) []

/-- Collect all distinct canonical non-error locations across all explored personas. -/
def allMatrixLocations (runs : List PersonaGraphSummary) : List String :=
  let raw := runs.flatMap fun r =>
    r.discovered.filterMap fun s =>
      if s.location.startsWith "error:" || s.location.startsWith "external:" then none
      else some s.location
  dedupStrings raw

/-- Build the cross-persona Location Access Matrix (which personas reach each location and what controls they see). -/
def buildLocationMatrix (runs : List PersonaGraphSummary) : List LocationAccessRow :=
  let locs := allMatrixLocations runs
  locs.map fun loc =>
    let reachable := runs.filterMap fun r =>
      if r.discovered.any (fun s => s.location == loc) then some r.personaId else none
    let unreachable := runs.filterMap fun r =>
      if r.discovered.any (fun s => s.location == loc) then none else some r.personaId
    let excl := match reachable with
      | [single] => some single
      | _ => none
    let ctrls := runs.filterMap fun r =>
      let stateIds := (r.discovered.filter (fun s => s.location == loc)).map (·.id)
      if stateIds.isEmpty then none
      else
        let names := dedupStrings (r.transitions.filterMap fun tr =>
          if stateIds.contains tr.fromState then some (tr.action.role ++ ":" ++ tr.action.name)
          else none)
        if names.isEmpty then none else some (r.personaId, names)
    { location := loc, reachableBy := reachable, unreachableBy := unreachable,
      exclusiveTo := excl, controlsByPersona := ctrls
      controlsNotTried := reachable.filter fun p => !ctrls.any (·.1 == p) }

/-- Audit RBAC boundaries across all personas:
    1. `forbidden_leak` (critical): persona reached a state matching `forbiddenPatterns`
    2. `missing_expected` (warning): persona failed to reach a state matching `allowedPatterns`
    3. `auth_error` (critical): the login or the first page failed, so nothing was explored
    4. `step_errors` (warning): the run worked and met errors on the way. -/
def auditPersonaAccess (specs : List PersonaSpec) (runs : List PersonaGraphSummary)
    (target platform : String) : PersonaMatrixReport :=
  let rows := buildLocationMatrix runs
  let personaIds := runs.map (·.personaId)
  let specFindings := specs.flatMap fun sp =>
    match runs.find? (fun r => r.personaId == sp.id) with
    | none => []
    | some run =>
        let leaks := sp.forbiddenPatterns.flatMap fun pat =>
          run.discovered.filterMap fun st =>
            if !st.location.startsWith "error:" && locationMatchesAccessPattern st.location pat then
              some {
                severity := "critical"
                kind := "forbidden_leak"
                personaId := sp.id
                location := st.location
                summary := s!"RBAC LEAK: persona `{sp.id}` ({sp.role}) reached forbidden location `{st.location}` (matched `{pat}`)"
                replayPath := st.replayPath
              }
            else none
        let missing := sp.allowedPatterns.filterMap fun pat =>
          let ok := run.discovered.any fun st =>
            !st.location.startsWith "error:" && locationMatchesAccessPattern st.location pat
          if ok then none
          else
            some {
              severity := "warning"
              kind := "missing_expected"
              personaId := sp.id
              location := pat
              summary := s!"Persona `{sp.id}` ({sp.role}) did not reach expected allowed location `{pat}`"
              replayPath := []
            }
        let authErrs : List AccessFinding :=
          if !run.errors.isEmpty || run.discovered.all (·.location.startsWith "error:") then
            [{ severity := "critical"
               kind := "auth_error"
               personaId := sp.id
               location := target
               summary := s!"Persona `{sp.id}` ({sp.role}) could not be explored: {(run.errors ++ run.stepErrors).headD "no state was reached"}"
               replayPath := [] }]
          else if !run.stepErrors.isEmpty then
            [{ severity := "warning"
               kind := "step_errors"
               personaId := sp.id
               location := target
               summary := s!"Persona `{sp.id}` ({sp.role}) met {run.stepErrors.length} error(s) on the way, the first: {run.stepErrors.headD ""}"
               replayPath := [] }]
          else []
        leaks ++ missing ++ authErrs
  let passed := !specFindings.any (fun f => f.severity == "critical")
  { target, platform, personas := personaIds, locationRows := rows, findings := specFindings, passed }

-- ============================================================================
-- 4. JSON Codecs
-- ============================================================================

private def kvListToJson (ps : List (String × String)) : Json :=
  Json.arr (ps.map fun (k, v) => Json.mkObj [("name", toJson k), ("value", toJson v)]).toArray

private def kvListFromJson (j : Json) : List (String × String) :=
  match j with
  | .obj m => m.toList.filterMap fun (k, v) => v.getStr?.toOption.map (k, ·)
  | .arr arr => arr.toList.filterMap fun item =>
      match (item.getObjVal? "name").bind Json.getStr?, (item.getObjVal? "value").bind Json.getStr? with
      | .ok k, .ok v => some (k, v)
      | _, _ => none
  | _ => []

instance : ToJson PersonaSpec where
  toJson raw :=
    let p := sanitizePersonaSpec raw
    Json.mkObj [
      ("id", toJson p.id), ("role", toJson p.role), ("authKind", toJson p.authKind),
      ("storageStatePath", match p.storageStatePath with | some s => toJson s | none => Json.null),
      ("sessionName", match p.sessionName with | some s => toJson s | none => Json.null),
      ("headers", kvListToJson p.headers),
      ("cookies", kvListToJson p.cookies),
      ("loginSteps", toJson p.loginSteps),
      ("expectLocation", toJson p.expectLocation),
      ("expectText", toJson p.expectText),
      ("startTarget", match p.startTarget with | some s => toJson s | none => Json.null),
      ("allowedPatterns", toJson p.allowedPatterns),
      ("forbiddenPatterns", toJson p.forbiddenPatterns)
    ]

/-- Keys of a persona; `outputDir` is read by `diff_personas`. -/
private def personaKeys : List String :=
  ["id", "role", "authKind", "storageStatePath", "sessionName", "headers", "cookies", "loginSteps",
   "expectLocation", "expectText", "startTarget", "allowedPatterns", "forbiddenPatterns", "outputDir"]

instance : FromJson PersonaSpec where
  fromJson? j := do
    let id ← (j.getObjVal? "id").bind Json.getStr?
    if let .obj fields := j then
      for (key, _) in fields.toList do
        if !personaKeys.contains key then
          throw s!"persona `{id}` has an unknown key `{key}`. It takes: {String.intercalate ", " personaKeys}"
    let role := (j.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "user"
    let storageStatePath := (j.getObjVal? "storageStatePath").bind Json.getStr? |>.toOption
    let sessionName := (j.getObjVal? "sessionName").bind Json.getStr? |>.toOption
    let headers := (j.getObjVal? "headers").toOption.map kvListFromJson |>.getD []
    let cookies := (j.getObjVal? "cookies").toOption.map kvListFromJson |>.getD []
    let loginSteps ← match Flowshot.Protocol.parseWrittenSteps j "loginSteps" with
      | .ok steps => pure steps
      | .error e => throw s!"persona `{id}`: {e}"
    let defaultAuth :=
      if storageStatePath.isSome then "storage_state"
      else if sessionName.isSome then "session"
      else if !loginSteps.isEmpty then "login_steps"
      else if !headers.isEmpty || !cookies.isEmpty then "headers"
      else "anonymous"
    let authKind := (j.getObjVal? "authKind").bind Json.getStr? |>.toOption |>.getD defaultAuth
    let startTarget := (j.getObjVal? "startTarget").bind Json.getStr? |>.toOption
    let strArr (k : String) := match (j.getObjVal? k).bind Json.getArr? with
      | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
      | .error _ => []
    pure {
      id, role, authKind, storageStatePath, sessionName, headers, cookies, loginSteps,
      expectLocation := (j.getObjValAs? String "expectLocation").toOption
      expectText := (j.getObjValAs? String "expectText").toOption
      startTarget, allowedPatterns := strArr "allowedPatterns", forbiddenPatterns := strArr "forbiddenPatterns"
    }

instance : ToJson LocationAccessRow where
  toJson r := Json.mkObj [
    ("location", toJson r.location),
    ("reachableBy", toJson r.reachableBy),
    ("unreachableBy", toJson r.unreachableBy),
    ("exclusiveTo", match r.exclusiveTo with | some s => toJson s | none => Json.null),
    ("controlsByPersona", Json.mkObj (r.controlsByPersona.map fun (p, cs) => (p, toJson cs))),
    ("controlsNotTried", toJson r.controlsNotTried)
  ]

instance : ToJson AccessFinding where
  toJson f := Json.mkObj [
    ("severity", toJson f.severity), ("kind", toJson f.kind),
    ("personaId", toJson f.personaId), ("location", toJson f.location),
    ("summary", toJson f.summary), ("replayPath", toJson f.replayPath)
  ]

instance : ToJson PersonaMatrixReport where
  toJson r := Json.mkObj [
    ("version", toJson r.version), ("target", toJson r.target),
    ("platform", toJson r.platform), ("personas", toJson r.personas),
    ("passed", toJson r.passed),
    ("locationCount", toJson r.locationRows.length),
    ("findingCount", toJson r.findings.length),
    ("locationRows", toJson r.locationRows),
    ("findings", toJson r.findings)
  ]

-- ============================================================================
-- 5. Machine-Checked Lean 4 Theorems (0 sorryAx)
-- ============================================================================

/-- Every persona in a LocationAccessRow is classified as either reachable or unreachable (exact partition). -/
theorem locationRow_partition_count (runs : List PersonaGraphSummary) (loc : String) :
    let reach := runs.filterMap fun r => if r.discovered.any (fun s => s.location == loc) then some r.personaId else none
    let unreach := runs.filterMap fun r => if r.discovered.any (fun s => s.location == loc) then none else some r.personaId
    reach.length + unreach.length = runs.length := by
  induction runs with
  | nil => simp
  | cons r rest ih =>
      dsimp only at ih ⊢
      simp only [List.filterMap_cons, List.length_cons]
      by_cases h : r.discovered.any (fun s => s.location == loc) = true
      · simp only [h, ↓reduceIte, List.length_cons]
        omega
      · simp only [h, Bool.false_eq_true, ↓reduceIte, List.length_cons]
        omega

/-- `sanitizePersonaSpec` never leaves a raw literal secret in a sensitive header
    (only strict `$ENV_VAR` identifiers or `[REDACTED]`). -/
theorem sanitizePersonaSpec_headers_safe (p : PersonaSpec) (k v : String)
    (hmem : (k, v) ∈ (sanitizePersonaSpec p).headers) (hsens : isSensitiveHeader k = true) :
    isStrictEnvVarRef v = true ∨ v = redactedPlaceholder := by
  simp only [sanitizePersonaSpec, List.mem_map] at hmem
  rcases hmem with ⟨⟨k0, v0⟩, _, heq⟩
  dsimp only at heq
  split at heq
  · injection heq with hk hv
    subst hv
    unfold sanitizeSecretVal
    split
    · next href => exact Or.inl href
    · exact Or.inr rfl
  · next hnot =>
    injection heq with hk hv
    subst hk
    exact absurd hsens hnot

/-- Multi-persona RBAC auditing is deterministic. -/
theorem auditPersonaAccess_deterministic {s1 s2 : List PersonaSpec} {r1 r2 : List PersonaGraphSummary}
    {t p : String} (hs : s1 = s2) (hr : r1 = r2) :
    auditPersonaAccess s1 r1 t p = auditPersonaAccess s2 r2 t p := by
  subst hs; subst hr; rfl

end Flowshot.Persona
