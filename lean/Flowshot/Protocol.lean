import Lean.Data.Json
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Coverage

namespace Flowshot.Protocol

open Lean (Json ToJson FromJson toJson fromJson?)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Coverage

-- ============================================================================
-- JSON Codecs
-- ============================================================================

def liveFeedbackRoles : List String := ["status", "alert", "log", "progressbar"]

def extractFlag (j : Json) (key : String) : List String :=
  match j.getObjVal? key with
  | .ok (.bool true) => [key]
  | .ok (.str s) =>
      if s == "mixed" then [s!"{key}=mixed"]
      else if !s.isEmpty && s != "false" then [s!"{key}={s}"]
      else []
  | _ => []

partial def hasNonEmptyText (j : Json) : Bool :=
  match j with
  | .str s => !s.trimAscii.toString.isEmpty
  | .obj _ =>
      let ownText :=
        match j.getObjVal? "text" with
        | .ok (.str s) => !s.trimAscii.toString.isEmpty
        | _ => false
      if ownText then true
      else
        match j.getObjVal? "children" with
        | .ok (.arr arr) => arr.toList.any hasNonEmptyText
        | _ => false
  | _ => false

partial def parseA11yNode (j : Json) : Except String A11yNode := do
  match j with
  | .str _ => pure (.node "text" none [] [])
  | .obj _ =>
      let role ← j.getObjValAs? String "role"
      let level : Option Nat ←
        match j.getObjVal? "level" with
        | .ok (.num n) =>
            if n.exponent == 0 && n.mantissa >= 0 then
              pure (some n.mantissa.toNat)
            else
              pure none
        | _ => pure none
      let explicitStates : List String :=
        match j.getObjValAs? (List String) "states" with
        | .ok ss => ss
        | .error _ => []
      let derivedFlags :=
        extractFlag j "checked" ++
        extractFlag j "selected" ++
        extractFlag j "pressed" ++
        extractFlag j "expanded" ++
        extractFlag j "disabled" ++
        extractFlag j "current"
      let liveFlag :=
        if liveFeedbackRoles.contains role && hasNonEmptyText j then ["nonempty"] else []
      let states := explicitStates ++ derivedFlags ++ liveFlag
      let children : List A11yNode ←
        match j.getObjVal? "children" with
        | .ok (.arr arr) => arr.toList.mapM parseA11yNode
        | _ => pure []
      pure (.node role level states children)
  | _ => throw "Expected accessibility node object or text string"

def parseA11yTree (j : Json) : Except String (List A11yNode) := do
  match j with
  | .arr arr => arr.toList.mapM parseA11yNode
  | _ => throw "Expected JSON array of accessibility nodes"

instance : ToJson Action where
  toJson a :=
    let base :=
      [ ("kind", toJson a.kind)
      , ("role", toJson a.role)
      , ("name", toJson a.name)
      , ("target", toJson a.target)
      ]
    let fields := match a.value with
      | some v => base ++ [("value", toJson v)]
      | none => base
    Json.mkObj fields

instance : FromJson Action where
  fromJson? j := do
    let kind ← j.getObjValAs? String "kind"
    let role ← j.getObjValAs? String "role"
    let name ← j.getObjValAs? String "name"
    let target ← j.getObjValAs? String "target"
    let value : Option String :=
      match j.getObjVal? "value" with
      | .ok (.str s) => some s
      | _ => none
    pure { kind, role, name, target, value }

instance : ToJson Transition where
  toJson tr := Json.mkObj
    [ ("fromState", toJson tr.fromState)
    , ("action", toJson tr.action)
    , ("toState", toJson tr.toState)
    ]

instance : FromJson Transition where
  fromJson? j := do
    let fromState ← j.getObjValAs? String "fromState"
    let action ← j.getObjValAs? Action "action"
    let toState ← j.getObjValAs? String "toState"
    pure { fromState, action, toState }

instance : ToJson DiscoveredState where
  toJson st := Json.mkObj
    [ ("id", toJson st.id)
    , ("title", toJson st.title)
    , ("location", toJson st.location)
    , ("depth", toJson st.depth)
    , ("replayPath", toJson st.replayPath)
    ]

instance : FromJson DiscoveredState where
  fromJson? j := do
    let id ← j.getObjValAs? String "id"
    let title ← j.getObjValAs? String "title"
    let location ← j.getObjValAs? String "location"
    let depth ← j.getObjValAs? Nat "depth"
    let replayPath ← j.getObjValAs? (List Action) "replayPath"
    pure { id, title, location, depth, replayPath }

instance : ToJson PendingWork where
  toJson w := Json.mkObj
    [ ("fromState", toJson w.fromState)
    , ("depth", toJson w.depth)
    , ("replayPath", toJson w.replayPath)
    , ("action", toJson w.action)
    ]

instance : FromJson PendingWork where
  fromJson? j := do
    let fromState ← j.getObjValAs? String "fromState"
    let depth ← j.getObjValAs? Nat "depth"
    let replayPath ← j.getObjValAs? (List Action) "replayPath"
    let action ← j.getObjValAs? Action "action"
    pure { fromState, depth, replayPath, action }

instance : ToJson ExploreError where
  toJson e := Json.mkObj
    [ ("fromState", toJson e.fromState)
    , ("action", toJson e.action)
    , ("message", toJson e.message)
    ]

instance : ToJson StaticTarget where
  toJson t := Json.mkObj
    [ ("id", toJson t.id)
    , ("kind", toJson t.kind)
    , ("pattern", toJson t.pattern)
    , ("sourceFile", toJson t.sourceFile)
    ]

instance : FromJson StaticTarget where
  fromJson? j := do
    let id ← j.getObjValAs? String "id"
    let kind ← j.getObjValAs? String "kind"
    let pattern ← j.getObjValAs? String "pattern"
    let sourceFile ← j.getObjValAs? String "sourceFile"
    pure { id, kind, pattern, sourceFile }

instance : ToJson ChecklistItem where
  toJson c := Json.mkObj
    [ ("stateId", toJson c.stateId)
    , ("title", toJson c.title)
    , ("location", toJson c.location)
    , ("depth", toJson c.depth)
    , ("replayPath", toJson c.replayPath)
    , ("outgoingTransitions", toJson c.outgoingTransitions)
    , ("matchedTargetIds", toJson c.matchedTargetIds)
    ]

instance : ToJson CoverageReport where
  toJson r := Json.mkObj
    [ ("complete", toJson r.complete)
    , ("budgetExhausted", toJson r.budgetExhausted)
    , ("discoveredCount", toJson r.discoveredCount)
    , ("transitionCount", toJson r.transitionCount)
    , ("coveredTargets", toJson r.coveredTargets)
    , ("uncoveredTargets", toJson r.uncoveredTargets)
    , ("checklist", toJson r.checklist)
    ]

def parseConfig (j : Json) : ExplorerConfig :=
  let defaults : ExplorerConfig := {}
  let maxStates := match j.getObjValAs? Nat "maxStates" with | .ok n => n | .error _ => defaults.maxStates
  let maxDepth := match j.getObjValAs? Nat "maxDepth" with | .ok n => n | .error _ => defaults.maxDepth
  let maxSteps := match j.getObjValAs? Nat "maxSteps" with | .ok n => n | .error _ => defaults.maxSteps
  let keywords := match j.getObjValAs? (List String) "destructiveKeywords" with
    | .ok ks => ks
    | .error _ => defaults.destructiveKeywords
  { maxStates, maxDepth, maxSteps, destructiveKeywords := keywords }

/-- Handle one JSON request line inside an interactive exploration session. -/
def handleSessionRequest (session : InteractiveSession) (j : Json) :
    Except String (Bool × Json × InteractiveSession) := do
  let op ← j.getObjValAs? String "op"
  match op with
  | "init" =>
      let cfg := parseConfig j
      let next := initSession cfg
      pure (true, Json.mkObj [("ok", toJson true)], next)
  | "fingerprint" =>
      let treeJson ← j.getObjVal? "tree"
      let tree ← parseA11yTree treeJson
      pure (true, Json.mkObj [("ok", toJson true), ("structure", toJson (structureOf tree))], session)
  | "observe_start" =>
      let stateId ← j.getObjValAs? String "stateId"
      let title ← j.getObjValAs? String "title"
      let location ← j.getObjValAs? String "location"
      let actions ← j.getObjValAs? (List Action) "actions"
      let next := observeStart session stateId title location actions
      pure (true, Json.mkObj [("ok", toJson true), ("queued", toJson next.queue.length)], next)
  | "next" =>
      let (cmd, next) := popNext session
      match cmd with
      | .execute work =>
          pure (true, Json.mkObj [("kind", toJson "execute"), ("work", toJson work)], next)
      | .done exhausted =>
          let payload := Json.mkObj
            [ ("kind", toJson "done")
            , ("budgetExhausted", toJson exhausted)
            , ("discovered", toJson next.discovered)
            , ("transitions", toJson next.transitions)
            , ("errors", toJson next.errors)
            , ("stepsExecuted", toJson next.stepsExecuted)
            ]
          pure (true, payload, next)
  | "record" =>
      let work ← j.getObjValAs? PendingWork "work"
      let toStateId ← j.getObjValAs? String "toStateId"
      let title ← j.getObjValAs? String "title"
      let location ← j.getObjValAs? String "location"
      let actions ← j.getObjValAs? (List Action) "actions"
      let wasKnown := sessionHasState session toStateId
      let next := recordOutcome session work toStateId title location actions
      let isNew := !wasKnown && sessionHasState next toStateId
      let payload := Json.mkObj
        [ ("ok", toJson true)
        , ("isNew", toJson isNew)
        , ("discoveredCount", toJson next.discovered.length)
        , ("queued", toJson next.queue.length)
        ]
      pure (true, payload, next)
  | "record_error" =>
      let work ← j.getObjValAs? PendingWork "work"
      let message ← j.getObjValAs? String "message"
      let next := recordError session work message
      pure (true, Json.mkObj [("ok", toJson true)], next)
  | "audit" =>
      let targets ← j.getObjValAs? (List StaticTarget) "targets"
      let report := auditCoverage targets session.discovered session.transitions session.budgetExhausted
      pure (true, Json.mkObj [("kind", toJson "report"), ("report", toJson report)], session)
  | "quit" =>
      pure (false, Json.mkObj [("ok", toJson true)], session)
  | other =>
      throw s!"Unknown op: {other}"

/-- Standalone offline audit over JSON `{ targets, discovered, transitions, budgetExhausted }`. -/
def handleStandaloneAudit (j : Json) : Except String Json := do
  let targets ← j.getObjValAs? (List StaticTarget) "targets"
  let discovered ← j.getObjValAs? (List DiscoveredState) "discovered"
  let transitions ← j.getObjValAs? (List Transition) "transitions"
  let budgetExhausted :=
    match j.getObjValAs? Bool "budgetExhausted" with
    | .ok b => b
    | .error _ => false
  let report := auditCoverage targets discovered transitions budgetExhausted
  pure (toJson report)

end Flowshot.Protocol
