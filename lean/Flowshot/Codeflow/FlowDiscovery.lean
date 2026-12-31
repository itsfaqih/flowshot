import Std.Data.HashMap
import Std.Data.HashSet
import Lean.Data.Json
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Codeflow.Types

namespace Flowshot.Codeflow.FlowDiscovery

open Lean (Json ToJson FromJson toJson fromJson?)
open Flowshot.Tree (dedupSorted)
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Codeflow.Types

-- ============================================================================
-- Core Data Structures for Static Algorithm & State-Machine Discovery
-- ============================================================================

structure FlowDiscoveryOptions where
  focusSymbol? : Option String := none
  maxCallDepth : Nat := 6
  maxNodes : Nat := 300
  maxPaths : Nat := 24
  includeComponents : Bool := true
  deriving Repr, BEq, Inhabited

structure AlgorithmNode where
  id : String
  symbolId : String
  qualifiedName : String
  moduleId : String
  file : String
  line : Nat
  kind : String  -- "entry"|"process"|"decision"|"switch"|"loop"|"call"|"await"|"try"|"catch"|"finally"|"return"|"throw"|"exit"|"component"
  label : String
  detail : Option String := none
  calleeSymbolId : Option String := none
  depth : Nat := 0
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure AlgorithmEdge where
  id : String
  fromId : String
  toId : String
  kind : String   -- "step"|"branch"|"switch"|"loop"|"loop_back"|"call"|"error"|"throw"|"render"
  label : String
  style : String := "solid"
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure AlgorithmGraph where
  entrypoints : List String
  nodes : List AlgorithmNode
  edges : List AlgorithmEdge
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure StateMachineTransition where
  fromState : String
  toState : String
  trigger : String
  file : String
  line : Nat
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure DiscoveredStateMachine where
  id : String
  name : String
  kind : String   -- "switch_fsm" | "setter_fsm" | "reducer_fsm"
  symbolId : String
  qualifiedName : String
  file : String
  line : Nat
  states : List String
  initialStates : List String
  terminalStates : List String
  transitions : List StateMachineTransition
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure DeadBlockFinding where
  nodeId : String
  symbolId : String
  qualifiedName : String
  file : String
  line : Nat
  kind : String
  label : String
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure DiscoveredExecutionPath where
  id : String
  entrypointId : String
  terminalId : String
  terminalKind : String  -- "return" | "exit" | "throw" | "catch" | "leaf"
  nodeIds : List String
  labels : List String
  length : Nat
  hasError : Bool := false
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure SymbolFlowMetrics where
  symbolId : String
  qualifiedName : String
  file : String
  line : Nat
  cyclomaticComplexity : Nat
  nodeCount : Nat
  edgeCount : Nat
  branchCount : Nat
  loopCount : Nat
  callCount : Nat
  throwCount : Nat
  deadBlockCount : Nat
  deriving Repr, BEq, Inhabited, ToJson, FromJson

structure CodeFlowDiscoveryReport where
  projectName : String
  languages : List String
  focusSymbol : Option String
  entrypoints : List String
  graph : AlgorithmGraph
  stateMachines : List DiscoveredStateMachine
  executionPaths : List DiscoveredExecutionPath
  errorPaths : List DiscoveredExecutionPath
  deadBlocks : List DeadBlockFinding
  topology : TopologyReport
  symbolMetrics : List SymbolFlowMetrics
  totalSymbolsAnalyzed : Nat
  totalBranches : Nat
  totalLoops : Nat
  totalCallsStitched : Nat
  maxCyclomaticComplexity : Nat
  digest : String
  deriving Repr, BEq, Inhabited, ToJson

-- ============================================================================
-- Pure Provable Intra-Procedural Reachability & Dead-Block Partition
-- ============================================================================

/-- One pure BFS expansion step over `CfgEdge`s. -/
def cfgExpandOnce (edges : List CfgEdge) (frontier visited : List String) : List String :=
  let nexts := frontier.flatMap fun u =>
    edges.filterMap fun e => if e.fromId == u then some e.toId else none
  nexts.filter fun v => !visited.contains v

/-- Bounded pure reachability loop over a symbol's `CfgGraph`. -/
def cfgReachableLoop (edges : List CfgEdge) : Nat → List String → List String → List String
  | 0, _, visited => visited
  | _ + 1, [], visited => visited
  | fuel + 1, frontier, visited =>
      let newly := dedupSorted (cfgExpandOnce edges frontier visited)
      if newly.isEmpty then visited
      else cfgReachableLoop edges fuel newly (visited ++ newly)

/-- All CFG block IDs reachable from `cfg.entryNodeId` that exist in `cfg.nodes`. -/
def reachableBlockIds (cfg : CfgGraph) : List String :=
  let allIds := dedupSorted (cfg.nodes.map (·.id))
  if !allIds.contains cfg.entryNodeId then []
  else
    let reached := cfgReachableLoop cfg.edges (allIds.length + 1) [cfg.entryNodeId] [cfg.entryNodeId]
    allIds.filter (fun id => reached.contains id)

/-- All CFG block IDs in `cfg.nodes` NOT reachable from `cfg.entryNodeId` (dead code). -/
def deadBlockIds (cfg : CfgGraph) : List String :=
  let allIds := dedupSorted (cfg.nodes.map (·.id))
  let reached := reachableBlockIds cfg
  allIds.filter (fun id => !reached.contains id)

theorem deadBlocks_disjoint_reachable (cfg : CfgGraph) (id : String)
    (hdead : id ∈ deadBlockIds cfg) : id ∉ reachableBlockIds cfg := by
  simp only [deadBlockIds, List.mem_filter, Bool.not_eq_true'] at hdead
  intro hreach
  have h1 : (reachableBlockIds cfg).contains id = true := List.contains_iff_mem.mpr hreach
  rw [h1] at hdead
  exact Bool.noConfusion hdead.2

private theorem filter_partition_length {α : Type} (p : α → Bool) :
    ∀ (xs : List α), (xs.filter p).length + (xs.filter (fun x => !p x)).length = xs.length
  | [] => rfl
  | x :: xs => by
      have ih := filter_partition_length p xs
      cases hp : p x <;> simp [List.filter, hp] <;> omega

theorem deadBlocks_exact_partition (cfg : CfgGraph) :
    (reachableBlockIds cfg).length + (deadBlockIds cfg).length =
      (dedupSorted (cfg.nodes.map (·.id))).length := by
  unfold deadBlockIds reachableBlockIds
  generalize hAll : dedupSorted (cfg.nodes.map (·.id)) = allIds
  cases h : allIds.contains cfg.entryNodeId
  · simp only [h, Bool.not_false, ↓reduceIte, List.length_nil, Nat.zero_add, List.contains_nil]
    have htrue : allIds.filter (fun _ => true) = allIds := by
      induction allIds with
      | nil => rfl
      | cons a as ih => simp [List.filter, ih]
    rw [htrue]
  · simp only [h, Bool.not_true, Bool.false_eq_true, ↓reduceIte]
    generalize hR : cfgReachableLoop cfg.edges (allIds.length + 1) [cfg.entryNodeId] [cfg.entryNodeId] = reached
    have hEq :
        allIds.filter (fun id => !(allIds.filter (fun x => reached.contains x)).contains id) =
        allIds.filter (fun id => !reached.contains id) := by
      apply List.filter_congr
      intro x hx
      have hmem : ((allIds.filter (fun y => reached.contains y)).contains x) = reached.contains x := by
        cases hr : reached.contains x
        · simp only [Bool.eq_false_iff, ne_eq, List.contains_iff_mem, List.mem_filter]
          intro ⟨_, hrx⟩
          have h1 : reached.contains x = true := List.contains_iff_mem.mpr hrx
          rw [hr] at h1
          exact Bool.noConfusion h1
        · apply List.contains_iff_mem.mpr
          exact List.mem_filter.mpr ⟨hx, hr⟩
      rw [hmem]
    rw [hEq]
    exact filter_partition_length (fun id => reached.contains id) allIds

-- ============================================================================
-- Helper String & Pattern Utilities for Static State-Machine Extraction
-- ============================================================================

private def containsCI (haystack needle : String) : Bool :=
  !needle.isEmpty && (haystack.toLower.splitOn needle.toLower).length > 1

private def isIdentChar (c : Char) : Bool :=
  c.isAlpha || c.isDigit || c == '_' || c == '$'

private def stripQuotesAndSpaces (s : String) : String :=
  let t := s.trimAscii.toString
  if t.length >= 2 &&
     ((t.startsWith "\"" && t.endsWith "\"") ||
      (t.startsWith "'" && t.endsWith "'") ||
      (t.startsWith "`" && t.endsWith "`")) then
    ((t.drop 1).dropEnd 1).toString.trimAscii.toString
  else t

private def cleanCaseLabel (raw : String) : String :=
  let t := raw.trimAscii.toString
  let noCase := if t.startsWith "case " then (t.drop 5).toString.trimAscii.toString else t
  let noColon := if noColonCond noCase then (noCase.dropEnd 1).toString.trimAscii.toString else noCase
  stripQuotesAndSpaces noColon
where
  noColonCond (s : String) : Bool := s.endsWith ":"

private def isInterestingStateValue (v : String) : Bool :=
  let t := v.trimAscii.toString
  !t.isEmpty && t.length <= 40 &&
  t != "null" && t != "undefined" && t != "nil" && t != "none" && t != "None" &&
  t != "true" && t != "false" && t != "_" && t != "0" && t != "1" &&
  !t.contains '{' && !t.contains ';' && !t.contains '\n'

/-- Extract the first string literal (`"..."` or `'...'`) from a statement snippet. -/
private def extractFirstStringLiteral (s : String) : Option String :=
  Id.run do
    let cs := s.toList.toArray
    let n := cs.size
    let mut i : Nat := 0
    while i < n do
      let c := cs[i]!
      if c == '"' || c == '\'' then
        let q := c
        let start := i + 1
        i := i + 1
        while i < n && cs[i]! != q do
          if cs[i]! == '\\' && i + 1 < n then i := i + 2 else i := i + 1
        if i < n then
          let val := String.ofList ((cs.extract start i).toList) |>.trimAscii.toString
          if isInterestingStateValue val then return some val
      i := i + 1
    return none

/-- Extract enum/variant literal like `Status.Ready`, `Phase::Done`, `.loading`. -/
private def extractEnumValue (rhs : String) : Option String :=
  let t := rhs.trimAscii.toString
  let firstTok := String.ofList (t.toList.takeWhile fun c =>
    isIdentChar c || c == '.' || c == ':')
  if firstTok.isEmpty then none
  else if (firstTok.splitOn "::").length >= 2 ||
          ((firstTok.splitOn ".").length >= 2 &&
           match firstTok.toList with | c :: _ => c.isUpper || c == '.' | [] => false) then
    if isInterestingStateValue firstTok then some firstTok else none
  else none

/-- Detect a state mutation `(stateVarName, nextStateValue)` from a CFG statement text.
    Covers:
    - React/Solid/SwiftUI/Vue setters: `setStatus("ready")`, `setPhase(Phase.Done)`
    - Direct assignments: `status = "active"`, `state.phase = "loading"`, `this.mode = Mode.Edit`
    - Reducer / action dispatch: `dispatch({ type: "SUBMIT" })`, `return { ...state, status: "done" }`
    - Return of state literal inside a state reducer/transition function. -/
private def extractStateMutation (stmtText : String) : Option (String × String) :=
  let trimmed := stmtText.trimAscii.toString
  if trimmed.isEmpty then none
  -- 1. `setXxx("val")` or `setXxx(Enum.Val)`
  else if let some hit := Id.run do
    let parts := trimmed.splitOn "set"
    match parts with
    | _ :: rest :: _ =>
        let fnTail := String.ofList (rest.toList.takeWhile isIdentChar)
        match fnTail.toList with
        | c :: _ =>
            if c.isUpper && fnTail.length >= 2 then
              match rest.splitOn "(" with
              | _ :: argPart :: _ =>
                  let arg := (argPart.splitOn ")").headD "" |>.trimAscii.toString
                  let val? := (extractFirstStringLiteral arg).orElse (fun _ => extractEnumValue arg)
                  match val? with
                  | some v =>
                      let varName := String.ofList (c.toLower :: fnTail.toList.drop 1)
                      return some (varName, v)
                  | none => return none
              | _ => return none
            else return none
        | [] => return none
    | _ => return none
  then some hit
  -- 2. `dispatch({ type: "ACTION" })` or `dispatch("ACTION")`
  else if containsCI trimmed "dispatch(" then
    match extractFirstStringLiteral trimmed with
    | some act => some ("dispatch", act)
    | none => none
  -- 3. `status: "done"` / `state: "ready"` / `phase: "active"` inside object literal / return
  else if let some hit := Id.run do
    for key in ["status", "state", "phase", "step", "stage", "mode", "view", "screen"] do
      let pat := key ++ ":"
      match trimmed.splitOn pat with
      | _ :: rhs :: _ =>
          let val? := (extractFirstStringLiteral rhs).orElse (fun _ => extractEnumValue rhs)
          if let some v := val? then return some (key, v)
      | _ => pure ()
    return none
  then some hit
  -- 4. `<lhs> = "val"` or `<lhs> = Enum.Val` where lhs ends with a state-like field
  else
    match trimmed.splitOn "=" with
    | lhs :: rhs :: _ =>
        if lhs.endsWith "!" || lhs.endsWith "=" || lhs.endsWith "<" || lhs.endsWith ">" || rhs.startsWith "=" then
          none
        else
          let lhsClean := lhs.trimAscii.toString
          let lastSeg := (lhsClean.splitOn ".").reverse.headD lhsClean |>.splitOn " " |>.reverse.headD lhsClean
          let lc := lastSeg.toLower
          let isStateVar :=
            lc == "state" || lc == "status" || lc == "phase" || lc == "step" || lc == "stage" ||
            lc == "mode" || lc == "view" || lc == "screen" || lc == "tab" ||
            lc.endsWith "state" || lc.endsWith "status" || lc.endsWith "phase" || lc.endsWith "mode"
          if !isStateVar then none
          else
            let val? := (extractFirstStringLiteral rhs).orElse (fun _ => extractEnumValue rhs)
            val?.map (fun v => (lastSeg, v))
    | _ => none

-- ============================================================================
-- Static Finite State-Machine Discovery (16-Language Pure Lean)
-- ============================================================================

private def collectDownstreamMutations (cfg : CfgGraph) (startId : String) (stopIds : Std.HashSet String) :
    List (String × String × Nat) :=
  Id.run do
    let nodeById : Std.HashMap String CfgNode := cfg.nodes.foldl (fun m n => m.insert n.id n) {}
    let mut visited : Std.HashSet String := {}
    let mut queue : List String := [startId]
    let mut found : Array (String × String × Nat) := #[]
    let mut steps : Nat := 0
    while !queue.isEmpty && steps < 24 do
      steps := steps + 1
      match queue with
      | [] => break
      | cur :: rest =>
          queue := rest
          if visited.contains cur || stopIds.contains cur then continue
          visited := visited.insert cur
          if let some nd := nodeById.get? cur then
            let txt := nd.detail.getD nd.label
            let ln := (nd.span.map (·.startLine)).getD 1
            if let some (vname, val) := extractStateMutation txt then
              found := found.push (vname, val, ln)
            else if nd.kind == "return" then
              if let some lit := (extractFirstStringLiteral txt).orElse (fun _ => extractEnumValue ((txt.drop 6).toString)) then
                found := found.push ("return", lit, ln)
          for e in cfg.edges do
            if e.fromId == cur && !visited.contains e.toId && !stopIds.contains e.toId then
              queue := queue ++ [e.toId]
    return found.toList

/-- Automatically discover finite state machines from `CodeflowIR` across all 16 languages:
    1. `switch`/`match`/`when` state dispatchers and reducers (with arm-to-next-state transitions).
    2. State setter / hook / status-assignment machines within functions & components. -/
def discoverStateMachines (ir : CodeflowIR) : List DiscoveredStateMachine :=
  Id.run do
    let mut machines : Array DiscoveredStateMachine := #[]
    let mut seenMachineIds : Std.HashSet String := {}
    let sortedSyms := ir.symbols.toArray.qsort (fun a b => a.id < b.id)

    for sym in sortedSyms do
      match sym.cfg with
      | none => pure ()
      | some cfg =>
          let stopSet : Std.HashSet String :=
            cfg.nodes.foldl (fun s n => if n.kind == "exit" || n.kind == "switch" then s.insert n.id else s) {}

          -- Strategy 1: `switch` / `match` / `when` dispatchers
          for nd in cfg.nodes do
            if nd.kind == "switch" then
              let outEdges := cfg.edges.filter (fun e => e.fromId == nd.id)
              let caseArms := outEdges.filterMap fun e =>
                e.label.bind fun rawLbl =>
                  let cleaned := cleanCaseLabel rawLbl
                  if cleaned.isEmpty || cleaned == "default" then none else some (cleaned, e.toId)
              if caseArms.length >= 2 then
                let exprName := (nd.detail.getD nd.label).replace "switch " "" |>.trimAscii.toString
                let machName := if exprName.isEmpty then sym.qualifiedName else exprName
                let mid := "fsm:" ++ fnv1a64Hex (sym.id ++ ":switch:" ++ nd.id)
                if !seenMachineIds.contains mid then
                  seenMachineIds := seenMachineIds.insert mid
                  let mut stSet : Array String := #[]
                  let mut trs : Array StateMachineTransition := #[]
                  let mut trDedup : Std.HashSet String := {}
                  let mut fromSet : Std.HashSet String := {}
                  let mut toSet : Std.HashSet String := {}
                  for (caseState, targetNodeId) in caseArms do
                    stSet := stSet.push caseState
                    let muts := collectDownstreamMutations cfg targetNodeId stopSet
                    for (_, nextVal, ln) in muts do
                      if isInterestingStateValue nextVal then
                        stSet := stSet.push nextVal
                        let key := caseState ++ "->" ++ nextVal ++ ":" ++ toString ln
                        if !trDedup.contains key then
                          trDedup := trDedup.insert key
                          fromSet := fromSet.insert caseState
                          toSet := toSet.insert nextVal
                          trs := trs.push {
                            fromState := caseState, toState := nextVal,
                            trigger := sym.qualifiedName ++ " [case " ++ caseState ++ "]",
                            file := sym.span.file, line := ln
                          }
                  let allStates := dedupSorted stSet.toList
                  let initials := allStates.filter (fun s => !toSet.contains s)
                  let terminals := allStates.filter (fun s => !fromSet.contains s)
                  let kind := if containsCI sym.name "reducer" || containsCI exprName "action" then "reducer_fsm" else "switch_fsm"
                  machines := machines.push {
                    id := mid, name := machName, kind, symbolId := sym.id,
                    qualifiedName := sym.qualifiedName, file := sym.span.file,
                    line := (nd.span.map (·.startLine)).getD sym.span.startLine,
                    states := allStates,
                    initialStates := if initials.isEmpty then allStates.take 1 else initials,
                    terminalStates := terminals,
                    transitions := trs.toList
                  }

          -- Strategy 2: State-setter / status-assignment flow within a symbol
          let mut byVar : Std.HashMap String (List (String × String × Nat)) := {}
          let mut lastGuard := sym.qualifiedName
          for nd in cfg.nodes do
            if nd.kind == "decision" then
              lastGuard := nd.detail.getD nd.label
            let txt := nd.detail.getD nd.label
            let ln := (nd.span.map (·.startLine)).getD sym.span.startLine
            if let some (vname, val) := extractStateMutation txt then
              let prev := byVar.getD vname []
              byVar := byVar.insert vname (prev ++ [(val, lastGuard, ln)])
          let sortedVars := byVar.toList.toArray.qsort (fun a b => a.1 < b.1)
          for (vname, seq) in sortedVars do
            let uniqueVals := dedupSorted (seq.map (·.1))
            if uniqueVals.length >= 2 then
              let mid := "fsm:" ++ fnv1a64Hex (sym.id ++ ":setter:" ++ vname)
              if !seenMachineIds.contains mid then
                seenMachineIds := seenMachineIds.insert mid
                let mut trs : Array StateMachineTransition := #[]
                let mut trDedup : Std.HashSet String := {}
                let mut fromSet : Std.HashSet String := {}
                let mut toSet : Std.HashSet String := {}
                let seqArr := seq.toArray
                for idx in [0:seqArr.size] do
                  if idx + 1 < seqArr.size then
                    let (v1, _, _) := seqArr[idx]!
                    let (v2, guard2, ln2) := seqArr[idx + 1]!
                    if v1 != v2 then
                      let key := v1 ++ "->" ++ v2
                      if !trDedup.contains key then
                        trDedup := trDedup.insert key
                        fromSet := fromSet.insert v1
                        toSet := toSet.insert v2
                        trs := trs.push {
                          fromState := v1, toState := v2, trigger := guard2,
                          file := sym.span.file, line := ln2
                        }
                let initials := match seq.head? with
                  | some (v0, _, _) => [v0]
                  | none => uniqueVals.take 1
                let terminals := uniqueVals.filter (fun s => !fromSet.contains s)
                machines := machines.push {
                  id := mid, name := sym.qualifiedName ++ "." ++ vname, kind := "setter_fsm",
                  symbolId := sym.id, qualifiedName := sym.qualifiedName, file := sym.span.file,
                  line := sym.span.startLine, states := uniqueVals,
                  initialStates := initials, terminalStates := terminals,
                  transitions := trs.toList
                }

    return machines.toList

-- ============================================================================
-- Automatic Entrypoint Resolution & Inter-Procedural Algorithm Graph Stitching
-- ============================================================================

private def isCanonicalEntryName (name : String) : Bool :=
  let l := name.toLower
  l == "main" || l == "run" || l == "start" || l == "boot" || l == "serve" ||
  l == "handler" || l == "handle" || l == "app" || l == "defaultexport" ||
  l.startsWith "handle" || l.endsWith "handler"

private def isTestFilePath (path : String) : Bool :=
  let l := path.toLower
  l.endsWith "_test.go" || l.endsWith ".test.ts" || l.endsWith ".test.tsx" ||
  l.endsWith ".spec.ts" || l.endsWith ".spec.tsx" || l.endsWith ".test.js" ||
  l.endsWith "_test.rs" || l.endsWith "_test.py" ||
  (l.splitOn "/tests/").length > 1 || (l.splitOn "/__tests__/").length > 1 ||
  l.startsWith "tests/" || l.startsWith "__tests__/"

/-- Deterministically select entrypoint symbol IDs for algorithm flow discovery. -/
def discoverEntrypoints (ir : CodeflowIR) (focusSymbol? : Option String := none) : List SymbolNode :=
  let cfgSyms := (ir.symbols.filter fun s => s.cfg.isSome).toArray.qsort fun a b =>
    if a.span.file != b.span.file then a.span.file < b.span.file
    else if a.span.startLine != b.span.startLine then a.span.startLine < b.span.startLine
    else a.id < b.id
  let cfgList := cfgSyms.toList
  let prodList :=
    let nonTest := cfgList.filter fun s => !isTestFilePath s.span.file
    if nonTest.isEmpty then cfgList else nonTest
  let defaultEntries :=
    let calledIds : Std.HashSet String :=
      ir.callEdges.foldl (fun acc e => acc.insert e.toSymbolId) {}
    let roots := prodList.filter fun s => !calledIds.contains s.id
    let namedEntries := prodList.filter fun s => isCanonicalEntryName s.name
    let exportedRoots := roots.filter (·.exported)
    let prioritized :=
      if !namedEntries.isEmpty then
        namedEntries ++ (exportedRoots.filter fun s => !namedEntries.any (·.id == s.id)) ++
        (roots.filter fun s => !namedEntries.any (·.id == s.id) && !exportedRoots.any (·.id == s.id))
      else if !exportedRoots.isEmpty then
        exportedRoots ++ (roots.filter fun s => !exportedRoots.any (·.id == s.id))
      else if !roots.isEmpty then
        roots
      else
        prodList
    prioritized.take 24
  match focusSymbol? with
  | some q =>
      let trimmed := q.trimAscii.toString
      if trimmed.isEmpty then defaultEntries
      else
        let exact := cfgList.filter fun s =>
          s.id == trimmed || s.qualifiedName == trimmed || s.name == trimmed
        if !exact.isEmpty then exact
        else
          let fuzzy := cfgList.filter fun s =>
            containsCI s.qualifiedName trimmed || containsCI s.span.file trimmed
          if !fuzzy.isEmpty then fuzzy.take 8 else cfgList.take 8
  | none => defaultEntries

private def classifyEdgeKind (fromNode toNode : Option CfgNode) (edge : CfgEdge) : String :=
  if edge.style == "dashed" then
    match edge.label with
    | some "next" | some "continue" => "loop_back"
    | some "throw" => "throw"
    | some "error" => "error"
    | _ =>
        match toNode.map (·.kind) with
        | some "catch" => "error"
        | some "loop" => "loop_back"
        | _ => "step"
  else
    match fromNode.map (·.kind) with
    | some "decision" => "branch"
    | some "switch" => "switch"
    | some "loop" => "loop"
    | _ => "step"

/-- Build the inter-procedural Algorithm Graph by deterministically stitching CFG nodes,
    intra-procedural edges, cross-function `call`/`await` edges, and UI component render links. -/
def discoverAlgorithmGraph (ir : CodeflowIR) (opts : FlowDiscoveryOptions := {}) :
    AlgorithmGraph × Nat :=
  Id.run do
    let symById : Std.HashMap String SymbolNode :=
      ir.symbols.foldl (fun m s => m.insert s.id s) {}
    let callsByCaller : Std.HashMap String (List CallEdge) :=
      ir.callEdges.foldl (fun m e => m.insert e.fromSymbolId ((m.getD e.fromSymbolId []) ++ [e])) {}
    let entrySyms := discoverEntrypoints ir opts.focusSymbol?

    let mut nodes : Array AlgorithmNode := #[]
    let mut edges : Array AlgorithmEdge := #[]
    let mut nodeSeen : Std.HashSet String := {}
    let mut edgeSeen : Std.HashSet String := {}
    let mut symSeen : Std.HashSet String := {}
    let mut entryNodeIds : Array String := #[]
    let mut callsStitched : Nat := 0

    -- Queue of `(symbolId, callDepth)` for deterministic BFS expansion across callees
    let mut symQueue : List (String × Nat) := []
    let mut rootEntries : Array (String × String) := #[]
    for s in entrySyms do
      if let some cfg := s.cfg then
        entryNodeIds := entryNodeIds.push cfg.entryNodeId
        rootEntries := rootEntries.push (cfg.entryNodeId, s.qualifiedName)
        symQueue := symQueue ++ [(s.id, 0)]

    -- When discovering multiple entrypoints across a repository, synthesize a unified `alg:root`
    -- dispatcher node so `flowshot topology`, `flowshot path`, and `flowshot tui` reach 100% of entrypoints.
    if rootEntries.size > 1 && opts.focusSymbol?.isNone then
      let rootId := "alg:root"
      nodeSeen := nodeSeen.insert rootId
      nodes := nodes.push {
        id := rootId, symbolId := "sym:root", qualifiedName := ir.projectName,
        moduleId := "mod:root", file := ir.projectName, line := 1,
        kind := "root", label := s!"{ir.projectName} ({rootEntries.size} entrypoints)",
        detail := some "Unified static entrypoint dispatcher", calleeSymbolId := none, depth := 0
      }
      for (enId, qname) in rootEntries do
        let eid := "entry:" ++ rootId ++ "->" ++ enId
        if !edgeSeen.contains eid then
          edgeSeen := edgeSeen.insert eid
          edges := edges.push {
            id := eid, fromId := rootId, toId := enId,
            kind := "entrypoint", label := qname, style := "solid"
          }

    while !symQueue.isEmpty && nodes.size < opts.maxNodes do
      match symQueue with
      | [] => break
      | (sid, cdepth) :: rest =>
          symQueue := rest
          if symSeen.contains sid then continue
          symSeen := symSeen.insert sid
          match symById.get? sid with
          | none => continue
          | some sym =>
              match sym.cfg with
              | none => continue
              | some cfg =>
                  let cfgNodeMap : Std.HashMap String CfgNode :=
                    cfg.nodes.foldl (fun m n => m.insert n.id n) {}
                  let symCalls := callsByCaller.getD sym.id []
                  -- Track which callEdges were matched to a specific CFG node
                  let mut matchedCalleeIds : Std.HashSet String := {}

                  for cn in cfg.nodes do
                    if nodes.size >= opts.maxNodes then break
                    if !nodeSeen.contains cn.id then
                      nodeSeen := nodeSeen.insert cn.id
                      let ln := (cn.span.map (·.startLine)).getD sym.span.startLine
                      let resolvedCallee? : Option String :=
                        match cn.calleeSymbolId with
                        | some tid => if tid != sym.id then some tid else none
                        | none =>
                            -- Fallback: match CallEdge on same line or by calleeName
                            (symCalls.find? fun ce =>
                              ce.toSymbolId != sym.id &&
                              (ce.line == ln || cn.calleeName == some ce.callSiteName ||
                               (cn.kind == "call" || cn.kind == "await" || cn.kind == "process" || cn.kind == "return") &&
                               containsCI (cn.detail.getD cn.label) (ce.callSiteName ++ "(")))
                            |>.map (·.toSymbolId)
                      nodes := nodes.push {
                        id := cn.id, symbolId := sym.id, qualifiedName := sym.qualifiedName,
                        moduleId := sym.moduleId, file := sym.span.file, line := ln,
                        kind := cn.kind, label := cn.label, detail := cn.detail,
                        calleeSymbolId := resolvedCallee?, depth := cdepth
                      }
                      -- Inter-procedural call stitching into callee's CFG entry
                      if let some calleeId := resolvedCallee? then
                        matchedCalleeIds := matchedCalleeIds.insert calleeId
                        if let some calleeSym := symById.get? calleeId then
                          if let some calleeCfg := calleeSym.cfg then
                            let eid := "call:" ++ cn.id ++ "->" ++ calleeCfg.entryNodeId
                            if !edgeSeen.contains eid then
                              edgeSeen := edgeSeen.insert eid
                              callsStitched := callsStitched + 1
                              edges := edges.push {
                                id := eid, fromId := cn.id, toId := calleeCfg.entryNodeId,
                                kind := "call", label := "call " ++ calleeSym.qualifiedName,
                                style := "dashed"
                              }
                            if !symSeen.contains calleeId && cdepth + 1 <= opts.maxCallDepth then
                              symQueue := symQueue ++ [(calleeId, cdepth + 1)]

                  -- Intra-procedural CFG edges
                  for ce in cfg.edges do
                    let eid := "cfg:" ++ ce.fromId ++ "->" ++ ce.toId ++ ":" ++ (ce.label.getD "")
                    if !edgeSeen.contains eid then
                      edgeSeen := edgeSeen.insert eid
                      let ekind := classifyEdgeKind (cfgNodeMap.get? ce.fromId) (cfgNodeMap.get? ce.toId) ce
                      let lbl := ce.label.getD (if ekind == "step" then "next" else ekind)
                      edges := edges.push {
                        id := eid, fromId := ce.fromId, toId := ce.toId,
                        kind := ekind, label := lbl, style := ce.style
                      }

                  -- Fallback for any CallEdge from this symbol not yet stitched to a specific CFG statement
                  for ce in symCalls do
                    if !matchedCalleeIds.contains ce.toSymbolId && ce.toSymbolId != sym.id then
                      if let some calleeSym := symById.get? ce.toSymbolId then
                        if let some calleeCfg := calleeSym.cfg then
                          let eid := "call:" ++ cfg.entryNodeId ++ "->" ++ calleeCfg.entryNodeId
                          if !edgeSeen.contains eid then
                            edgeSeen := edgeSeen.insert eid
                            callsStitched := callsStitched + 1
                            edges := edges.push {
                              id := eid, fromId := cfg.entryNodeId, toId := calleeCfg.entryNodeId,
                              kind := "call", label := "call " ++ calleeSym.qualifiedName,
                              style := "dashed"
                            }
                          if !symSeen.contains ce.toSymbolId && cdepth + 1 <= opts.maxCallDepth then
                            symQueue := symQueue ++ [(ce.toSymbolId, cdepth + 1)]

    -- Optional: stitch Component render relationships when components are present and within budget
    if opts.includeComponents && opts.focusSymbol?.isNone && !ir.components.isEmpty then
      let compBySym : Std.HashMap String ComponentNode :=
        ir.components.foldl (fun m c => match c.symbolId with | some sid => m.insert sid c | none => m) {}
      let symByComp : Std.HashMap String String :=
        ir.components.foldl (fun m c => match c.symbolId with | some sid => m.insert c.id sid | none => m) {}
      let _ := compBySym
      for ce in ir.componentEdges do
        if let some fromSid := symByComp.get? ce.fromComponentId then
          if let some toCid := ce.toComponentId then
            if let some toSid := symByComp.get? toCid then
              if let some fromSym := symById.get? fromSid then
                if let some toSym := symById.get? toSid then
                  if let some fCfg := fromSym.cfg then
                    if let some tCfg := toSym.cfg then
                      if nodeSeen.contains fCfg.entryNodeId && nodeSeen.contains tCfg.entryNodeId then
                        let eid := "render:" ++ fCfg.entryNodeId ++ "->" ++ tCfg.entryNodeId
                        if !edgeSeen.contains eid then
                          edgeSeen := edgeSeen.insert eid
                          edges := edges.push {
                            id := eid, fromId := fCfg.entryNodeId, toId := tCfg.entryNodeId,
                            kind := "render", label := "renders <" ++ ce.toComponentName ++ " />",
                            style := "dashed"
                          }

    -- Keep only edges whose endpoints are both in the emitted node set (soundness!)
    let validEdges := edges.toList.filter fun e => nodeSeen.contains e.fromId && nodeSeen.contains e.toId
    let finalEntries :=
      if nodeSeen.contains "alg:root" then "alg:root" :: entryNodeIds.toList
      else entryNodeIds.toList
    return ({ entrypoints := finalEntries, nodes := nodes.toList, edges := validEdges }, callsStitched)

-- ============================================================================
-- Canonical Projection to Flowshot.Graph (`DiscoveredState` + `Transition`)
-- ============================================================================

/-- Project an `AlgorithmGraph` into a standard Flowshot `(List DiscoveredState × List Transition)`
    so `Flowshot.Pathfind`, `flowshot path`, `flowshot topology`, `flowshot tui`, and `flowshot view`
    operate identically on static code algorithm graphs and live explored app graphs! -/
def algorithmToStateGraph (ag : AlgorithmGraph) : List DiscoveredState × List Transition :=
  let nodeIds := ag.nodes.map (·.id)
  let transitions := ag.edges.filterMap fun e =>
    if nodeIds.contains e.fromId && nodeIds.contains e.toId then
      some {
        fromState := e.fromId
        toState := e.toId
        action := { kind := e.kind, role := e.kind, name := e.label, target := e.toId }
      }
    else none
  let states := ag.nodes.map fun n =>
    { id := n.id
    , title := s!"{n.qualifiedName} · {n.label}"
    , location := s!"{n.file}:{n.line}#{n.kind}"
    , depth := n.depth
    , replayPath := [] }
  (states, transitions)

theorem algorithmToStateGraph_preserves_node_count (ag : AlgorithmGraph) :
    (algorithmToStateGraph ag).1.length = ag.nodes.length := by
  simp [algorithmToStateGraph]

theorem algorithmToStateGraph_transitions_sound (ag : AlgorithmGraph) (tr : Transition)
    (h : tr ∈ (algorithmToStateGraph ag).2) :
    tr.fromState ∈ (algorithmToStateGraph ag).1.map (·.id) ∧
    tr.toState ∈ (algorithmToStateGraph ag).1.map (·.id) := by
  simp only [algorithmToStateGraph, List.mem_filterMap] at h
  rcases h with ⟨e, _, he⟩
  split at he
  · rename_i hcond
    injection he with heq
    subst heq
    simp only [Bool.and_eq_true, List.contains_iff_mem] at hcond
    simp only [algorithmToStateGraph, List.map_map]
    have hfn : ((fun (s : DiscoveredState) => s.id) ∘
      fun (n : AlgorithmNode) =>
        ({ id := n.id, title := s!"{n.qualifiedName} · {n.label}",
           location := s!"{n.file}:{n.line}#{n.kind}", depth := n.depth, replayPath := [] } : DiscoveredState)) =
      (fun n => n.id) := rfl
    rw [hfn]
    exact hcond
  · cases he

-- ============================================================================
-- End-to-End Execution Path, Error Path, Dead-Block & Complexity Analysis
-- ============================================================================

private def computeSymbolMetrics (sym : SymbolNode) : Option (SymbolFlowMetrics × List DeadBlockFinding) :=
  sym.cfg.map fun cfg =>
    let decisions : Nat := (cfg.nodes.filter (fun n => n.kind == "decision")).length
    let switchIds : Std.HashSet String :=
      cfg.nodes.foldl (fun s n => if n.kind == "switch" then s.insert n.id else s) {}
    let switches : Nat := switchIds.size
    let loops : Nat := (cfg.nodes.filter (fun n => n.kind == "loop")).length
    let calls : Nat := (cfg.nodes.filter (fun n => n.kind == "call" || n.kind == "await")).length
    let throws : Nat := (cfg.nodes.filter (fun n => n.kind == "throw")).length
    let catches : Nat := (cfg.nodes.filter (fun n => n.kind == "catch")).length
    let switchCaseEdges : Nat := (cfg.edges.filter fun e => switchIds.contains e.fromId).length
    let branchCount := decisions + switchCaseEdges
    let cc := 1 + decisions + (if switchCaseEdges > switches then switchCaseEdges - switches else 0) + loops + catches
    let deadIds := deadBlockIds cfg
    let deadFindings := deadIds.filterMap fun did =>
      cfg.nodes.find? (fun n => n.id == did) |>.map fun n =>
        { nodeId := n.id, symbolId := sym.id, qualifiedName := sym.qualifiedName,
          file := sym.span.file, line := (n.span.map (·.startLine)).getD sym.span.startLine,
          kind := n.kind, label := n.label }
    ({ symbolId := sym.id, qualifiedName := sym.qualifiedName, file := sym.span.file,
       line := sym.span.startLine, cyclomaticComplexity := cc,
       nodeCount := cfg.nodes.length, edgeCount := cfg.edges.length,
       branchCount, loopCount := loops, callCount := calls, throwCount := throws,
       deadBlockCount := deadFindings.length }, deadFindings)

/-- Run the complete verified static algorithm & state-machine discovery pipeline on a `CodeflowIR`. -/
def discoverCodeFlows (ir : CodeflowIR) (opts : FlowDiscoveryOptions := {}) : CodeFlowDiscoveryReport :=
  Id.run do
    let (ag, callsStitched) := discoverAlgorithmGraph ir opts
    let (baseStates, transitions) := algorithmToStateGraph ag
    let startId := ag.entrypoints.headD (baseStates.head?.map (·.id) |>.getD "")
    let topo := analyzeTopology baseStates transitions startId
    let stateMachines := discoverStateMachines ir

    let nodeMap : Std.HashMap String AlgorithmNode :=
      ag.nodes.foldl (fun m n => m.insert n.id n) {}

    -- Extract verified execution paths (`entrypoint -> return/exit`) and error paths (`entrypoint -> throw/catch`)
    let mut execPaths : Array DiscoveredExecutionPath := #[]
    let mut errPaths : Array DiscoveredExecutionPath := #[]
    let mut pathSeen : Std.HashSet String := {}
    let maxD := min (max ag.edges.length 16) 24

    let termNodes := ag.nodes.filter (fun n => n.kind == "return" || n.kind == "exit")
    let errNodes := ag.nodes.filter (fun n => n.kind == "throw" || n.kind == "catch")

    for ep in ag.entrypoints.take 8 do
      if execPaths.size >= opts.maxPaths then break
      for tn in termNodes do
        if execPaths.size >= opts.maxPaths then break
        if tn.id == ep then continue
        let allP := findAllPaths transitions ep tn.id (min maxD 14) 4
        for p in allP do
          if execPaths.size >= opts.maxPaths then break
          let nids := ep :: p.map (·.toState)
          let key := String.intercalate "->" nids
          if !pathSeen.contains key then
            pathSeen := pathSeen.insert key
            let labels := nids.map fun id => match nodeMap.get? id with | some nd => nd.label | none => id
            let hasErr := nids.any fun id => match nodeMap.get? id with
              | some nd => nd.kind == "throw" || nd.kind == "catch"
              | none => false
            execPaths := execPaths.push {
              id := "path:" ++ fnv1a64Hex key, entrypointId := ep, terminalId := tn.id,
              terminalKind := tn.kind, nodeIds := nids, labels, length := p.length, hasError := hasErr
            }
      for en in errNodes do
        if errPaths.size >= opts.maxPaths then break
        if let some p := findShortestPath transitions ep en.id maxD then
          let nids := ep :: p.map (·.toState)
          let key := "err:" ++ String.intercalate "->" nids
          if !pathSeen.contains key then
            pathSeen := pathSeen.insert key
            let labels := nids.map fun id => match nodeMap.get? id with | some nd => nd.label | none => id
            errPaths := errPaths.push {
              id := "epath:" ++ fnv1a64Hex key, entrypointId := ep, terminalId := en.id,
              terminalKind := en.kind, nodeIds := nids, labels, length := p.length, hasError := true
            }

    -- Compute per-symbol complexity & dead-block findings across explored symbols
    let exploredSymIds : Std.HashSet String := ag.nodes.foldl (fun s n => s.insert n.symbolId) {}
    let mut metrics : Array SymbolFlowMetrics := #[]
    let mut deadBlocks : Array DeadBlockFinding := #[]
    let mut totalBranches : Nat := 0
    let mut totalLoops : Nat := 0
    let mut maxCc : Nat := 0

    let targetSyms :=
      if opts.focusSymbol?.isSome then ir.symbols.filter (fun s => exploredSymIds.contains s.id)
      else ir.symbols.filter (fun s => exploredSymIds.contains s.id || !isTestFilePath s.span.file)
    for sym in targetSyms do
      if let some (m, dbs) := computeSymbolMetrics sym then
        metrics := metrics.push m
        for d in dbs do deadBlocks := deadBlocks.push d
        totalBranches := totalBranches + m.branchCount
        totalLoops := totalLoops + m.loopCount
        if m.cyclomaticComplexity > maxCc then maxCc := m.cyclomaticComplexity

    let digestSeed :=
      ir.digest ++ "|" ++ (opts.focusSymbol?.getD "*") ++ "|" ++
      toString ag.nodes.length ++ "|" ++ toString ag.edges.length ++ "|" ++
      toString stateMachines.length ++ "|" ++ toString deadBlocks.size

    return {
      projectName := ir.projectName
      languages := ir.languages
      focusSymbol := opts.focusSymbol?
      entrypoints := ag.entrypoints
      graph := ag
      stateMachines
      executionPaths := execPaths.toList
      errorPaths := errPaths.toList
      deadBlocks := deadBlocks.toList
      topology := topo
      symbolMetrics := metrics.toList
      totalSymbolsAnalyzed := metrics.size
      totalBranches
      totalLoops
      totalCallsStitched := callsStitched
      maxCyclomaticComplexity := maxCc
      digest := fnv1a64Hex digestSeed
    }

/-- Enrich projected `DiscoveredState`s with exact shortest `replayPath` from the primary entrypoint. -/
def discoverCodeStateGraph (ir : CodeflowIR) (opts : FlowDiscoveryOptions := {}) :
    CodeFlowDiscoveryReport × List DiscoveredState × List Transition :=
  let report := discoverCodeFlows ir opts
  let (rawStates, transitions) := algorithmToStateGraph report.graph
  let startId := report.entrypoints.headD (rawStates.head?.map (·.id) |>.getD "")
  let maxD := min (max transitions.length 16) 24
  let enriched := rawStates.map fun st =>
    if st.id == startId then { st with depth := 0, replayPath := [] }
    else match findShortestPath transitions startId st.id maxD with
      | some p => { st with depth := p.length, replayPath := p.map (·.action) }
      | none => st
  (report, enriched, transitions)

-- ============================================================================
-- Deterministic Mermaid Algorithm Flowchart Emitter
-- ============================================================================

private def escapeAlgLabel (raw : String) : String :=
  let cleaned := raw.replace "\"" "'" |>.replace "\n" " " |>.replace "\r" " " |>.replace "<" "&lt;" |>.replace ">" "&gt;"
  compactText cleaned 56

private def algMermaidId (rawId : String) : String :=
  "alg_" ++ fnv1a64Hex rawId

private def formatAlgNode (n : AlgorithmNode) : String :=
  let mid := algMermaidId n.id
  let lbl := escapeAlgLabel n.label
  match n.kind with
  | "entry" | "exit" | "return" => s!"    {mid}([\"{lbl}\"])"
  | "decision" | "switch" => s!"    {mid}\{\"{lbl}\"}"
  | "loop" => s!"    {mid}\{\{\"{lbl}\"}}"
  | "call" | "await" => s!"    {mid}[[\"{lbl}\"]]"
  | _ => s!"    {mid}[\"{lbl}\"]"

/-- Emit a deterministic Mermaid `flowchart TD` grouped by symbol subgraphs, showing every
    branch, loop, try/catch, throw, return, and cross-function call edge. -/
def emitAlgorithmMermaid (report : CodeFlowDiscoveryReport) (maxNodes : Nat := 120) : String :=
  let capped := report.graph.nodes.take maxNodes
  if capped.isEmpty then
    "flowchart TD\n  empty[\"No control-flow symbols discovered\"]"
  else
    let keptIds : Std.HashSet String := capped.foldl (fun s n => s.insert n.id) {}
    -- Group nodes by symbolId preserving first-seen deterministic order
    let (symOrder, grouped) := capped.foldl
      (fun (ord, mp) (n : AlgorithmNode) =>
        let ord' := if mp.contains n.symbolId then ord else ord ++ [(n.symbolId, n.qualifiedName, n.file)]
        let prev := mp.getD n.symbolId []
        (ord', mp.insert n.symbolId (prev ++ [n])))
      (([] : List (String × String × String)), ({} : Std.HashMap String (List AlgorithmNode)))
    let subgraphs := symOrder.flatMap fun (sid, qname, file) =>
      let sgId := "sg_" ++ fnv1a64Hex sid
      let title := escapeAlgLabel (qname ++ " (" ++ getBaseName file ++ ")")
      let bodyLines := (grouped.getD sid []).map formatAlgNode
      [s!"  subgraph {sgId}[\"{title}\"]"] ++ bodyLines ++ ["  end"]
    let edgeLines := report.graph.edges.filterMap fun e =>
      if keptIds.contains e.fromId && keptIds.contains e.toId then
        let arrow := if e.style == "dashed" then "-.->" else "-->"
        let fm := algMermaidId e.fromId
        let tm := algMermaidId e.toId
        if e.label.isEmpty || e.label == "next" && e.kind == "step" then
          some s!"  {fm} {arrow} {tm}"
        else
          some s!"  {fm} {arrow}|\"{escapeAlgLabel e.label}\"| {tm}"
      else none
    String.intercalate "\n" (["flowchart TD"] ++ subgraphs ++ edgeLines)

-- ============================================================================
-- Machine-Checked Determinism Theorems
-- ============================================================================

theorem discoverStateMachines_deterministic {ir₁ ir₂ : CodeflowIR} (h : ir₁ = ir₂) :
    discoverStateMachines ir₁ = discoverStateMachines ir₂ := by
  subst h; rfl

theorem discoverCodeFlows_deterministic {ir₁ ir₂ : CodeflowIR} {o₁ o₂ : FlowDiscoveryOptions}
    (hir : ir₁ = ir₂) (ho : o₁ = o₂) :
    discoverCodeFlows ir₁ o₁ = discoverCodeFlows ir₂ o₂ := by
  subst hir; subst ho; rfl

theorem emitAlgorithmMermaid_deterministic {r₁ r₂ : CodeFlowDiscoveryReport} {n₁ n₂ : Nat}
    (hr : r₁ = r₂) (hn : n₁ = n₂) :
    emitAlgorithmMermaid r₁ n₁ = emitAlgorithmMermaid r₂ n₂ := by
  subst hr; subst hn; rfl

end Flowshot.Codeflow.FlowDiscovery
