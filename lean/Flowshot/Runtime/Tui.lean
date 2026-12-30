import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Protocol

namespace Flowshot.Runtime.Tui

open Lean (Json FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Pathfind

structure GraphBundle where
  states : List DiscoveredState
  transitions : List Transition
  deriving Repr, Inhabited

/-- Load discovered states and transitions from `qa-report.json` in `outDir`. -/
def loadGraphBundle (outDir : System.FilePath) : IO GraphBundle := do
  let qaPath := outDir / "qa-report.json"
  if !(← qaPath.pathExists) then
    throw (IO.userError s!"No qa-report.json found in {outDir}")
  let raw ← IO.FS.readFile qaPath
  let j ← match Json.parse raw with
    | .ok v => pure v
    | .error e => throw (IO.userError s!"Invalid qa-report.json: {e}")
  let states : List DiscoveredState :=
    match (j.getObjVal? "discovered").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
    | .error _ => []
  let transitions : List Transition :=
    match (j.getObjVal? "transitions").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
    | .error _ => []
  pure { states, transitions }

private structure TuiState where
  cursor : Nat := 0
  fromIdx : Nat := 0
  goalIdx : Option Nat := none
  mode : String := "states" -- "states" | "path" | "all_paths" | "topology"
  statusMsg : String := "Use [j/k] move, [s] set start, [g] find path, [a] all paths, [t] topology, [q] quit"

private def renderScreen (bundle : GraphBundle) (st : TuiState) : String :=
  Id.run do
    let n := bundle.states.length
    let startId := (bundle.states[st.fromIdx]?).map (·.id) |>.getD ""
    let cursorState? := bundle.states[st.cursor]?
    let goalState? := st.goalIdx.bind (fun idx => bundle.states[idx]?) |>.orElse (fun _ => cursorState?)
    let mut out := "\x1b[2J\x1b[H"
    out := out ++ "\x1b[1m┌─ flowshot TUI Path-Finder (Lean 4 Verified) ─────────────────────────────────┐\x1b[0m\n"
    out := out ++ s!"│ Mode: {st.mode}  │  States: {n}  │  Transitions: {bundle.transitions.length}  │  Start: {startId}\n"
    out := out ++ "├──────────────────────────────────────────────────────────────────────────────┤\n"

    if st.mode == "topology" then
      let topo := analyzeTopology bundle.states bundle.transitions startId
      out := out ++ s!"  Reachable from {startId}: {topo.reachableStates.length}/{topo.totalStates}\n"
      out := out ++ s!"  Unreachable : {topo.unreachableStates.length}\n"
      out := out ++ s!"  Dead-ends   : {topo.deadEndStates.length} ({String.intercalate ", " (topo.deadEndStates.take 6)})\n"
      out := out ++ s!"  Cycles      : {topo.cycleWitnesses.length}\n"
      out := out ++ s!"  Max distance: {topo.maxShortestDistance}\n"
    else if st.mode == "path" || st.mode == "all_paths" then
      match goalState? with
      | none => out := out ++ "  No goal state selected.\n"
      | some goal =>
          if st.mode == "path" then
            match findShortestPath bundle.transitions startId goal.id with
            | none => out := out ++ s!"  No path found: {startId} -> {goal.id}\n"
            | some steps =>
                out := out ++ s!"  Verified Shortest Path ({steps.length} steps): {startId} -> {goal.id} ({goal.location})\n"
                for (tr, idx) in steps.zipIdx do
                  out := out ++ s!"    {idx + 1}. {tr.fromState} --[{tr.action.role} \"{tr.action.name}\"]--> {tr.toState}\n"
          else
            let allP := findAllPaths bundle.transitions startId goal.id 8 8
            out := out ++ s!"  Verified Simple Paths ({allP.length} found): {startId} -> {goal.id}\n"
            for (p, idx) in allP.zipIdx do
              let chain := String.intercalate " -> " (startId :: p.map (·.toState))
              out := out ++ s!"    #{idx + 1} ({p.length} steps): {chain}\n"
    else
      let windowStart := if st.cursor >= 8 then st.cursor - 7 else 0
      let slice := (bundle.states.drop windowStart).take 8
      for (s, offset) in slice.zipIdx do
        let idx := windowStart + offset
        let isCur := idx == st.cursor
        let isStart := idx == st.fromIdx
        let tag := if isStart then "[FROM] " else ""
        let line := s!"{tag}{s.id}  {s.location}  ({s.title})"
        if isCur then
          out := out ++ s!"\x1b[7m> {line.take 74}\x1b[0m\n"
        else
          out := out ++ s!"  {line.take 74}\n"
      if let some cur := cursorState? then
        let outs := bundle.transitions.filter (fun tr => tr.fromState == cur.id)
        out := out ++ "├──────────────────────────────────────────────────────────────────────────────┤\n"
        out := out ++ s!"  Outgoing from {cur.id} ({outs.length}):\n"
        for tr in outs.take 4 do
          out := out ++ s!"    --[{tr.action.role} \"{tr.action.name}\"]--> {tr.toState}\n"

    out := out ++ "├──────────────────────────────────────────────────────────────────────────────┤\n"
    out := out ++ "│ [j] Down  [k] Up  [s] Set Start  [g] Shortest Path  [a] All Paths  [t] Topo  │\n"
    out := out ++ "│ [Tab] Cycle View  [Esc] States  [q] Quit                                     │\n"
    out := out ++ "└──────────────────────────────────────────────────────────────────────────────┘\n"
    out := out ++ s!"{st.statusMsg}\n"
    out

private def nextMode : String → String
  | "states" => "path"
  | "path" => "all_paths"
  | "all_paths" => "topology"
  | _ => "states"

/-- Step TUI state purely on one keystroke token (also used directly in self-tests). -/
def stepTuiKey (stateCount : Nat) (st : TuiState) (key : String) : Bool × TuiState :=
  let maxIdx := if stateCount == 0 then 0 else stateCount - 1
  if key == "q" || key == "Q" || key == "\x03" then (false, st)
  else if key == "j" || key == "\x1b[B" then
    let nextCur := min maxIdx (st.cursor + 1)
    (true, { st with cursor := nextCur, statusMsg := s!"Selected state #{nextCur}" })
  else if key == "k" || key == "\x1b[A" then
    let nextCur := if st.cursor > 0 then st.cursor - 1 else 0
    (true, { st with cursor := nextCur, statusMsg := s!"Selected state #{nextCur}" })
  else if key == "s" then
    (true, { st with fromIdx := st.cursor, statusMsg := s!"Start state set to #{st.cursor}" })
  else if key == "g" || key == "\r" || key == "\n" then
    (true, { st with goalIdx := some st.cursor, mode := "path", statusMsg := s!"Shortest path to #{st.cursor}" })
  else if key == "a" then
    (true, { st with goalIdx := some st.cursor, mode := "all_paths", statusMsg := s!"All simple paths to #{st.cursor}" })
  else if key == "t" then
    (true, { st with mode := "topology", statusMsg := "Showing verified graph topology" })
  else if key == "\t" then
    let nm := nextMode st.mode
    (true, { st with mode := nm, statusMsg := s!"Switched view to {nm}" })
  else if key == "\x1b" then
    (true, { st with mode := "states", statusMsg := "Returned to state list" })
  else
    (true, st)

/-- Run the interactive Lean 4 ANSI TUI path-finding explorer (`flowshot tui [dir]`). -/
def runTui (outDir : System.FilePath) : IO UInt32 := do
  let bundle ← loadGraphBundle outDir
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let setTty (args : Array String) : IO Bool := do
    try
      let p ← IO.Process.spawn { cmd := "stty", args, stdin := .inherit, stdout := .piped, stderr := .piped }
      let code ← p.wait
      pure (code == 0)
    catch _ => pure false
  -- Use `-icanon -echo -isig min 0 time 1` so Ctrl-C arrives cleanly as byte 0x03
  -- (allowing `finally` to always restore `stty sane`) and ESC vs CSI arrow keys
  -- (`\x1b[A` / `\x1b[B`) are disambiguated cleanly without blocking.
  let rawEnabled ← setTty #["-icanon", "-echo", "-isig", "min", "1", "time", "0"]
  try
    let mut st : TuiState := {}
    stdout.putStr (renderScreen bundle st)
    stdout.flush

    let mut running := true
    while running do
      let bytes ← stdin.read 1
      if bytes.isEmpty then break
      let b0 := bytes.get! 0
      let key ←
        if b0 == 0x1b then
          if rawEnabled then
            let _ ← setTty #["min", "0", "time", "1"]
            let b1 ← stdin.read 1
            let res ←
              if b1.size == 1 && b1.get! 0 == 0x5b then
                let b2 ← stdin.read 1
                if b2.size == 1 then
                  pure s!"\x1b[{Char.ofNat (b2.get! 0).toNat}"
                else pure "\x1b"
              else pure "\x1b"
            let _ ← setTty #["min", "1", "time", "0"]
            pure res
          else pure "\x1b"
        else pure (String.singleton (Char.ofNat b0.toNat))
      let (keep, nextSt) := stepTuiKey bundle.states.length st key
      st := nextSt
      if !keep then
        running := false
        break
      if running then
        stdout.putStr (renderScreen bundle st)
        stdout.flush
    pure 0
  finally
    if rawEnabled then
      let _ ← setTty #["sane"]
      pure ()

end Flowshot.Runtime.Tui
