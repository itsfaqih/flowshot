import Lean.Data.Json
import Flowshot

open Lean (Json toJson)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Coverage
open Flowshot.Protocol

private partial def readAllStdinLoop (stdin : IO.FS.Stream) (acc : String) : IO String := do
  let chunk ← stdin.getLine
  if chunk.isEmpty then
    pure acc
  else
    readAllStdinLoop stdin (acc ++ chunk)

private def readAllStdin : IO String := do
  let stdin ← IO.getStdin
  readAllStdinLoop stdin ""

private partial def runSessionLoop (session : InteractiveSession) : IO UInt32 := do
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let line ← stdin.getLine
  if line.isEmpty then
    pure 0
  else
    let trimmed := line.trimAscii.toString
    if trimmed.isEmpty then
      runSessionLoop session
    else
      match Json.parse trimmed with
      | .error err =>
          let resp := Json.mkObj [("ok", toJson false), ("error", toJson s!"JSON parse error: {err}")]
          stdout.putStrLn resp.compress
          stdout.flush
          runSessionLoop session
      | .ok j =>
          match handleSessionRequest session j with
          | .error err =>
              let resp := Json.mkObj [("ok", toJson false), ("error", toJson err)]
              stdout.putStrLn resp.compress
              stdout.flush
              runSessionLoop session
          | .ok (keepGoing, resp, nextSession) =>
              stdout.putStrLn resp.compress
              stdout.flush
              if keepGoing then
                runSessionLoop nextSession
              else
                pure 0

private def runSelfTest : IO UInt32 := do
  -- 1. Tree fingerprinting collapses repeated siblings, drops data-only roles,
  --    and distinguishes interactive state flags & live-region content.
  let tree1 : List A11yNode :=
    [ .node "main" none []
        [ .node "heading" (some 1) [] [.node "text" none [] []]
        , .node "list" none []
            [ .node "listitem" none [] [.node "text" none [] []]
            , .node "listitem" none [] [.node "text" none [] []]
            ]
        ]
    ]
  let tree2 : List A11yNode :=
    [ .node "main" none []
        [ .node "heading" (some 1) [] [.node "text" none [] []]
        , .node "list" none []
            [ .node "listitem" none [] [.node "img" none [] []]
            , .node "listitem" none [] [.node "text" none [] []]
            , .node "listitem" none [] [.node "text" none [] []]
            ]
        ]
    ]
  if structureOf tree1 != structureOf tree2 then
    IO.eprintln s!"self-test failed: structure mismatch {structureOf tree1} vs {structureOf tree2}"
    return 1

  let btnIdle : List A11yNode := [ .node "button" none [] [] ]
  let btnPressed : List A11yNode := [ .node "button" none ["pressed"] [] ]
  if structureOf btnIdle == structureOf btnPressed then
    IO.eprintln "self-test failed: pressed button collapsed with idle button"
    return 1

  -- 2. Bounded BFS discovers cyclic graph completely and blocks destructive actions
  let aOpen : Action := { kind := "click", role := "button", name := "Open settings", target := "btn:settings" }
  let aTab : Action := { kind := "click", role := "tab", name := "Security", target := "tab:security" }
  let aBack : Action := { kind := "click", role := "button", name := "Close", target := "btn:close" }
  let aDanger : Action := { kind := "click", role := "button", name := "Delete account", target := "btn:delete" }
  let step : StateId → Action → Option StateId := fun s a =>
    if s == "home" && a == aOpen then some "settings"
    else if s == "home" && a == aDanger then some "deleted"
    else if s == "settings" && a == aTab then some "settings:security"
    else if s == "settings" && a == aBack then some "home"
    else if s == "settings:security" && a == aBack then some "home"
    else none
  let actions : StateId → List Action := fun s =>
    if s == "home" then [aDanger, aOpen]
    else if s == "settings" then [aBack, aTab]
    else if s == "settings:security" then [aBack]
    else []
  let cfg : ExplorerConfig := {}
  let res := runBfs step actions cfg.destructiveKeywords "home" 3
  if !hasState res.visited "home" || !hasState res.visited "settings" || !hasState res.visited "settings:security" then
    IO.eprintln "self-test failed: missing reachable state in BFS"
    return 1
  if hasState res.visited "deleted" then
    IO.eprintln "self-test failed: destructive action was not blocked"
    return 1

  -- 3. Coverage audit detects uncovered static targets deterministically
  let targets : List StaticTarget :=
    [ { id := "route:/", kind := "route", pattern := "/", sourceFile := "app/page.tsx" }
    , { id := "route:/billing", kind := "route", pattern := "/billing", sourceFile := "app/billing/page.tsx" }
    ]
  let discovered : List DiscoveredState :=
    [ { id := "home", title := "Home", location := "/", depth := 0, replayPath := [] } ]
  let report := auditCoverage targets discovered [] false
  if report.complete || report.coveredTargets.length != 1 || report.uncoveredTargets.length != 1 then
    IO.eprintln "self-test failed: coverage audit mismatch"
    return 1

  IO.println "flowshot-engine self-test: PASS"
  return 0

def main (args : List String) : IO UInt32 := do
  match args with
  | ["version"] =>
      IO.println "flowshot-engine 0.1.0 (Lean 4 verified)"
      pure 0
  | ["fingerprint"] =>
      let input ← readAllStdin
      match Json.parse input.trimAscii.toString with
      | .error err =>
          IO.eprintln s!"JSON parse error: {err}"
          pure 2
      | .ok j =>
          match parseA11yTree j with
          | .error err =>
              IO.eprintln err
              pure 2
          | .ok tree =>
              IO.println (Json.mkObj [("structure", toJson (structureOf tree))]).compress
              pure 0
  | ["session"] =>
      runSessionLoop (initSession {})
  | ["audit"] =>
      let input ← readAllStdin
      match Json.parse input.trimAscii.toString with
      | .error err =>
          IO.eprintln s!"JSON parse error: {err}"
          pure 2
      | .ok j =>
          match handleStandaloneAudit j with
          | .error err =>
              IO.eprintln err
              pure 2
          | .ok out =>
              IO.println out.compress
              pure 0
  | ["self-test"] =>
      runSelfTest
  | _ =>
      IO.eprintln "Usage: flowshot-engine <version|fingerprint|session|audit|self-test>"
      pure 2
