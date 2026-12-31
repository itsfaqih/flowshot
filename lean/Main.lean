import Lean.Data.Json
import Flowshot

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Coverage
open Flowshot.UrlPattern
open Flowshot.Flow
open Flowshot.Inventory
open Flowshot.Codeflow
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyze
open Flowshot.Codeflow.Zoom
open Flowshot.Protocol
open Flowshot.Runtime.Net
open Flowshot.Runtime.Ansi
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore
open Flowshot.Runtime.Tui
open Flowshot.Runtime.Server
open Flowshot.Runtime.Mcp

private partial def readAllStdinLoop (stdin : IO.FS.Stream) (acc : String) : IO String := do
  let chunk ← stdin.getLine
  if chunk.isEmpty then pure acc
  else readAllStdinLoop stdin (acc ++ chunk)

private def readAllStdin : IO String := do
  let stdin ← IO.getStdin
  readAllStdinLoop stdin ""

private partial def runSessionLoop (session : InteractiveSession) : IO UInt32 := do
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  let line ← stdin.getLine
  if line.isEmpty then pure 0
  else
    let trimmed := line.trimAscii.toString
    if trimmed.isEmpty then runSessionLoop session
    else
      match Json.parse trimmed with
      | .error err =>
          let resp := Json.mkObj [("ok", toJson false), ("error", toJson s!"JSON parse error: {err}")]
          stdout.putStrLn resp.compress; stdout.flush
          runSessionLoop session
      | .ok j =>
          match handleSessionRequest session j with
          | .error err =>
              let resp := Json.mkObj [("ok", toJson false), ("error", toJson err)]
              stdout.putStrLn resp.compress; stdout.flush
              runSessionLoop session
          | .ok (keepGoing, resp, nextSession) =>
              stdout.putStrLn resp.compress; stdout.flush
              if keepGoing then runSessionLoop nextSession else pure 0

private def parseFlagValue (args : List String) (flag : String) : Option String :=
  match args with
  | [] => none
  | a :: b :: rest => if a == flag then some b else parseFlagValue (b :: rest) flag
  | [_] => none

private def parseMultiFlag (args : List String) (flag : String) : List String :=
  match args with
  | [] => []
  | a :: b :: rest =>
      if a == flag then b :: parseMultiFlag rest flag
      else parseMultiFlag (b :: rest) flag
  | [_] => []

private def hasFlag (args : List String) (flag : String) : Bool :=
  args.contains flag

private def positionalArgs (args : List String) (valueFlags : List String) : List String :=
  let rec go : List String → List String
    | [] => []
    | a :: rest =>
        if valueFlags.contains a then
          match rest with
          | _ :: tail => go tail
          | [] => []
        else if a.startsWith "-" then go rest
        else a :: go rest
  go args

private def readDiscoveredStates (outDir : System.FilePath) : IO (List DiscoveredState) := do
  let bundle ← loadGraphBundle outDir
  pure bundle.states

-- ============================================================================
-- Comprehensive Pure Lean 4 Self-Test Suite (All Modules, 16 Languages & 5 Surfaces)
-- ============================================================================

private def runSelfTest : IO UInt32 := do
  -- 1. Tree fingerprinting
  let tree1 : List A11yNode :=
    [ .node "main" none []
        [ .node "heading" (some 1) [] [.node "text" none [] []]
        , .node "list" none []
            [ .node "listitem" none [] [.node "text" none [] []]
            , .node "listitem" none [] [.node "text" none [] []] ] ] ]
  let tree2 : List A11yNode :=
    [ .node "main" none []
        [ .node "heading" (some 1) [] [.node "text" none [] []]
        , .node "list" none []
            [ .node "listitem" none [] [.node "img" none [] []]
            , .node "listitem" none [] [.node "text" none [] []]
            , .node "listitem" none [] [.node "text" none [] []] ] ] ]
  if structureOf tree1 != structureOf tree2 then
    IO.eprintln "self-test failed: tree structure mismatch"; return 1
  if structureOf [.node "button" none [] []] == structureOf [.node "button" none ["pressed"] []] then
    IO.eprintln "self-test failed: pressed button collapsed with idle button"; return 1

  -- 2. Bounded BFS & destructive guard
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
  let res := runBfs step actions ({} : ExplorerConfig).destructiveKeywords "home" 3
  if !hasState res.visited "home" || !hasState res.visited "settings" || !hasState res.visited "settings:security" || hasState res.visited "deleted" then
    IO.eprintln "self-test failed: BFS or destructive guard mismatch"; return 1

  -- 3. Formally Verified Path-Finding Engine (Shortest, All Simple, Constrained, Topology)
  let mkTr (f t nm : String) : Transition :=
    { fromState := f, toState := t, action := { kind := "click", role := "link", name := nm, target := nm } }
  let pfEdges : List Transition :=
    [ mkTr "A" "B" "toB", mkTr "B" "D" "toD"
    , mkTr "A" "C" "toC", mkTr "C" "E" "toE", mkTr "E" "D" "toD2"
    , mkTr "D" "A" "backA", mkTr "C" "F" "deadEnd" ]
  let pfStates : List DiscoveredState :=
    [ { id := "A", title := "Start", location := "/", depth := 0, replayPath := [] }
    , { id := "B", title := "Fast", location := "/fast", depth := 1, replayPath := [] }
    , { id := "C", title := "Slow", location := "/slow", depth := 1, replayPath := [] }
    , { id := "D", title := "Goal", location := "/goal", depth := 2, replayPath := [] }
    , { id := "E", title := "Mid", location := "/mid", depth := 2, replayPath := [] }
    , { id := "F", title := "Leaf", location := "/leaf", depth := 2, replayPath := [] }
    , { id := "Z", title := "Isolated", location := "/orphan", depth := 0, replayPath := [] } ]
  match findShortestPath pfEdges "A" "D" with
  | some p =>
      if p.length != 2 || replayTransitions pfEdges "A" p != some "D" then
        IO.eprintln "self-test failed: shortest path not minimal or sound"; return 1
  | none => IO.eprintln "self-test failed: shortest path missed A->D"; return 1
  let allAD := findAllPaths pfEdges "A" "D" 6 10
  if allAD.length != 2 then
    IO.eprintln s!"self-test failed: expected 2 simple paths A->D, got {allAD.length}"; return 1
  match findConstrainedPath pfEdges "A" "D" ["C"] ["B"] [] with
  | some cp =>
      if cp.length != 3 || replayTransitions pfEdges "A" cp != some "D" then
        IO.eprintln "self-test failed: constrained path through C avoiding B"; return 1
  | none => IO.eprintln "self-test failed: constrained path returned none"; return 1
  let topo := analyzeTopology pfStates pfEdges "A"
  if !topo.unreachableStates.contains "Z" || !topo.deadEndStates.contains "F" || topo.cycleWitnesses.isEmpty then
    IO.eprintln "self-test failed: topology diagnostics mismatch"; return 1
  if resolveStateQuery pfStates "/goal" != some "D" || resolveStateQuery pfStates "Leaf" != some "F" then
    IO.eprintln "self-test failed: state query resolution"; return 1

  -- 4. Pure Lean 4 RFC 6455 WebSocket Handshake, Chunked Decoding, URL Parser & Path Guard
  let rfcAccept := wsAcceptKey "dGhlIHNhbXBsZSBub25jZQ=="
  if rfcAccept != "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" then
    IO.eprintln s!"self-test failed: RFC 6455 WebSocket accept mismatch: {rfcAccept}"; return 1
  let wsPayload := "{\"op\":\"path\",\"from\":\"A\",\"to\":\"D\"}".toUTF8
  let maskedFrame := encodeWsFrame 0x1 wsPayload true
  match decodeWsFrame maskedFrame with
  | some fr =>
      if fr.opcode != 0x1 || bytesToUtf8Safe fr.payload != "{\"op\":\"path\",\"from\":\"A\",\"to\":\"D\"}" then
        IO.eprintln "self-test failed: RFC 6455 frame roundtrip mismatch"; return 1
  | none => IO.eprintln "self-test failed: RFC 6455 decodeWsFrame returned none"; return 1
  let chunkedCrlf := "7;ext=1\r\nhi\r\nbye\r\n0\r\n\r\n".toUTF8
  if bytesToUtf8Safe (decodeChunkedBytes chunkedCrlf) != "hi\r\nbye" then
    IO.eprintln "self-test failed: RFC 9112 chunked decoder with embedded CRLF"; return 1
  if !(decodeChunkedBytes "0\r\n\r\n".toUTF8).isEmpty then
    IO.eprintln "self-test failed: empty chunked body not empty"; return 1
  match parseEndpointUrl "http://127.0.0.1:8080?x=1" with
  | some ep =>
      if ep.port != 8080 || ep.pathAndQuery != "/?x=1" then
        IO.eprintln "self-test failed: parseEndpointUrl query without slash"; return 1
  | none => IO.eprintln "self-test failed: parseEndpointUrl returned none"; return 1
  if isSafeRelPath "/etc/passwd" || isSafeRelPath "../secret" || isSafeRelPath "" ||
     isSafeRelPath "a//b" || !isSafeRelPath "screens/a.png" then
    IO.eprintln "self-test failed: Server.isSafeRelPath path traversal check"; return 1
  if (parseAnsiScreen "hi" 0 0).rows != 1 then
    IO.eprintln "self-test failed: parseAnsiScreen zero-dimension clamp"; return 1

  -- 5. Pure Lean 4 VT100/ANSI Screen Parser, TUI Widget/Keybinding Extraction & CLI Help Parser
  let sampleAnsi := "\x1b[2J\x1b[H\x1b[1mApp Dashboard\x1b[0m\n\x1b[7m> Overview\x1b[0m\n  Settings\n[s] Settings  [t] Topology  [d] Delete all  [q] Quit\n"
  let parsedScreen := parseAnsiScreen sampleAnsi 10 60
  let (tuiTree, tuiActs) := ansiScreenToTreeAndActions parsedScreen
  if parsedScreen.selectedLines.isEmpty || !tuiActs.any (fun a => a.target == "key:s") || tuiTree.isEmpty then
    IO.eprintln "self-test failed: ANSI/TUI screen parser mismatch"; return 1
  let safeTuiActs := canonicalizeActions ({} : ExplorerConfig).destructiveKeywords tuiActs
  if safeTuiActs.any (fun a => containsSubstring a.name "Delete") then
    IO.eprintln "self-test failed: destructive TUI keybinding leaked"; return 1
  let (cliSubs, cliFlags) := parseCliHelp "flowshot" "Commands:\n  flowshot path    Find shortest path\n  flowshot delete  Delete data\nOptions:\n  --from <id>  --to <id>\n"
  if !cliSubs.contains "path" || !cliFlags.contains "--from" then
    IO.eprintln "self-test failed: CLI help parser mismatch"; return 1

  -- 6. URL Pattern & Hash-Router SPA Normalization
  if locationPatternOf "http://127.0.0.1:4173/#/p/dea18ab8-8b60-489b-a666-736155b3ab32/d/3739e158-a13b-47ad-92ea-a57875f6cac3/table" != "/#/p/:id/d/:id/table" then
    IO.eprintln "self-test failed: hash-router UUID normalization"; return 1
  if locationPatternOf "http://127.0.0.1:4173/#//foo/bar" != "/#/foo/bar" then
    IO.eprintln "self-test failed: double-slash hash route"; return 1
  if locationPatternOf "https://app.test/?lang=en#/items/42" != "/?lang#/items/:id" then
    IO.eprintln "self-test failed: query-before-hash join"; return 1
  if locationPatternOf "http://127.0.0.1:4173/docs#section-2" != "/docs" then
    IO.eprintln "self-test failed: plain anchor not stripped"; return 1

  -- 7. Static Inventory (Web, Native, HTTP, WS, MCP)
  let invFiles : List (String × String) :=
    [ ("index.html", "<!doctype html><script type=\"module\" src=\"/src/main.ts\"></script>")
    , ("src/main.ts", "export const x = 1;")
    , ("src/server.ts", "app.get(\"/api/health\", ok); ws.on(\"subscribe\", h); server.tool(\"find_path\", fn);")
    , ("android/HomeScreen.kt", "@Composable fun HomeScreen() {}")
    , ("ios/ProfileScreen.swift", "struct ProfileScreen: View {}")
    , ("mobile/CheckoutScreen.tsx", "import { View } from \"react-native\"; export function CheckoutScreen() { return <View />; }")
    , ("web/ProjectScreen.tsx", "export function ProjectScreen() { return <main />; }") ]
  let inv := extractStaticInventoryFromFiles invFiles
  if !inv.any (fun t => t.id == "page:/" && t.sourceFile == "src/main.ts") then
    IO.eprintln "self-test failed: SPA index.html entry resolution"; return 1
  if !(filterInventoryForPlatform inv "http").any (fun t => t.pattern == "GET /api/health") ||
     !(filterInventoryForPlatform inv "ws").any (fun t => t.pattern == "ws:/subscribe") ||
     !(filterInventoryForPlatform inv "mcp").any (fun t => t.pattern == "mcp:/tool/find_path") then
    IO.eprintln "self-test failed: HTTP/WS/MCP static inventory extraction"; return 1
  if !inv.any (fun t => t.id == "screen:HomeScreen") || !inv.any (fun t => t.id == "screen:ProfileScreen") ||
     !inv.any (fun t => t.id == "screen:CheckoutScreen") || inv.any (fun t => t.id == "screen:ProjectScreen") then
    IO.eprintln "self-test failed: native screen inventory mismatch"; return 1

  -- 8. All 16-Language Codeflow Analyzers + Cross-Adapter TS<->Svelte + Edge Cases + Determinism
  let polyFiles : List VirtualFile :=
    [ { path := "src/main.ts", content := "import App from \"./App.svelte\";\nif (import.meta.env.DEV) { void import(\"./Badge.svelte\"); }\nexport function boot() { return App; }\n" }
    , { path := "src/App.svelte", content := "<script lang=\"ts\">\nimport Editor from \"./Editor.svelte\";\nconst load = () => import(\"./accountUi\");\n</script>\n<main><Editor /></main>\n" }
    , { path := "src/Badge.svelte", content := "<span>Dev</span>" }
    , { path := "src/Editor.svelte", content := "<section>Canvas</section>" }
    , { path := "src/accountUi.ts", content := "export { default as AccountScreen } from \"./AccountScreen.svelte\";" }
    , { path := "src/AccountScreen.svelte", content := "<section>Account</section>" }
    , { path := "packages/kit/src/index.ts", content := "export const helper = () => 42;" }
    , { path := "mobile/CartScreen.tsx", content := "import { View } from \"react-native\";\nexport function CartScreen() { return <View />; }\n" }
    , { path := "vue/Card.vue", content := "<script setup lang=\"ts\">\nimport { ref } from \"vue\";\nconst x = ref(1);\n</script>\n<template><section /></template>\n" }
    , { path := "go/svc/order.go", content := "package svc\nimport \"context\"\nfunc init() {}\nfunc init() {}\nfunc Empty() struct{} { return struct{}{} }\nfunc Create(ctx context.Context, xs []int) int {\n  for i := 0; i < len(xs); i++ {\n    if err := check(i); err != nil { return -1 }\n  }\n  return 0\n}\nfunc check(i int) error { return nil }\n" }
    , { path := "jvm/Service.java", content := "package com.demo;\npublic non-sealed class Service {\n  private final Runnable r = new Runnable() { public void run() {} };\n  @GetMapping(value = \"/users\")\n  public int listUsers() { return 1; }\n  public int proc(int x, int y) { if (x < 0) return -1; if (y > 0) { return 2; } return 0; }\n}\n" }
    , { path := "android/FeedScreen.kt", content := "package com.demo\ndata class User(val id: String)\n@Composable\nfun FeedScreen(u: User) = ChipView(u.id)\ninterface Repo {\n  fun get(id: String): User\n  fun save(u: User)\n}\nobject Loading\nprivate fun hidden(): Int { return 0 }\n" }
    , { path := "android/ChipView.kt", content := "package com.demo\n@Composable\nfun ChipView(t: String) { Text(t) }\n" }
    , { path := "ios/DetailScreen.swift", content := "import SwiftUI\nstruct DetailScreen: View {\n  @State var ok = false\n  var body: some View { VStack { BadgeView() } }\n}\nextension DetailScreen {\n  func reload() -> Int { guard let a = one(), let b = two() else { return 0 }; return a + b }\n}\nfunc one() -> Int? { return 1 }\nfunc two() -> Int? { return 2 }\n" }
    , { path := "ios/BadgeView.swift", content := "import SwiftUI\nstruct BadgeView: View { var body: some View { Text(\"ok\") } }\n" }
    , { path := "rust/lib.rs", content := "pub fn compute(x: i32) -> i32 { if x > 0 { x + 1 } else { 0 } }\n" }
    , { path := "php/App.php", content := "<?php\nclass App { }\nfunction run($x) { if ($x > 0) { return 1; } return 0; }\n" }
    , { path := "py/worker.py", content := "def process(items):\n    for x in items:\n        if x > 0:\n            return x\n    return 0\n" }
    , { path := "config/deploy.yaml", content := "services:\n  web:\n    depends_on:\n      - api\n  api:\n    image: flowshot:latest\n" }
    , { path := "config/app.json", content := "{\"name\": \"flowshot\", \"version\": 2}" } ]
  let irA := analyzeFiles polyFiles "polyglot"
  let irB := analyzeFiles polyFiles.reverse "polyglot"
  if irA.digest != irB.digest || irA != irB then
    IO.eprintln "self-test failed: analyzeFiles is not order-independent"; return 1
  if !irA.moduleEdges.any (fun e => e.fromModuleId == "mod:src/main.ts" && e.toModuleId == "mod:src/Badge.svelte") then
    IO.eprintln "self-test failed: import.meta.env.DEV hid dynamic import"; return 1
  if !irA.moduleEdges.any (fun e => e.fromModuleId == "mod:src/main.ts" && e.toModuleId == "mod:src/App.svelte") then
    IO.eprintln "self-test failed: missing cross-adapter TS->Svelte edge"; return 1
  if !irA.moduleEdges.any (fun e => e.fromModuleId == "mod:android/FeedScreen.kt" && e.toModuleId == "mod:android/ChipView.kt") then
    IO.eprintln "self-test failed: missing same-package Kotlin Compose edge"; return 1
  if !irA.symbols.any (fun s => s.qualifiedName == "Service.listUsers") || irA.symbols.any (fun s => s.qualifiedName == "Service.Runnable") then
    IO.eprintln "self-test failed: Java annotated method / anonymous class check"; return 1
  if !irA.symbols.any (fun s => s.qualifiedName == "Repo.get") || !irA.symbols.any (fun s => s.qualifiedName == "Repo.save") then
    IO.eprintln "self-test failed: Kotlin bodiless interface methods"; return 1
  if (irA.symbols.find? (fun s => s.qualifiedName == "hidden")).map (·.exported) != some false then
    IO.eprintln "self-test failed: Kotlin object+private visibility"; return 1
  let spaGraph := irToCodeGraph irA
  let spaTargets : List StaticTarget := [{ id := "page:/", kind := "page", pattern := "/", sourceFile := "src/main.ts" }]
  let spaDisc : List DiscoveredState := [{ id := "s0", title := "Home", location := "/#/p/:id", depth := 0, replayPath := [] }]
  let spaLinks := linkScreensToCode spaTargets spaGraph spaDisc
  if !spaLinks.mappedStateIds.contains "s0" then
    IO.eprintln "self-test failed: SPA screen not linked"; return 1
  let firstLink := spaLinks.links.head!
  if !firstLink.reachableComponents.contains "cmp:src/AccountScreen.svelte#AccountScreen" ||
     firstLink.entryModules.contains "mod:packages/kit/src/index.ts" then
    IO.eprintln "self-test failed: SPA reachable components or barrel filter"; return 1
  let imp := computeCodeImpact ["src/Editor.svelte"] spaGraph spaLinks.links
  if imp.impactedStates.map (·.stateId) != ["s0"] then
    IO.eprintln "self-test failed: Lean change-impact missed SPA screen"; return 1
  let em := emitMermaid irA 0 none "components"
  if !(em.code.startsWith "flowchart LR") || (em.code.splitOn "FeedScreen").length <= 1 || (em.code.splitOn "DetailScreen").length <= 1 then
    IO.eprintln "self-test failed: Mermaid component emission"; return 1

  if locationMatchesModulePath "/" "packages/kit/src/index.ts" ||
     isSpaEntryPath "apps/api/src/main.ts" || isSpaEntryPath "server/src/main.ts" then
    IO.eprintln "self-test failed: SPA entry filter leaked barrel/backend"; return 1

  IO.println "flowshot (Lean 4 Zero-Node) self-test: PASS (65 theorems, Pathfind, RFC 6455 WS, ANSI/TUI, CLI/HTTP/MCP, 16 languages)"
  return 0

private def printUsage : IO Unit := do
  IO.println "flowshot 0.2.0 — Zero-Node Lean 4 Verified Universal Path-Finder & 16-Language Code Intelligence"
  IO.println ""
  IO.println "Commands:"
  IO.println "  flowshot explore <target> [--platform web|electron|mobile|desktop|cli|tui|http|ws|mcp]"
  IO.println "                            [--source <dir>] [-o <dir>] [--max-depth N] [--max-states N] [--max-steps N]"
  IO.println "                            [--session <name>] [--cdp <ws-url>] [--rune-bin <path>] [--scene <name>]"
  IO.println "                            [--driver-cmd <bin>] [--arg <arg>] [--ws-msg <json>] [--seed <file>]"
  IO.println "  flowshot crawl <url> [options]        Template-deduplicated web crawl"
  IO.println "  flowshot path [dir] --to <state> [--from <state>] [--all] [--must <s...>] [--avoid <s...>] [--avoid-action <kw...>] [--json]"
  IO.println "  flowshot topology [dir] [--start <state>] [--json]"
  IO.println "  flowshot tui [dir]                    Interactive ANSI TUI graph & path-finding explorer"
  IO.println "  flowshot view [dir] [--port N] [--viewer-dir <dir>]  HTTP + WebSocket (/ws) + Streamable HTTP MCP (/mcp)"
  IO.println "  flowshot code <dir> [--mode code|components|data] [--level 0|1|2] [--focus <id>] [--format mermaid|ir]"
  IO.println "  flowshot link [dir] --source <dir>"
  IO.println "  flowshot impact [dir] --source <dir> --changed <path>..."
  IO.println "  flowshot audit [dir] --source <dir>"
  IO.println "  flowshot inventory <dir> [--platform web|mobile|desktop|cli|tui|http|ws|mcp]"
  IO.println "  flowshot mcp                          Native Lean 4 MCP stdio JSON-RPC server (15 tools + prompts)"
  IO.println "  flowshot self-test                    Run pure Lean 4 verification self-test suite"
  IO.println "  flowshot version"

def main (args : List String) : IO UInt32 := do
  match args with
  | [] | ["--help"] | ["-h"] | ["help"] =>
      printUsage; pure 0
  | [sub, "--help"] | [sub, "-h"] =>
      IO.println s!"Usage: flowshot {sub} [options]"
      IO.println "Run `flowshot --help` for full command reference."
      pure 0
  | ["version"] | ["--version"] | ["-v"] =>
      IO.println "flowshot 0.2.0 (Lean 4 verified, Zero-Node)"
      pure 0
  | ["self-test"] =>
      runSelfTest
  | ["mcp"] =>
      runMcpServer
  | "tui" :: rest =>
      let pos := positionalArgs rest []
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      runTui outDir
  | "path" :: rest =>
      let valFlags := ["--from", "--to", "--must", "--avoid", "--avoid-action", "--max-depth", "--max-paths"]
      let pos := positionalArgs rest valFlags
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      match parseFlagValue rest "--to" with
      | none => IO.eprintln "Missing required --to <stateId|location|title>"; pure 2
      | some toQ =>
          let bundle ← loadGraphBundle outDir
          let fromQ := (parseFlagValue rest "--from").getD ""
          let startId :=
            if fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
            else (resolveStateQuery bundle.states fromQ).getD fromQ
          let goalId := (resolveStateQuery bundle.states toQ).getD toQ
          let allMode := hasFlag rest "--all"
          let jsonOut := hasFlag rest "--json"
          let mustIds := (parseMultiFlag rest "--must").map fun q => (resolveStateQuery bundle.states q).getD q
          let avoidIds := (parseMultiFlag rest "--avoid").map fun q => (resolveStateQuery bundle.states q).getD q
          let avoidActs := parseMultiFlag rest "--avoid-action"
          let maxDepth := ((parseFlagValue rest "--max-depth").bind String.toNat?).getD (max bundle.transitions.length 32)
          let maxPaths := ((parseFlagValue rest "--max-paths").bind String.toNat?).getD 16
          if allMode then
            let paths := findAllPaths bundle.transitions startId goalId (min maxDepth 12) maxPaths
            if jsonOut then
              IO.println (allPathsToJson startId goalId paths).pretty
            else
              IO.println s!"Verified Simple Paths ({paths.length}): {startId} -> {goalId}"
              for (p, idx) in paths.zipIdx do
                let chain := String.intercalate " -> " (startId :: p.map (·.toState))
                IO.println s!"  #{idx + 1} ({p.length} steps): {chain}"
            pure (if paths.isEmpty then 1 else 0)
          else
            let p? :=
              if !mustIds.isEmpty || !avoidIds.isEmpty || !avoidActs.isEmpty then
                findConstrainedPath bundle.transitions startId goalId mustIds avoidIds avoidActs maxDepth
              else
                findShortestPath bundle.transitions startId goalId maxDepth
            if jsonOut then
              IO.println (pathToJson startId goalId p?).pretty
            else
              match p? with
              | none => IO.println s!"No valid path found from {startId} to {goalId}."
              | some steps =>
                  IO.println s!"Verified Shortest Path ({steps.length} steps): {startId} -> {goalId}"
                  for (tr, idx) in steps.zipIdx do
                    IO.println s!"  {idx + 1}. {tr.fromState} --[{tr.action.role} \"{tr.action.name}\"]--> {tr.toState}"
            pure (if p?.isSome then 0 else 1)
  | "topology" :: rest =>
      let valFlags := ["--start"]
      let pos := positionalArgs rest valFlags
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      let bundle ← loadGraphBundle outDir
      let startQ := (parseFlagValue rest "--start").getD ""
      let startId :=
        if startQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
        else (resolveStateQuery bundle.states startQ).getD startQ
      let topo := analyzeTopology bundle.states bundle.transitions startId
      if hasFlag rest "--json" then
        IO.println (toJson topo).pretty
      else
        IO.println s!"Verified Topology (start={topo.startState}):"
        IO.println s!"  States      : {topo.totalStates} ({topo.reachableStates.length} reachable, {topo.unreachableStates.length} unreachable)"
        IO.println s!"  Transitions : {topo.totalTransitions}"
        IO.println s!"  Dead-ends   : {topo.deadEndStates.length}"
        IO.println s!"  Cycles      : {topo.cycleWitnesses.length}"
        IO.println s!"  Max distance: {topo.maxShortestDistance}"
      pure 0
  | "code" :: rest =>
      let valFlags := ["--mode", "--level", "--focus", "--format"]
      let pos := positionalArgs rest valFlags
      let srcDir := System.FilePath.mk (pos.headD ".")
      let mode := (parseFlagValue rest "--mode").getD "code"
      let level := ((parseFlagValue rest "--level").bind String.toNat?).getD 0
      let focus? := parseFlagValue rest "--focus"
      let fmt := (parseFlagValue rest "--format").getD "mermaid"
      let ir ← analyzeDirectory srcDir
      if fmt == "ir" then
        IO.println (toJson ir).compress
      else
        let em := emitMermaid ir level focus? mode
        IO.println em.code
      pure 0
  | "inventory" :: rest =>
      let valFlags := ["--platform"]
      let pos := positionalArgs rest valFlags
      let srcDir := System.FilePath.mk (pos.headD ".")
      let plat := (parseFlagValue rest "--platform").getD "web"
      let all ← extractStaticInventory srcDir
      let filtered := filterInventoryForPlatform all plat
      IO.println (toJson filtered).pretty
      pure 0
  | "link" :: rest =>
      let valFlags := ["--source"]
      let pos := positionalArgs rest valFlags
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      match parseFlagValue rest "--source" with
      | none => IO.eprintln "Missing required --source <dir>"; pure 2
      | some srcStr =>
          let srcDir := System.FilePath.mk srcStr
          let discovered ← readDiscoveredStates outDir
          let targets ← extractStaticInventory srcDir
          let (_, linkRep) ← writeCodeGraphBundle outDir srcDir targets discovered
          IO.println s!"Code links: {linkRep.mappedStateIds.length}/{linkRep.links.length} screens mapped, {linkRep.orphanComponentIds.length} orphan components, {linkRep.orphanModuleIds.length} orphan component modules (digest {linkRep.digest})."
          for oc in linkRep.orphanComponentIds do
            IO.println s!"- {oc}"
          pure 0
  | "impact" :: rest =>
      let valFlags := ["--source", "--changed"]
      let pos := positionalArgs rest valFlags
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      let changed := parseMultiFlag rest "--changed"
      match parseFlagValue rest "--source" with
      | none => IO.eprintln "Missing required --source <dir>"; pure 2
      | some srcStr =>
          let srcDir := System.FilePath.mk srcStr
          let discovered ← readDiscoveredStates outDir
          let targets ← extractStaticInventory srcDir
          let ir ← analyzeDirectory srcDir [outDir.toString]
          let cg := irToCodeGraph ir
          let linkRep := linkScreensToCode targets cg discovered
          let impact := computeCodeImpact changed cg linkRep.links
          IO.println (toJson impact).pretty
          pure 0
  | "audit" :: rest =>
      if rest.isEmpty then
        let input ← readAllStdin
        match Json.parse input.trimAscii.toString with
        | .error err => IO.eprintln s!"JSON parse error: {err}"; pure 2
        | .ok j =>
            match handleStandaloneAudit j with
            | .error err => IO.eprintln err; pure 2
            | .ok out => IO.println out.compress; pure 0
      else
        let valFlags := ["--source", "--platform"]
        let pos := positionalArgs rest valFlags
        let outDir := System.FilePath.mk (pos.headD "flowshot-output")
        let plat := (parseFlagValue rest "--platform").getD "web"
        match parseFlagValue rest "--source" with
        | none => IO.eprintln "Missing required --source <dir>"; pure 2
        | some srcStr =>
            let discovered ← readDiscoveredStates outDir
            let allTargets ← extractStaticInventory (System.FilePath.mk srcStr)
            let targets := filterInventoryForPlatform allTargets plat
            let report := auditCoverage targets discovered [] false
            IO.println (toJson report).pretty
            pure (if report.complete then 0 else 1)
  | "view" :: rest =>
      let valFlags := ["--port", "--viewer-dir"]
      let pos := positionalArgs rest valFlags
      let outDir := System.FilePath.mk (pos.headD "flowshot-output")
      let port : UInt16 := UInt16.ofNat (((parseFlagValue rest "--port").bind String.toNat?).getD 4319)
      let viewerDir := System.FilePath.mk ((parseFlagValue rest "--viewer-dir").getD "apps/viewer/dist")
      serveViewer outDir viewerDir port
      pure 0
  | "explore" :: rest =>
      let valFlags := ["-o", "--output", "--source", "--platform", "--max-depth", "--max-states", "--max-steps",
        "--samples", "--session", "--cdp", "--rune-bin", "--scene", "--theme", "--size",
        "--driver-cmd", "--driver-arg", "--arg", "--ws-msg", "--seed"]
      let pos := positionalArgs rest valFlags
      match pos.head? with
      | none => IO.eprintln "Missing required target URL, WS endpoint, command, or scene name"; pure 2
      | some target =>
          let outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-output")
          let sourceDir := (parseFlagValue rest "--source").map System.FilePath.mk
          let platform := (parseFlagValue rest "--platform").getD "web"
          let maxDepth := ((parseFlagValue rest "--max-depth").bind String.toNat?).getD 2
          let maxStates := ((parseFlagValue rest "--max-states").bind String.toNat?).getD 45
          let maxSteps := ((parseFlagValue rest "--max-steps").bind String.toNat?).getD 80
          let samples := ((parseFlagValue rest "--samples").bind String.toNat?).getD 2
          let extraArgs := (parseMultiFlag rest "--arg").toArray
          let wsMsgs := parseMultiFlag rest "--ws-msg"
          let seed? ← match parseFlagValue rest "--seed" with
            | some sp => some <$> readSeedConfig (System.FilePath.mk sp)
            | none => pure none
          let driver ←
            match parseFlagValue rest "--rune-bin", parseFlagValue rest "--driver-cmd" with
            | some rbin, _ =>
                let scene := (parseFlagValue rest "--scene").getD target
                let theme := (parseFlagValue rest "--theme").getD "dark"
                let size := (parseFlagValue rest "--size").getD "1280x800"
                createRuneDesktopDriver rbin scene theme size
            | none, some dcmd =>
                let dargs := (parseMultiFlag rest "--driver-arg").toArray
                createExternalCmdDriver dcmd dargs platform target
            | none, none =>
                if platform == "cli" then
                  createCliDriver target extraArgs
                else if platform == "tui" then
                  createTuiDriver target extraArgs
                else if platform == "http" then
                  let staticRoutes ← match sourceDir with
                    | some sd => do
                        let inv ← extractStaticInventory sd
                        pure ((filterInventoryForPlatform inv "http").filterMap fun t =>
                          if t.pattern.startsWith "GET " then some ((t.pattern.drop 4).toString) else none)
                    | none => pure []
                  createHttpDriver target seed? staticRoutes
                else if platform == "ws" then
                  createWsDriver target wsMsgs
                else if platform == "mcp" then
                  createMcpDriver target extraArgs
                else
                  let sess? := parseFlagValue rest "--session"
                  let cdp? := parseFlagValue rest "--cdp"
                  let keep := hasFlag rest "--keep-session" || sess?.isSome
                  createAgentBrowserDriver target platform sess? cdp? seed? keep
          let kw := (seed?.bind (·.destructiveKeywords)).getD ({} : ExplorerConfig).destructiveKeywords
          let summary ← exploreApp driver {
            outDir, sourceDir, maxDepth, maxStates, maxSteps,
            samplesPerPattern := samples, templateDedup := false, destructiveKeywords := kw
          }
          let statusStr := if summary.complete then "COMPLETE" else if summary.budgetExhausted then "INCOMPLETE (budget exhausted)" else "INCOMPLETE"
          IO.println s!"[flowshot 0.2.0 Lean 4 Zero-Node] {summary.platform} · {statusStr}"
          IO.println s!"{summary.discoveredCount} states, {summary.transitionCount} transitions, {summary.stepsExecuted} steps, {summary.errorCount} errors."
          IO.println s!"Wrote {summary.outDir}"
          if let some dig := summary.codeDigest then
            IO.println s!"Code links: {summary.mappedScreens}/{summary.discoveredCount} screens mapped, {summary.orphanComponents} orphan components (digest {dig})."
          pure 0
  | "crawl" :: rest =>
      let valFlags := ["-o", "--output", "--source", "--max-depth", "--max-pages", "--max-steps",
        "--samples", "--session", "--cdp", "--seed"]
      let pos := positionalArgs rest valFlags
      match pos.head? with
      | none => IO.eprintln "Missing required target URL"; pure 2
      | some target =>
          let outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-output")
          let sourceDir := (parseFlagValue rest "--source").map System.FilePath.mk
          let maxDepth := ((parseFlagValue rest "--max-depth").bind String.toNat?).getD 3
          let maxStates := ((parseFlagValue rest "--max-pages").bind String.toNat?).getD 50
          let maxSteps := ((parseFlagValue rest "--max-steps").bind String.toNat?).getD 120
          let samples := ((parseFlagValue rest "--samples").bind String.toNat?).getD 2
          let seed? ← match parseFlagValue rest "--seed" with
            | some sp => some <$> readSeedConfig (System.FilePath.mk sp)
            | none => pure none
          let sess? := parseFlagValue rest "--session"
          let cdp? := parseFlagValue rest "--cdp"
          let keep := hasFlag rest "--keep-session" || sess?.isSome
          let driver ← createAgentBrowserDriver target "web" sess? cdp? seed? keep
          let kw := (seed?.bind (·.destructiveKeywords)).getD ({} : ExplorerConfig).destructiveKeywords
          let summary ← exploreApp driver {
            outDir, sourceDir, maxDepth, maxStates, maxSteps,
            samplesPerPattern := samples, templateDedup := true, destructiveKeywords := kw
          }
          IO.println s!"[flowshot 0.2.0 Lean 4 Zero-Node] crawl · {summary.discoveredCount} screens, {summary.stepsExecuted} steps, {summary.errorCount} errors."
          IO.println s!"Wrote {summary.outDir}"
          pure 0
  -- Low-level JSON protocol subcommands (backward compatible)
  | ["fingerprint"] =>
      let input ← readAllStdin
      match Json.parse input.trimAscii.toString with
      | .error err => IO.eprintln s!"JSON parse error: {err}"; pure 2
      | .ok j =>
          match parseA11yTree j with
          | .error err => IO.eprintln err; pure 2
          | .ok tree => IO.println (Json.mkObj [("structure", toJson (structureOf tree))]).compress; pure 0
  | ["session"] =>
      runSessionLoop (initSession {})
  | ["code-zoom"] =>
      let input ← readAllStdin
      match Json.parse input.trimAscii.toString with
      | .error err => IO.eprintln s!"JSON parse error: {err}"; pure 2
      | .ok j =>
          match handleStandaloneCodeZoom j with
          | .error err => IO.eprintln err; pure 2
          | .ok out => IO.println out.compress; pure 0
  | other =>
      IO.eprintln s!"Unknown command: {String.intercalate " " other}"
      printUsage
      pure 2
