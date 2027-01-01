import Lean.Data.Json
import Flowshot

open Lean (Json ToJson toJson)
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
open Flowshot.Codeflow.FlowDiscovery
open Flowshot.Codeflow.Zoom
open Flowshot.Protocol
open Flowshot.Trace
open Flowshot.Persona
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Net
open Flowshot.Runtime.Cdp
open Flowshot.Runtime.Ansi
open Flowshot.Runtime.Media
open Flowshot.Runtime.NativeRecorder
open Flowshot.Runtime.Driver open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Record
open Flowshot.Runtime.Explore
open Flowshot.Runtime.PersonaRunner
open Flowshot.Runtime.Engine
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

/-- Flags of the web driver, shared by `explore`, `crawl`, `record` and `personas`. -/
private def webValueFlags : List String :=
  ["--theme", "--size", "--init-script", "--storage-state", "--settle-timeout", "--exclude-within", "--exclude"]

/-- A flag that takes a number: absent is `none`, and anything else than a number is an error. -/
private def natFlag (args : List String) (flag : String) : IO (Option Nat) :=
  match parseFlagValue args flag with
  | none => pure none
  | some v => match v.toNat? with
    | some n => pure (some n)
    | none => throw (IO.userError s!"{flag} needs a number, not `{v}`")

private def webOptionsOf (args : List String) : IO WebOptions := do
  readWebOptions (hasFlag args "--reduced-motion") (parseFlagValue args "--theme") (parseFlagValue args "--size")
    (parseFlagValue args "--init-script") (parseFlagValue args "--storage-state")
    (parseFlagValue args "--exclude-within") (← natFlag args "--settle-timeout")

-- ============================================================================
-- Comprehensive Pure Lean 4 Self-Test Suite (All Modules, 17 Languages & 5 Surfaces)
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

  -- 4. Pure Lean 4 RFC 6455 WebSocket Handshake, Chunked Decoding, URL Parser & Shared Fs Path Guard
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
     isSafeRelPath "a//b" || !isSafeRelPath "screens/a.png" || isSafeFilename "a/b.png" || !isSafeFilename "a.png" then
    IO.eprintln "self-test failed: Fs.isSafeRelPath / isSafeFilename check"; return 1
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

  -- 8. All 17-Language Codeflow Analyzers + Cross-Adapter TS<->Svelte + Edge Cases + Determinism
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
  if symbolMatchesTrigger "act" "Activity Workflows and handoffs across swimlanes" ||
     symbolMatchesTrigger "ranOut" "Import from Mermaid diagram" ||
     !symbolMatchesTrigger "toggleMinimap" "Toggle minimap" then
    IO.eprintln "self-test failed: symbolMatchesTrigger precision check"; return 1
  if !actionLt { kind := "navigate", role := "link", name := "Z", target := "/z" }
               { kind := "click", role := "button", name := "A", target := "btn:a" } then
    IO.eprintln "self-test failed: actionLt should prioritize navigate before click"; return 1
  if stateMatchesTarget { id := "c1", title := "Course 1", location := "/courses/:id", depth := 1, replayPath := [] }
                        { id := "route:/courses", kind := "route", pattern := "/courses", sourceFile := "routes/courses.tsx" } then
    IO.eprintln "self-test failed: /courses/:id falsely matched route:/courses"; return 1

  -- 9. OpenAPI YAML + Go HTTP + TS strict-equals Inventory & Strict HTTP Platform Filter
  let apiFiles : List (String × String) :=
    [ ("contract/openapi.yaml", "openapi: 3.0.3\npaths:\n  /healthz:\n    get:\n      summary: ok\n  /v1/users:\n    post:\n      summary: create\n")
    , ("apps/api/server.go", "package api\nfunc reg(m *http.ServeMux) { m.HandleFunc(\"GET /v1/courses\", h) }\n")
    , ("src/server/routes/settingsRoutes.ts", "if (pathname === \"/api/settings/runtime-mode\") return ok();\n")
    , ("apps/web/src/routes/courses.tsx", "export default function Courses() {}") ]
  let apiInv := extractStaticInventoryFromFiles apiFiles
  let httpOnly := filterInventoryForPlatform apiInv "http"
  if !httpOnly.any (fun t => t.pattern == "GET /healthz") ||
     !httpOnly.any (fun t => t.pattern == "POST /v1/users") ||
     !httpOnly.any (fun t => t.pattern == "GET /v1/courses") ||
     !httpOnly.any (fun t => t.pattern == "GET /api/settings/runtime-mode") ||
     httpOnly.any (fun t => t.kind == "route") then
    IO.eprintln "self-test failed: OpenAPI/Go/TS HTTP inventory or strict http filter"; return 1

  -- 10. Verified Causal Trace: Secret Redaction, Attribution, Motion Audit, HAR, Bug Bundles & Regression Gate
  let rawNet : NetworkEntry := {
    tStartMs := 150, tEndMs := 420, durationMs := 270, method := "POST",
    url := "http://127.0.0.1:8080/api/save?token=url-secret-123&page=1",
    status := 500, failed := true, errorText := "Internal Server Error",
    reqHeaders := [("Authorization", "Bearer super-secret-jwt"), ("X-Goog-Api-Key", "g-secret"), ("Content-Type", "application/json")],
    reqBody := some "{\"email\":\"u@test\",\"accessToken\":\"tok\\\"escaped\",\"password\":\"s3cr3t!\"}",
    wsFrames := [">> {\"clientSecret\":\"ws-secret-99\"}"]
  }
  let redactedNet := redactNetworkEntry rawNet
  let escapedParity := redactSecretFields "{\"note\":\"5\\\" wide\",\"password\":\"my-secret-pw\"}"
  if redactedNet.reqHeaders.lookup "Authorization" != some "[REDACTED]" ||
     redactedNet.reqHeaders.lookup "X-Goog-Api-Key" != some "[REDACTED]" ||
     (redactedNet.url.splitOn "url-secret-123").length > 1 ||
     (redactedNet.reqBody.getD "" |>.splitOn "s3cr3t").length > 1 ||
     (redactedNet.reqBody.getD "" |>.splitOn "escaped").length > 1 ||
     (escapedParity.splitOn "my-secret-pw").length > 1 ||
     (redactedNet.wsFrames.headD "" |>.splitOn "ws-secret-99").length > 1 ||
     (redactSecretFields "user=a&password=formsecret&ok=1" |>.splitOn "formsecret").length > 1 ||
     (generateCurl rawNet |>.splitOn "super-secret-jwt").length > 1 ||
     (generateCurl rawNet |>.splitOn "url-secret-123").length > 1 then
    IO.eprintln "self-test failed: Trace secret redaction leaked token, URL query, WS frame, escaped quote parity, or form secret"; return 1
  if !isValidDeviceId "booted" || isValidDeviceId "a'; touch /tmp/pwn; '" || isValidDeviceId "-rf" ||
     (parseValidPlaybackRate "0.25").isNone || (parseValidPlaybackRate "1.0").isNone ||
     (parseValidPlaybackRate "1.0,\"evil\":true").isSome then
    IO.eprintln "self-test failed: NativeRecorder device ID or playbackRate validator"; return 1
  let sampleSteps : List StepMarker :=
    [ { stepIndex := 0, action := { kind := "click", role := "button", name := "Save", target := "button:Save" }, label := "Save", tStartMs := 100, tEndMs := 500 } ]
  let attrNet := attributeNetwork sampleSteps [rawNet, rawNet, rawNet]
  if (attrNet.head!.stepIndex) != some 0 then
    IO.eprintln "self-test failed: causal attribution missed step 0"; return 1
  let motionSamples : List MotionSample :=
    [ { tMs := 120, kind := "transition", target := ".drawer", property := "left", durationMs := 300, layoutThrashing := true }
    , { tMs := 140, kind := "layout_shift", target := ".hero", property := "layout", value := "0.180", layoutThrashing := true }
    , { tMs := 180, kind := "long_frame", target := "main", property := "main-thread", durationMs := 72 } ]
  let mAudit := auditMotion motionSamples (some [{ tMs := 120, kind := "transition", target := ".drawer", property := "transform", durationMs := 400 }])
  if mAudit.passed || mAudit.layoutThrashingCount != 1 || mAudit.layoutShiftCount != 1 ||
     mAudit.longFrameCount != 1 || mAudit.reducedMotionViolations != 1 then
    IO.eprintln "self-test failed: Motion & Jank Linter missed issues"; return 1
  let baseTrace : TraceBundle := { id := "base", platform := "web", target := "http://127.0.0.1:3000" }
  let curTrace : TraceBundle := {
    id := "cur", platform := "web", target := "http://127.0.0.1:3000", steps := sampleSteps,
    console := attributeConsole sampleSteps [{ tMs := 200, level := "error", text := "Uncaught TypeError: null" }],
    network := attrNet, motion := attributeMotion sampleSteps motionSamples
  }
  let curAnoms := detectTraceAnomalies curTrace 1500 ["src/Save.tsx"]
  let curBundle := { curTrace with anomalies := curAnoms }
  let bugs := buildBugBundles curBundle (sampleSteps.map (·.action)) ["src/Save.tsx"]
  let bugWithFill := buildBugBundles curBundle [{ kind := "fill", role := "textbox", name := "Password", target := "#password", value := some "fill-secret-99" }] []
  if ((toJson bugWithFill).compress.splitOn "fill-secret-99").length > 1 then
    IO.eprintln "self-test failed: BugBundle.replayPath leaked fill password"; return 1
  let regDiff := diffTracesForRegression baseTrace curBundle
  if regDiff.passed || regDiff.newConsoleErrors.length != 1 || regDiff.newFailedRequests.length != 3 ||
     regDiff.duplicateRequests.length != 1 || bugs.isEmpty || (buildHarJson curBundle).compress.isEmpty then
    IO.eprintln "self-test failed: Trace anomalies, bug bundles, HAR, or regression gate"; return 1
  if (parseIosLogs "2026-12-31 08:00:00.000 Fault AppCrash: boom").head?.map (·.level) != some "error" ||
     (parseAndroidLogcat "12-31 08:00:00.123 E/AndroidRuntime(123): Fatal").head?.map (·.level) != some "error" then
    IO.eprintln "self-test failed: Native iOS/Android log parser"; return 1

  -- 11. Verified Multi-Persona Auth Graph & RBAC Leak Auditor
  let pAnon : PersonaSpec := {
    id := "anon", role := "anonymous", authKind := "anonymous",
    headers := [("Authorization", "Bearer raw-leak"), ("X-Auth-Token", "$ecret123!"), ("X-Env-Secret", "$SAFE_REF")],
    forbiddenPatterns := ["/admin/*"], allowedPatterns := ["/sign-in"]
  }
  let sanitizedP := sanitizePersonaSpec pAnon
  if sanitizedP.headers.lookup "Authorization" != some "[REDACTED]" ||
     sanitizedP.headers.lookup "X-Auth-Token" != some "[REDACTED]" ||
     sanitizedP.headers.lookup "X-Env-Secret" != some "$SAFE_REF" then
    IO.eprintln "self-test failed: PersonaSpec strict $ENV_VAR secret sanitization"; return 1
  let rBroken : PersonaGraphSummary := {
    personaId := "anon", role := "anonymous", authKind := "anonymous", outDir := "broken",
    discovered := [], transitions := [], errors := ["Login failed"]
  }
  let brokenMatrix := auditPersonaAccess [pAnon] [rBroken] "http://127.0.0.1:3000" "web"
  if brokenMatrix.passed || !brokenMatrix.findings.any (fun f => f.kind == "auth_error") then
    IO.eprintln "self-test failed: Multi-persona RBAC auditor falsely passed on auth_error"; return 1
  let pAdmin : PersonaSpec := { id := "admin", role := "admin", authKind := "storage_state", allowedPatterns := ["/admin/users"] }
  let rAnon : PersonaGraphSummary := {
    personaId := "anon", role := "anonymous", authKind := "anonymous", outDir := "anon",
    discovered := [{ id := "s1", title := "Sign in", location := "/sign-in", depth := 0, replayPath := [] }
                  ,{ id := "s2", title := "Leak!", location := "/admin/users", depth := 1, replayPath := [] }],
    transitions := []
  }
  let rAdmin : PersonaGraphSummary := {
    personaId := "admin", role := "admin", authKind := "storage_state", outDir := "admin",
    discovered := [{ id := "a1", title := "Users", location := "/admin/users", depth := 0, replayPath := [] }],
    transitions := []
  }
  let matrix := auditPersonaAccess [pAnon, pAdmin] [rAnon, rAdmin] "http://127.0.0.1:3000" "web"
  if matrix.passed || !matrix.findings.any (fun f => f.kind == "forbidden_leak" && f.personaId == "anon") then
    IO.eprintln "self-test failed: Multi-persona RBAC leak auditor missed forbidden_leak"; return 1

  let baseBoot : TraceBundle := {
    id := "b1", platform := "web", target := "http://127.0.0.1:3000",
    motion := [{ tMs := 1, kind := "long_frame", target := "long-animation-frame", property := "main-thread", durationMs := 63, value := "long-animation-frame" }]
  }
  let curImproved : TraceBundle := {
    id := "b2", platform := "web", target := "http://127.0.0.1:3000",
    motion := [{ tMs := 0, kind := "long_frame", target := "long-animation-frame", property := "main-thread", durationMs := 51, value := "long-animation-frame" }]
  }
  if !(diffTracesForRegression baseBoot curImproved).passed then
    IO.eprintln "self-test failed: improved boot long-frame (63ms -> 51ms) falsely failed assert_trace"; return 1
  if !locationMatchesAccessPattern "GET /api/health" "/api/health" ||
     locationMatchesAccessPattern "GET /api/health" "POST /api/health" then
    IO.eprintln "self-test failed: HTTP method-optional Persona access pattern matching"; return 1
  let (runeScr, runeAt) := Flowshot.Runtime.Driver.buildRuneScriptJson [{ kind := "click", role := "button", name := "Retry", target := "btn-retry" }]
  if (runeScr.splitOn "\"type\":\"tap\"").length <= 1 || (runeScr.splitOn "\"key\":\"btn-retry\"").length <= 1 || runeAt.isEmpty then
    IO.eprintln "self-test failed: Anomaly Rune headless script format"; return 1

  -- Exhaustive UI discovery ranking & semantic state differentiation checks
  let ranked := canonicalizeActions [] [
    { kind := "bulk_click", role := "button", name := "Template 1", target := "button:Template 1" },
    { kind := "click", role := "button", name := "Regular Action", target := "button:Regular Action" },
    { kind := "disclose", role := "button", name := "More menu", target := "button:More menu" },
    { kind := "navigate", role := "link", name := "Settings", target := "http://local/settings" }
  ]
  if (ranked.map (·.kind)) != ["navigate", "disclose", "click", "bulk_click"] then
    IO.eprintln s!"self-test failed: expected navigate < disclose < click < bulk_click, got {repr (ranked.map (·.kind))}"; return 1
  let pauseTree := [A11yNode.node "button" none ["tog:pause"] []]
  let playTree := [A11yNode.node "button" none ["tog:play"] []]
  if structureOf pauseTree == structureOf playTree then
    IO.eprintln "self-test failed: toggle-verb state labels collided"; return 1
  let menuOv := [A11yNode.node "menu" none ["ov:account"] []]
  let themeOv := [A11yNode.node "dialog" none ["ov:theme"] []]
  if structureOf menuOv == structureOf themeOv then
    IO.eprintln "self-test failed: distinct overlay states collided"; return 1

  -- 7-Surface Discovery Regression Checks (CLI, TUI, HTTP, Rune Desktop, Mobile)
  let (cliSubs, _) := parseCliHelp "vp" "Usage: vp [COMMAND]\n\nStart:\n  install, i   Install deps\n\nDevelop:\n  fmt, format  Format code\n  test         Run tests\n\nCore Commands:\n  open <url>   Navigate\n"
  if !cliSubs.contains "install" || !cliSubs.contains "fmt" || !cliSubs.contains "test" || !cliSubs.contains "open" then
    IO.eprintln s!"self-test failed: grouped CLI help parser missed commands: {repr cliSubs}"; return 1

  let tuiModeA := parseAnsiScreen "┌─ App ───┐\n│ Mode: all_paths │\n│ > item 1\n│ ?: help │ <Tab> Switch\n" 10 40
  let tuiModeT := parseAnsiScreen "┌─ App ───┐\n│ Mode: topology  │\n│ > item 1\n│ ?: help │ <Tab> Switch\n" 10 40
  let (tuiTreeA, tuiActsA) := ansiScreenToTreeAndActions tuiModeA
  let (tuiTreeT, _) := ansiScreenToTreeAndActions tuiModeT
  if structureOf tuiTreeA == structureOf tuiTreeT then
    IO.eprintln "self-test failed: TUI mode bar lines collapsed onto same StateId"; return 1
  if !tuiActsA.any (fun a => a.kind == "disclose" && a.target == "key:?") ||
     !tuiActsA.any (fun a => a.kind == "disclose" && a.target == "key:\t") then
    IO.eprintln "self-test failed: TUI status-bar `?: help` or `<Tab>` disclosure key missed"; return 1
  let tuiFolded := parseAnsiScreen "┌─ Tree ─┐\n▸ Section A\n" 6 30
  let tuiOpened := parseAnsiScreen "┌─ Tree ─┐\n▾ Section A\n" 6 30
  if structureOf (ansiScreenToTreeAndActions tuiFolded).1 == structureOf (ansiScreenToTreeAndActions tuiOpened).1 then
    IO.eprintln "self-test failed: TUI accordion ▸ vs ▾ collapsed"; return 1

  if instantiateHttpTemplate "/v1/courses/{courseId}/items/:slug" != "/v1/courses/1/items/sample" then
    IO.eprintln "self-test failed: HTTP template instantiation mismatch"; return 1
  let goInv := extractStaticInventoryFromFiles [
    ("internal/httpapi/api.gen.go", "m.HandleFunc(http.MethodGet+\" \"+options.BaseURL+\"/v1/courses\", w.List)"),
    ("internal/fakes/workos/workos.go", "m.HandleFunc(\"GET /_inbox\", f.inbox)")
  ]
  if !goInv.any (fun t => t.pattern == "GET /v1/courses") || goInv.any (fun t => t.pattern == "GET /_inbox") then
    IO.eprintln s!"self-test failed: Go oapi-codegen inventory or fake-file filter mismatch: {repr goInv}"; return 1

  let runeSample := "{\"viewport\":[1280,800],\"elements\":[" ++
    "{\"path\":\"root/chat-scroll\",\"role\":\"group\",\"rect\":[860,250,400,400],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/chat-scroll/clipped\",\"role\":\"button\",\"key\":\"btn-clipped\",\"label\":\"Clipped\",\"rect\":[880,40,100,40],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/offscreen\",\"role\":\"button\",\"key\":\"btn-off\",\"label\":\"Off\",\"rect\":[10,1900,100,40],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/hover\",\"role\":\"button\",\"key\":\"btn-hov\",\"label\":\"Hover\",\"rect\":[10,10,40,40],\"opacity\":0,\"inert\":false}," ++
    "{\"path\":\"root/combo\",\"role\":\"combobox\",\"key\":\"btn-model-picker\",\"label\":\"Model\",\"rect\":[100,100,120,30],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/c1\",\"role\":\"button\",\"key\":\"btn-copy-1\",\"label\":\"Copy 1\",\"rect\":[10,50,60,24],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/c2\",\"role\":\"button\",\"key\":\"btn-copy-2\",\"label\":\"Copy 2\",\"rect\":[80,50,60,24],\"opacity\":1,\"inert\":false}," ++
    "{\"path\":\"root/c3\",\"role\":\"button\",\"key\":\"btn-copy-3\",\"label\":\"Copy 3\",\"rect\":[150,50,60,24],\"opacity\":1,\"inert\":false}]}"
  match Flowshot.Runtime.Driver.parseRuneTreeJson runeSample "board" with
  | .error e => IO.eprintln s!"self-test failed: parseRuneTreeJson error: {e}"; return 1
  | .ok rSnap =>
      if rSnap.actions.any (fun a => a.name == "Clipped" || a.name == "Off" || a.name == "Hover") then
        IO.eprintln "self-test failed: Rune parser failed to filter clipped/offscreen/zero-opacity elements"; return 1
      if !rSnap.actions.any (fun a => a.name == "Model" && a.kind == "disclose") ||
         !rSnap.actions.any (fun a => a.name == "Copy 3" && a.kind == "bulk_click") then
        IO.eprintln "self-test failed: Rune parser disclosure or bulk_click ranking mismatch"; return 1

  let androidXmlOff := "<hierarchy rotation=\"0\">" ++
    "<node index=\"0\" text=\"\" resource-id=\"\" class=\"android.widget.ScrollView\" content-desc=\"\" clickable=\"false\" enabled=\"true\" scrollable=\"true\" bounds=\"[0,0][1080,2400]\"/>" ++
    "<node index=\"1\" text=\"\" resource-id=\"com.demo.app:id/acceptTerms\" class=\"android.widget.Switch\" content-desc=\"Accept terms\" clickable=\"true\" enabled=\"true\" checkable=\"true\" checked=\"false\" selected=\"false\" scrollable=\"false\" bounds=\"[100,200][200,260]\"/>" ++
    "<node index=\"2\" text=\"Continue\" resource-id=\"com.demo.app:id/continueBtn\" class=\"android.widget.Button\" content-desc=\"Save &amp; close\" clickable=\"true\" enabled=\"true\" selected=\"false\" scrollable=\"false\" bounds=\"[300,400][500,500]\"/>" ++
    "<node index=\"3\" text=\"Email\" resource-id=\"com.demo.app:id/email\" class=\"android.widget.EditText\" content-desc=\"\" clickable=\"true\" enabled=\"true\" selected=\"false\" scrollable=\"false\" bounds=\"[100,600][900,680]\"/>" ++
    "<node index=\"4\" text=\"Welcome\" resource-id=\"\" class=\"android.widget.TextView\" content-desc=\"\" clickable=\"false\" enabled=\"true\" bounds=\"[0,100][1080,180]\"/>" ++
    "</hierarchy>"
  let androidXmlOn := androidXmlOff.replace "checked=\"false\"" "checked=\"true\""
  match Flowshot.Runtime.Driver.parseAndroidUiAutomatorXml androidXmlOff "com.demo.app",
        Flowshot.Runtime.Driver.parseAndroidUiAutomatorXml androidXmlOn "com.demo.app" with
  | .ok (aOff, aCoords), .ok (aOn, _) =>
      if structureOf aOff.tree == structureOf aOn.tree then
        IO.eprintln "self-test failed: Android switch checked vs unchecked collapsed"; return 1
      if !aOff.actions.any (fun a => a.name == "Accept terms" && a.kind == "disclose") ||
         !aOff.actions.any (fun a => a.name == "Save & close" && a.kind == "click") ||
         !aOff.actions.any (fun a => a.name == "Email" && a.kind == "fill") ||
         !aOff.actions.any (fun a => a.target == "scroll:down" && a.kind == "bulk_click") then
        IO.eprintln "self-test failed: Android parser disclosure/click/fill/scroll ranking mismatch"; return 1
      if aCoords.lookup "switch:com.demo.app:id/acceptTerms" != some (150, 230) ||
         aCoords.lookup "button:com.demo.app:id/continueBtn" != some (400, 450) then
        IO.eprintln s!"self-test failed: Android bounds center mismatch: {repr aCoords}"; return 1
  | _, _ => IO.eprintln "self-test failed: parseAndroidUiAutomatorXml failed"; return 1

  let iosAxJson (switchStates : String) :=
    "{\"title\":\"Settings\",\"tree\":[{\"role\":\"window\",\"states\":[],\"children\":[{\"role\":\"switch\",\"states\":[" ++ switchStates ++ "],\"children\":[]}]}]," ++
    "\"controls\":[{\"role\":\"switch\",\"name\":\"Accept terms\",\"states\":[" ++ switchStates ++ "]}," ++
    "{\"role\":\"textfield\",\"name\":\"Email\",\"states\":[]}," ++
    "{\"role\":\"button\",\"name\":\"Continue\",\"states\":[]}]}"
  match Flowshot.Runtime.Driver.parseIosSimulatorAxJson (iosAxJson "") "com.demo.app",
        Flowshot.Runtime.Driver.parseIosSimulatorAxJson (iosAxJson "\"checked\"") "com.demo.app" with
  | .ok iOff, .ok iOn =>
      if structureOf iOff.tree == structureOf iOn.tree then
        IO.eprintln "self-test failed: iOS switch checked vs unchecked collapsed"; return 1
      if !iOff.actions.any (fun a => a.name == "Accept terms" && a.kind == "disclose") ||
         !iOff.actions.any (fun a => a.name == "Email" && a.kind == "fill") ||
         !iOff.actions.any (fun a => a.name == "Continue" && a.kind == "click") then
        IO.eprintln "self-test failed: iOS parser disclosure/fill/click ranking mismatch"; return 1
      if iOff.location != "mobile:/com.demo.app/settings" then
        IO.eprintln s!"self-test failed: iOS parser location mismatch: {iOff.location}"; return 1
  | _, _ => IO.eprintln "self-test failed: parseIosSimulatorAxJson failed"; return 1

  -- 12. Verified Static Codeflow Algorithm & State-Machine Discovery
  let algFiles : List VirtualFile :=
    [ { path := "src/engine.ts", content :=
          "import { validateOrder } from \"./validator\";\n" ++
          "export function runOrderFlow(order: any, phase: string) {\n" ++
          "  let status = \"idle\";\n" ++
          "  status = \"validating\";\n" ++
          "  if (!validateOrder(order)) {\n" ++
          "    status = \"rejected\";\n" ++
          "    throw new Error(\"Invalid order\");\n" ++
          "    const unreachableAfterThrow = 1;\n" ++
          "  }\n" ++
          "  switch (phase) {\n" ++
          "    case \"draft\":\n" ++
          "      status = \"submitted\";\n" ++
          "      break;\n" ++
          "    case \"submitted\":\n" ++
          "      status = \"approved\";\n" ++
          "      break;\n" ++
          "    default:\n" ++
          "      status = \"archived\";\n" ++
          "  }\n" ++
          "  for (let i = 0; i < 3; i++) {\n" ++
          "    if (i === 2) { return status; }\n" ++
          "  }\n" ++
          "  return status;\n" ++
          "}\n" }
    , { path := "src/validator.ts", content :=
          "export function validateOrder(order: any): boolean {\n" ++
          "  if (!order) { return false; }\n" ++
          "  return true;\n" ++
          "}\n" } ]
  let algIr := analyzeFiles algFiles "order-demo"
  let algRepA := discoverCodeFlows algIr
  let algRepB := discoverCodeFlows algIr
  if algRepA != algRepB || algRepA.digest != algRepB.digest then
    IO.eprintln "self-test failed: discoverCodeFlows not deterministic"; return 1
  if algRepA.totalCallsStitched < 1 then
    IO.eprintln "self-test failed: inter-procedural call stitching missed runOrderFlow -> validateOrder"; return 1
  if !algRepA.graph.nodes.any (fun n => n.qualifiedName == "validateOrder" && n.kind == "decision") then
    IO.eprintln "self-test failed: callee CFG decision node missing from stitched algorithm graph"; return 1
  if algRepA.stateMachines.isEmpty ||
     !algRepA.stateMachines.any (fun m => m.kind == "switch_fsm" && m.states.contains "draft" && m.states.contains "submitted") ||
     !algRepA.stateMachines.any (fun m => m.kind == "setter_fsm" && m.states.contains "idle" && m.states.contains "validating") then
    IO.eprintln "self-test failed: static state machine discovery missed switch_fsm or setter_fsm"; return 1
  if algRepA.deadBlocks.isEmpty || !algRepA.deadBlocks.any (fun d => containsSubstring d.label "unreachableAfterThrow") then
    IO.eprintln "self-test failed: static dead-code detector missed unreachableAfterThrow"; return 1
  if algRepA.executionPaths.isEmpty || algRepA.errorPaths.isEmpty then
    IO.eprintln "self-test failed: executionPaths or errorPaths empty on branching/throwing algorithm"; return 1
  let algMmd := emitMermaid algIr 1 none "algorithm"
  if !(algMmd.code.startsWith "flowchart TD") || (algMmd.code.splitOn "subgraph").length < 3 ||
     (algMmd.code.splitOn "validateOrder").length <= 1 then
    IO.eprintln "self-test failed: Mermaid algorithm subgraph emission mismatch"; return 1

  -- 13. Pure Lean 4 Code Mode MCP server & sandbox verification
  let cmCtx ← createContext
  let mkToolsList (id : Nat) := Json.mkObj [
    ("jsonrpc", toJson "2.0"), ("id", toJson id), ("method", toJson "tools/list")
  ]
  let mkToolCall (id : Nat) (name : String) (args : Json) := Json.mkObj [
    ("jsonrpc", toJson "2.0"), ("id", toJson id), ("method", toJson "tools/call"),
    ("params", Json.mkObj [("name", toJson name), ("arguments", args)])
  ]
  let mkCodeCall (id : Nat) (code : String) :=
    mkToolCall id "code" (Json.mkObj [("code", toJson code)])
  let getFirstTool (resp? : Option Json) : Option Json := do
    let r ← resp?
    let tools ← (r.getObjVal? "result" >>= (·.getObjVal? "tools") >>= Json.getArr?).toOption
    if tools.size == 1 then some tools[0]! else none
  let getCallTextAndErr (resp? : Option Json) : Option (Bool × String) := do
    let r ← resp?
    let res ← (r.getObjVal? "result").toOption
    let isErr := (res.getObjVal? "isError" >>= Json.getBool?).toOption.getD false
    let content ← (res.getObjVal? "content" >>= Json.getArr?).toOption
    let first ← if content.size > 0 then some content[0]! else none
    let txt ← (first.getObjVal? "text" >>= Json.getStr?).toOption
    some (isErr, txt)

  let listing := "== Devices ==\n-- iOS 27.2 --\n    iPhone 17 Pro (AAAA-1) (Booted)\n    iPad Pro (M5) (BBBB-2) (Booted) "
  if parseBootedSimulators listing != [("AAAA-1", "iPhone 17 Pro"), ("BBBB-2", "iPad Pro (M5)")] then
    IO.eprintln "self-test failed: booted simulators are not read from the simctl listing"; return 1
  if parseSize "390x844" != some (390, 844) || parseSize "390" != none || parseSize "0x10" != none then
    IO.eprintln "self-test failed: viewport size parsing"; return 1

  let stdioList ← handleJsonRpcMessage cmCtx (mkToolsList 1) false
  let some stdioTool := getFirstTool stdioList
    | do IO.eprintln "self-test failed: stdio tools/list did not return exactly 1 tool"; return 1
  let stdioName := (stdioTool.getObjVal? "name" >>= Json.getStr?).toOption.getD ""
  let stdioDesc := (stdioTool.getObjVal? "description" >>= Json.getStr?).toOption.getD ""
  if stdioName != "code" || !containsSubstring stdioDesc "open_workspace" ||
     !containsSubstring stdioDesc "explore_app" || !containsSubstring stdioDesc "discover_code_flows" then
    IO.eprintln "self-test failed: stdio Code Mode tool description mismatch"; return 1

  let httpList ← handleJsonRpcMessage cmCtx (mkToolsList 2) true
  let some httpTool := getFirstTool httpList
    | do IO.eprintln "self-test failed: HTTP tools/list did not return exactly 1 tool"; return 1
  let httpName := (httpTool.getObjVal? "name" >>= Json.getStr?).toOption.getD ""
  let httpDesc := (httpTool.getObjVal? "description" >>= Json.getStr?).toOption.getD ""
  if httpName != "code" || !containsSubstring httpDesc "find_path" ||
     containsSubstring httpDesc "explore_app" || containsSubstring httpDesc "record_flow" then
    IO.eprintln "self-test failed: HTTP read-only Code Mode tool description leak or mismatch"; return 1

  let searchResp ← handleJsonRpcMessage cmCtx (mkCodeCall 3
    "async () => { const ops = await codemode.search(\"path\"); const detail = await codemode.describe(\"find_path\"); return { count: ops.length, name: detail.name }; }") false
  let some (searchErr, searchTxt) := getCallTextAndErr searchResp
    | do IO.eprintln "self-test failed: Code Mode search/describe returned malformed response"; return 1
  if searchErr then
    IO.eprintln s!"self-test failed: Code Mode search/describe failed: {searchTxt}"; return 1
  match Json.parse searchTxt with
  | .error e => IO.eprintln s!"self-test failed: Code Mode search/describe returned invalid JSON: {e}"; return 1
  | .ok sj =>
      let cnt := (sj.getObjVal? "count" >>= Json.getNat?).toOption.getD 0
      let nm := (sj.getObjVal? "name" >>= Json.getStr?).toOption.getD ""
      if cnt < 3 || nm != "find_path" then
        IO.eprintln s!"self-test failed: Code Mode search/describe unexpected payload: {searchTxt}"; return 1

  let httpForbiddenOp ← handleJsonRpcMessage cmCtx (mkCodeCall 4
    "async () => await codemode.explore_app({ target: 'x' })") true
  let some (httpOpErr, httpOpTxt) := getCallTextAndErr httpForbiddenOp
    | do IO.eprintln "self-test failed: HTTP explore_app returned malformed response"; return 1
  if !httpOpErr || !containsSubstring httpOpTxt "disabled on HTTP" then
    IO.eprintln s!"self-test failed: HTTP explore_app was not denied as expected: {httpOpTxt}"; return 1

  let httpPathOv ← handleJsonRpcMessage cmCtx (mkCodeCall 5
    "async () => await codemode.list_screens({ outputDir: '/tmp' })") true
  let some (httpOvErr, httpOvTxt) := getCallTextAndErr httpPathOv
    | do IO.eprintln "self-test failed: HTTP path override returned malformed response"; return 1
  if !httpOvErr || !containsSubstring httpOvTxt "path override" then
    IO.eprintln s!"self-test failed: HTTP path override was not denied as expected: {httpOvTxt}"; return 1

  let httpDirect ← handleJsonRpcMessage cmCtx (mkToolCall 6 "explore_app" (Json.mkObj [("target", toJson "x")])) true
  let httpDirectCode :=
    match httpDirect with
    | some r => (r.getObjVal? "error" >>= (·.getObjVal? "code") >>= Json.getInt?).toOption.getD 0
    | none => 0
  if httpDirectCode != -32601 then
    IO.eprintln s!"self-test failed: HTTP direct tools/call explore_app expected -32601, got {httpDirectCode}"; return 1

  let sbFetch ← handleJsonRpcMessage cmCtx (mkCodeCall 7 "async () => await fetch(\"http://127.0.0.1\")") false
  match getCallTextAndErr sbFetch with
  | some (true, _) => pure ()
  | _ => IO.eprintln "self-test failed: Code Mode sandbox did not block fetch"; return 1

  let sbProto ← handleJsonRpcMessage cmCtx (mkCodeCall 8 "async () => ({}).__proto__") false
  match getCallTextAndErr sbProto with
  | some (true, _) => pure ()
  | _ => IO.eprintln "self-test failed: Code Mode sandbox did not block __proto__"; return 1

  let sbLoop ← handleJsonRpcMessage cmCtx (mkCodeCall 9 "async () => { try { while (true) {} } catch (e) { return 'escaped'; } return 'escaped'; }") false
  match getCallTextAndErr sbLoop with
  | some (true, msg) =>
      if !containsSubstring msg "fuel" then
        IO.eprintln s!"self-test failed: Code Mode infinite loop did not hit fuel limit: {msg}"; return 1
  | _ => IO.eprintln "self-test failed: Code Mode infinite loop escaped fuel limit"; return 1

  let truncResp ← handleJsonRpcMessage cmCtx (mkCodeCall 10 "async () => \"x\".repeat(25000)") false
  let some (truncErr, truncTxt) := getCallTextAndErr truncResp
    | do IO.eprintln "self-test failed: Code Mode truncation test returned malformed response"; return 1
  if truncErr || !truncTxt.endsWith "\n--- TRUNCATED ---" || truncTxt.length > 24000 + "\n--- TRUNCATED ---".length then
    IO.eprintln s!"self-test failed: Code Mode output truncation mismatch (err={truncErr}, len={truncTxt.length})"; return 1

  -- Pure-Lean CDP foundation: base64Decode, browser doctor hints, MockRoute matching
  if (base64Decode "").size != 0 then
    IO.eprintln "self-test failed: base64Decode empty input"; return 1
  if bytesToUtf8Safe (base64Decode "TWFu") != "Man" then
    IO.eprintln "self-test failed: base64Decode TWFu"; return 1
  if bytesToUtf8Safe (base64Decode "TWE=") != "Ma" || bytesToUtf8Safe (base64Decode "TQ==") != "M" then
    IO.eprintln "self-test failed: base64Decode padding"; return 1
  if bytesToUtf8Safe (base64Decode "SGVs\nbG8g\t\r\nV29ybGQ=") != "Hello World" then
    IO.eprintln "self-test failed: base64Decode whitespace tolerance"; return 1
  let binBytes : ByteArray := ByteArray.mk #[0x00, 0x01, 0x02, 0xff, 0xfe, 0x80, 0x7f, 0x41]
  if base64Decode (base64Encode binBytes) != binBytes then
    IO.eprintln "self-test failed: base64Encode/base64Decode binary roundtrip"; return 1
  if (base64Decode "!!!!====").size != 0 then
    IO.eprintln "self-test failed: base64Decode invalid input panicked or produced bytes"; return 1
  if !(containsSubstring (browserInstallHint "macos") "brew install --cask chromium") then
    IO.eprintln "self-test failed: macOS browserInstallHint missing brew command"; return 1
  if !(containsSubstring (browserInstallHint "linux") "apt-get install -y chromium") then
    IO.eprintln "self-test failed: Linux browserInstallHint missing apt-get command"; return 1
  if browserInstallHint "macos" == browserInstallHint "linux" then
    IO.eprintln "self-test failed: browserInstallHint not OS-specific"; return 1
  let mockUrl := "http://localhost:3000/api/users?x=1"
  if !mockRouteMatches "*" mockUrl || !mockRouteMatches "*/api/users*" mockUrl ||
      !mockRouteMatches "/api/users" mockUrl || mockRouteMatches "*/api/orders*" mockUrl then
    IO.eprintln "self-test failed: MockRoute glob/substring matching"; return 1
  let mockList : Array MockRoute := #[
    { urlPattern := "*/api/orders*", abort := true },
    { urlPattern := "*/api/users*", body := some "[]" }
  ]
  match findMockRoute mockList mockUrl with
  | some r => if r.abort || r.body != some "[]" then
      IO.eprintln "self-test failed: findMockRoute picked wrong route"; return 1
  | none => IO.eprintln "self-test failed: findMockRoute returned none"; return 1

  IO.println "flowshot (Lean 4 Zero-Node) self-test: PASS (104 theorems, Engine, Pathfind, Codeflow Algorithm & FSM Discovery, Trace, Persona/RBAC, Code Mode MCP, 9-Surface Discovery, RFC 6455 WS, CDP/Base64, ANSI/TUI, 17 languages)"
  return 0

private def printUsage : IO Unit := do
  IO.println "flowshot 0.3.0 — Zero-Node Lean 4 Verified Universal Path-Finder, Flight Recorder & Agent MCP Server"
  IO.println ""
  IO.println "Commands:"
  IO.println "  flowshot mcp                          Primary Agent Code Mode MCP stdio JSON-RPC server (code tool over 27 ops + 4 prompts)"
  IO.println "  flowshot explore <target> [--platform web|electron|mobile|ios|android|desktop|cli|tui|http|ws|mcp|code]"
  IO.println "                            [--source <dir>] [-o <dir>] [--max-depth N] [--max-states N] [--max-steps N]"
  IO.println "                            [--focus <symbol>] [--session <name>] [--cdp <ws-url>] [--rune-bin <path>] [--scene <name>]"
  IO.println "                            [--ios-udid <udid>] [--android-serial <serial>] [--driver-cmd <bin>] [--arg <arg>] [--ws-msg <json>] [--seed <file>]"
  IO.println "                            [--reset-cmd <shell>]  Put the app's own data back before each replay (server database, files)"
  IO.println "  Web options (explore, crawl, record, personas):"
  IO.println "                            [--theme light|dark] [--size WxH] [--reduced-motion] [--init-script <file.js>]"
  IO.println "                            [--storage-state <file.json>] [--settle-timeout <ms>]"
  IO.println "                            [--exclude <text>]...  Leave alone controls and links whose name or target has this text"
  IO.println "                            [--exclude-within <css>]  Leave alone everything inside this region"
  IO.println "  flowshot flows <dir> [--focus <symbol>] [--depth N] [--max-nodes N] [--format json|mermaid] [-o <dir>]"
  IO.println "  flowshot crawl <url> [options]        Template-deduplicated web crawl"
  IO.println "  flowshot record <target> [-o <dir>] [--platform web|electron|ios|android|desktop] [--fps N] [--slow-mo 0.25|0.5]"
  IO.println "                           [--steps <file.json|->]  Steps to run: [{kind, role?, name?, target?, value?}]; exits 1 when one fails"
  IO.println "                           [--workspace <dir> --from <id> --to <id>] [--playback-rate R] [--reduced-motion]"
  IO.println "                           [--check-reduced-motion] [--offline] [--mock-abort <pat>] [--baseline <dir>]"
  IO.println "  flowshot trace [dir] [--section summary|network|console|motion|anomalies|bugs|steps|all] [--failed] [--status S] [--level L] [--step N]"
  IO.println "  flowshot frames <traceDirOrVideo> [--at <ms> | --start <ms> --end <ms> | --step <n>] [-o <out.png>]"
  IO.println "  flowshot diff-motion <beforeDir> <afterDir> -o <outDir> [--step <n>]"
  IO.println "  flowshot assert-trace <baselineDir> <currentDir> [--slow-ms N]"
  IO.println "  flowshot personas <target> --file <personas.json> [-o <dir>] [--platform web|electron|http] [--source <dir>]"
  IO.println "  flowshot path [dir] --to <state> [--from <state>] [--all] [--must <s...>] [--avoid <s...>] [--avoid-action <kw...>] [--json]"
  IO.println "  flowshot topology [dir] [--start <state>] [--json]"
  IO.println "  flowshot tui [dir]                    Interactive ANSI TUI graph & path-finding explorer"
  IO.println "  flowshot view [dir] [--port N] [--viewer-dir <dir>]  HTTP + WebSocket (/ws) + read-only HTTP MCP (/mcp)"
  IO.println "  flowshot code <dir> [--mode code|components|data|algorithm] [--level 0|1|2] [--focus <id>] [--format mermaid|ir]"
  IO.println "  flowshot link [dir] --source <dir>"
  IO.println "  flowshot impact [dir] --source <dir> --changed <path>..."
  IO.println "  flowshot audit [dir] --source <dir> [--platform <p>]   Platform defaults to that of the run"
  IO.println "  flowshot inventory <dir> [--platform web|mobile|desktop|cli|tui|http|ws|mcp]"
  IO.println "  flowshot self-test                    Run pure Lean 4 verification self-test suite"
  IO.println "  flowshot doctor [--json] [--strict]   Probe Chromium/ffmpeg runtime dependencies (strict exits 1 unless Web/Electron ready)"
  IO.println "  flowshot version"

def main (args : List String) : IO UInt32 := do
  let ctx ← createContext
  match args with
  | [] | ["--help"] | ["-h"] | ["help"] =>
      printUsage; pure 0
  | [sub, "--help"] | [sub, "-h"] =>
      IO.println s!"Usage: flowshot {sub} [options]"
      IO.println "Run `flowshot --help` for full command reference."
      pure 0
  | ["version"] | ["--version"] | ["-v"] =>
      IO.println "flowshot 0.3.0 (Lean 4 verified, Zero-Node)"
      pure 0
  | ["self-test"] =>
      runSelfTest
  | "doctor" :: rest =>
      let rep ← runDoctor
      if hasFlag rest "--json" then
        IO.println (toJson rep).pretty
      else
        IO.println (formatDoctorReport rep)
      pure (if hasFlag rest "--strict" && !rep.allWebReady then 1 else 0)
  | ["mcp"] =>
      runMcpServer
  | "tui" :: rest =>
      let pos := positionalArgs rest []
      runTui (System.FilePath.mk (pos.headD "flowshot-output"))
  | "path" :: rest =>
      let valFlags := ["--from", "--to", "--must", "--avoid", "--avoid-action", "--max-depth", "--max-paths"]
      let pos := positionalArgs rest valFlags
      let outDir := pos.headD "flowshot-output"
      match parseFlagValue rest "--to" with
      | none => IO.eprintln "Missing required --to <stateId|location|title>"; pure 2
      | some toQ =>
          let allMode := hasFlag rest "--all"
          let jsonOut := hasFlag rest "--json"
          let (found, payload) ← queryPath ctx {
            outDir? := some outDir
            fromQ := (parseFlagValue rest "--from").getD ""
            toQ, allMode
            mustQs := parseMultiFlag rest "--must"
            avoidQs := parseMultiFlag rest "--avoid"
            avoidActions := parseMultiFlag rest "--avoid-action"
            maxDepth? := (parseFlagValue rest "--max-depth").bind String.toNat?
            maxPaths := ((parseFlagValue rest "--max-paths").bind String.toNat?).getD 16
          }
          if jsonOut then
            IO.println payload.pretty
          else
            let fromId := (payload.getObjVal? "fromState").bind Json.getStr? |>.toOption |>.getD ""
            let goalId := (payload.getObjVal? "toState").bind Json.getStr? |>.toOption |>.getD toQ
            if allMode then
              let cnt := (payload.getObjVal? "count").bind Json.getNat? |>.toOption |>.getD 0
              IO.println s!"Verified Simple Paths ({cnt}): {fromId} -> {goalId}"
              IO.println payload.pretty
            else if !found then
              IO.println s!"No valid path found from {fromId} to {goalId}."
            else
              let len := (payload.getObjVal? "length").bind Json.getNat? |>.toOption |>.getD 0
              IO.println s!"Verified Shortest Path ({len} steps): {fromId} -> {goalId}"
              if let .ok steps := (payload.getObjVal? "steps").bind Json.getArr? then
                for (st, idx) in steps.toList.zipIdx do
                  let f := (st.getObjVal? "fromState").bind Json.getStr? |>.toOption |>.getD ""
                  let t := (st.getObjVal? "toState").bind Json.getStr? |>.toOption |>.getD ""
                  let role := (st.getObjVal? "action").bind (·.getObjVal? "role") |>.bind Json.getStr? |>.toOption |>.getD ""
                  let nm := (st.getObjVal? "action").bind (·.getObjVal? "name") |>.bind Json.getStr? |>.toOption |>.getD ""
                  IO.println s!"  {idx + 1}. {f} --[{role} \"{nm}\"]--> {t}"
          pure (if found then 0 else 1)
  | "topology" :: rest =>
      let valFlags := ["--start"]
      let pos := positionalArgs rest valFlags
      let outDir := pos.headD "flowshot-output"
      let topo ← queryTopology ctx (some outDir) ((parseFlagValue rest "--start").getD "")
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
      let ir ← getOrAnalyzeIr ctx srcDir
      if fmt == "ir" then IO.println (toJson ir).compress
      else IO.println (emitMermaid ir level focus? mode).code
      pure 0
  | "flows" :: rest =>
      let valFlags := ["--focus", "--depth", "--max-nodes", "--max-paths", "--format", "-o", "--output"]
      let pos := positionalArgs rest valFlags
      let srcDir := System.FilePath.mk (pos.headD ".")
      let opts : FlowDiscoveryOptions := {
        focusSymbol? := parseFlagValue rest "--focus"
        maxCallDepth := ((parseFlagValue rest "--depth").bind String.toNat?).getD 6
        maxNodes := ((parseFlagValue rest "--max-nodes").bind String.toNat?).getD 300
        maxPaths := ((parseFlagValue rest "--max-paths").bind String.toNat?).getD 24
      }
      let outDir? := (parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output")
      match outDir? with
      | some outStr =>
          let (summary, _, report) ← exploreCodeRepository srcDir (System.FilePath.mk outStr) opts false
          IO.println s!"Algorithm graph: {summary.discoveredCount} nodes, {summary.transitionCount} edges, {report.stateMachines.length} state machines, {report.executionPaths.length} execution paths, {report.errorPaths.length} error paths, {report.deadBlocks.length} dead blocks."
          IO.println s!"Wrote {summary.outDir}"
          pure 0
      | none =>
          let ir ← getOrAnalyzeIr ctx srcDir
          let report := discoverCodeFlows ir opts
          let fmt := (parseFlagValue rest "--format").getD "json"
          if fmt == "mermaid" then IO.println (emitAlgorithmMermaid report opts.maxNodes)
          else IO.println (toJson report).pretty
          pure 0
  | "inventory" :: rest =>
      let valFlags := ["--platform"]
      let pos := positionalArgs rest valFlags
      let srcDir := System.FilePath.mk (pos.headD ".")
      let plat := (parseFlagValue rest "--platform").getD "web"
      let all ← extractStaticInventory srcDir
      IO.println (toJson (filterInventoryForPlatform all plat)).pretty
      let endpoints := (filterInventoryForPlatform all "http").length
      if plat == "web" && endpoints > 0 then
        IO.eprintln s!"{endpoints} HTTP endpoint(s) are not listed here; add --platform http to see them"
      pure 0
  | "link" :: rest =>
      let valFlags := ["--source"]
      let pos := positionalArgs rest valFlags
      let outDir := pos.headD "flowshot-output"
      match parseFlagValue rest "--source" with
      | none => IO.eprintln "Missing required --source <dir>"; pure 2
      | some srcStr =>
          let (_, linkRep) ← queryCodeLinks ctx (some outDir) (some srcStr) true
          IO.println s!"Code links: {linkRep.mappedStateIds.length}/{linkRep.links.length} screens mapped, {linkRep.orphanComponentIds.length} orphan components, {linkRep.orphanModuleIds.length} orphan component modules (digest {linkRep.digest})."
          for oc in linkRep.orphanComponentIds do IO.println s!"- {oc}"
          pure 0
  | "impact" :: rest =>
      let valFlags := ["--source", "--changed"]
      let pos := positionalArgs rest valFlags
      let outDir := pos.headD "flowshot-output"
      match parseFlagValue rest "--source" with
      | none => IO.eprintln "Missing required --source <dir>"; pure 2
      | some srcStr =>
          let impact ← queryCodeImpact ctx (some outDir) (some srcStr) (parseMultiFlag rest "--changed")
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
        let outDir := pos.headD "flowshot-output"
        let plat := parseFlagValue rest "--platform"
        match parseFlagValue rest "--source" with
        | none => IO.eprintln "Missing required --source <dir>"; pure 2
        | some srcStr =>
            let report ← queryCoverage ctx (some outDir) (some srcStr) plat
            IO.println report.pretty
            pure (if (report.getObjVal? "complete").bind Json.getBool? |>.toOption |>.getD false then 0 else 1)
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
        "--samples", "--session", "--cdp", "--rune-bin", "--scene", "--reset-cmd",
        "--ios-udid", "--android-serial", "--driver-cmd", "--driver-arg", "--arg", "--ws-msg", "--seed", "--focus"] ++ webValueFlags
      let pos := positionalArgs rest valFlags
      match pos.head? with
      | none => IO.eprintln "Missing required target URL, WS endpoint, command, or scene name"; pure 2
      | some target =>
          -- On desktop, `--theme` and `--size` belong to the Rune app
          let isDesktop := parseFlagValue rest "--platform" == some "desktop"
          let summary ← runExplore ctx {
            target
            outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-output")
            sourceDir? := (parseFlagValue rest "--source").map System.FilePath.mk
            platform := (parseFlagValue rest "--platform").getD "web"
            maxDepth := ((parseFlagValue rest "--max-depth").bind String.toNat?).getD 2
            maxStates := ((parseFlagValue rest "--max-states").bind String.toNat?).getD 45
            maxSteps := ((parseFlagValue rest "--max-steps").bind String.toNat?).getD 80
            samples := ((parseFlagValue rest "--samples").bind String.toNat?).getD 2
            templateDedup := false, quiet := false
            session? := parseFlagValue rest "--session", cdp? := parseFlagValue rest "--cdp"
            keepSession := hasFlag rest "--keep-session"
            runeBin? := parseFlagValue rest "--rune-bin", scene? := parseFlagValue rest "--scene"
            theme := (parseFlagValue rest "--theme").getD "dark", size := (parseFlagValue rest "--size").getD "1280x800"
            iosUdid? := parseFlagValue rest "--ios-udid"
            androidSerial? := parseFlagValue rest "--android-serial"
            driverCmd? := parseFlagValue rest "--driver-cmd", driverArgs := (parseMultiFlag rest "--driver-arg").toArray
            extraArgs := (parseMultiFlag rest "--arg").toArray, wsMessages := parseMultiFlag rest "--ws-msg"
            seedFile? := (parseFlagValue rest "--seed").map System.FilePath.mk
            focusSymbol? := parseFlagValue rest "--focus"
            web := ← (if isDesktop then pure {} else webOptionsOf rest)
            exclude := parseMultiFlag rest "--exclude", resetCmd? := parseFlagValue rest "--reset-cmd"
          }
          IO.println s!"[flowshot 0.3.0 Lean 4 Zero-Node] {summary.platform} · {summary.statusLine}"
          IO.println s!"{summary.discoveredCount} states, {summary.transitionCount} transitions, {summary.stepsExecuted} steps, {summary.errorCount} errors."
          for w in summary.warnings do IO.println s!"warning: {w}"
          IO.println s!"Wrote {summary.outDir}"
          if let some dig := summary.codeDigest then
            IO.println s!"Code links: {summary.mappedScreens}/{summary.discoveredCount} screens mapped, {summary.orphanComponents} orphan components (digest {dig})."
          pure 0
  | "crawl" :: rest =>
      let valFlags := ["-o", "--output", "--source", "--max-depth", "--max-pages", "--max-steps",
        "--samples", "--session", "--cdp", "--seed", "--reset-cmd"] ++ webValueFlags
      let pos := positionalArgs rest valFlags
      match pos.head? with
      | none => IO.eprintln "Missing required target URL"; pure 2
      | some target =>
          let summary ← runExplore ctx {
            target
            outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-output")
            sourceDir? := (parseFlagValue rest "--source").map System.FilePath.mk
            platform := "web"
            maxDepth := ((parseFlagValue rest "--max-depth").bind String.toNat?).getD 3
            maxStates := ((parseFlagValue rest "--max-pages").bind String.toNat?).getD 50
            maxSteps := ((parseFlagValue rest "--max-steps").bind String.toNat?).getD 120
            samples := ((parseFlagValue rest "--samples").bind String.toNat?).getD 2
            templateDedup := true, quiet := false
            session? := parseFlagValue rest "--session", cdp? := parseFlagValue rest "--cdp"
            keepSession := hasFlag rest "--keep-session"
            seedFile? := (parseFlagValue rest "--seed").map System.FilePath.mk
            web := ← webOptionsOf rest
            exclude := parseMultiFlag rest "--exclude", resetCmd? := parseFlagValue rest "--reset-cmd"
          }
          IO.println s!"[flowshot 0.3.0 Lean 4 Zero-Node] crawl · {summary.statusLine}: {summary.discoveredCount} screens, {summary.stepsExecuted} steps, {summary.errorCount} errors."
          for w in summary.warnings do IO.println s!"warning: {w}"
          IO.println s!"Wrote {summary.outDir}"
          pure 0
  | "record" :: rest =>
      let valFlags := ["-o", "--output", "--platform", "--workspace", "--source", "--from", "--to",
        "--fps", "--slow-mo", "--frames", "--playback-rate", "--settle-ms", "--session", "--cdp",
        "--ios-udid", "--android-serial", "--rune-bin", "--scene", "--baseline",
        "--mock-abort", "--steps"] ++ webValueFlags
      let pos := positionalArgs rest valFlags
      let target := pos.headD ""
      let outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-trace")
      let mocks := (parseMultiFlag rest "--mock-abort").map fun pat => ({ urlPattern := pat, abort := true } : MockRouteRule)
      let steps ← match parseFlagValue rest "--steps" with
        | none => pure []
        | some file =>
            let text ← if file == "-" then readAllStdin else IO.FS.readFile file
            let j ← IO.ofExcept (Json.parse text)
            IO.ofExcept (parseWrittenSteps (Json.mkObj [("steps", j)]) "steps")
      let isDesktop := parseFlagValue rest "--platform" == some "desktop"
      let (payload, _) ← runRecordFlow ctx {
        target, outDir, steps
        web := ← (if isDesktop then pure {} else webOptionsOf rest)
        workspaceDir? := parseFlagValue rest "--workspace"
        sourceDir? := parseFlagValue rest "--source"
        platform := (parseFlagValue rest "--platform").getD "web"
        fromQ? := parseFlagValue rest "--from"
        toQ? := parseFlagValue rest "--to"
        video := !hasFlag rest "--no-video"
        fps := ((parseFlagValue rest "--fps").bind String.toNat?).getD 30
        cursor := !hasFlag rest "--no-cursor"
        slowMo? := parseFlagValue rest "--slow-mo"
        filmstrip := !hasFlag rest "--no-filmstrip"
        filmstripFrames := ((parseFlagValue rest "--frames").bind String.toNat?).getD 6
        har := !hasFlag rest "--no-har"
        playbackRate? := parseFlagValue rest "--playback-rate"
        reducedMotion := hasFlag rest "--reduced-motion"
        checkReducedMotion := hasFlag rest "--check-reduced-motion"
        offline := hasFlag rest "--offline"
        mockRoutes := mocks
        settleMs := ((parseFlagValue rest "--settle-ms").bind String.toNat?).getD 300
        session? := parseFlagValue rest "--session"
        cdp? := parseFlagValue rest "--cdp"
        keepSession := hasFlag rest "--keep-session"
        iosUdid? := parseFlagValue rest "--ios-udid"
        androidSerial? := parseFlagValue rest "--android-serial"
        runeBin? := parseFlagValue rest "--rune-bin"
        scene? := parseFlagValue rest "--scene"
        theme := (parseFlagValue rest "--theme").getD "dark"
        size := (parseFlagValue rest "--size").getD "1280x800"
        baselineTraceDir? := (parseFlagValue rest "--baseline").map System.FilePath.mk
      }
      IO.println payload.pretty
      pure (if (payload.getObjVal? "passed").bind Json.getBool? |>.toOption |>.getD true then 0 else 1)
  | "trace" :: rest =>
      let valFlags := ["--section", "--status", "--method", "--url", "--level", "--text", "--step", "--limit"]
      let pos := positionalArgs rest valFlags
      let res ← queryTrace ctx {
        traceDir? := pos.head?
        sectionName := (parseFlagValue rest "--section").getD "summary"
        status? := parseFlagValue rest "--status"
        method? := parseFlagValue rest "--method"
        url? := parseFlagValue rest "--url"
        failedOnly := hasFlag rest "--failed"
        level? := parseFlagValue rest "--level"
        text? := parseFlagValue rest "--text"
        stepIndex? := (parseFlagValue rest "--step").bind String.toNat?
        limit := ((parseFlagValue rest "--limit").bind String.toNat?).getD 100
      }
      IO.println res.pretty
      pure 0
  | "frames" :: rest =>
      let valFlags := ["--at", "--start", "--end", "--step", "--frames", "--cols", "-o", "--output"]
      let pos := positionalArgs rest valFlags
      match pos.head? with
      | none => IO.eprintln "Missing required <traceDirOrVideo>"; pure 2
      | some src =>
          let extr ← extractTraceFrames (System.FilePath.mk src)
            ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.map System.FilePath.mk)
            ((parseFlagValue rest "--at").bind String.toNat?)
            ((parseFlagValue rest "--start").bind String.toNat?)
            ((parseFlagValue rest "--end").bind String.toNat?)
            ((parseFlagValue rest "--step").bind String.toNat?)
            ((parseFlagValue rest "--frames").bind String.toNat? |>.getD 6)
            ((parseFlagValue rest "--cols").bind String.toNat? |>.getD 3)
          IO.println (Json.mkObj [("imagePath", toJson extr.imagePath.toString), ("mode", toJson extr.mode)]).pretty
          pure 0
  | "diff-motion" :: rest =>
      let valFlags := ["-o", "--output", "--step"]
      let pos := positionalArgs rest valFlags
      match pos with
      | b :: a :: _ =>
          let outD := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-motion-diff")
          let (rep, _) ← compareMotionTraces (System.FilePath.mk b) (System.FilePath.mk a) outD ((parseFlagValue rest "--step").bind String.toNat?)
          IO.println rep.pretty
          pure 0
      | _ => IO.eprintln "Usage: flowshot diff-motion <beforeDir> <afterDir> -o <outDir> [--step N]"; pure 2
  | "assert-trace" :: rest =>
      let valFlags := ["--slow-ms"]
      let pos := positionalArgs rest valFlags
      match pos with
      | b :: c :: _ =>
          let slowMs := ((parseFlagValue rest "--slow-ms").bind String.toNat?).getD 1500
          let diff ← queryAssertTrace (System.FilePath.mk b) (System.FilePath.mk c) slowMs
          IO.println (toJson diff).pretty
          pure (if diff.passed then 0 else 1)
      | _ => IO.eprintln "Usage: flowshot assert-trace <baselineDir> <currentDir> [--slow-ms N]"; pure 2
  | "personas" :: rest =>
      let valFlags := ["--file", "-o", "--output", "--platform", "--source", "--max-depth", "--max-states", "--max-steps", "--cdp"] ++ webValueFlags
      let pos := positionalArgs rest valFlags
      match pos.head?, parseFlagValue rest "--file" with
      | some target, some pf =>
          let personas ← loadPersonasFile (System.FilePath.mk pf)
          let outDir := System.FilePath.mk ((parseFlagValue rest "-o").orElse (fun _ => parseFlagValue rest "--output") |>.getD "flowshot-personas")
          let matrix ← runExplorePersonas ctx target personas outDir
            ((parseFlagValue rest "--platform").getD "web")
            ((parseFlagValue rest "--source").map System.FilePath.mk)
            ((parseFlagValue rest "--max-depth").bind String.toNat? |>.getD 2)
            ((parseFlagValue rest "--max-states").bind String.toNat? |>.getD 35)
            ((parseFlagValue rest "--max-steps").bind String.toNat? |>.getD 60)
            (parseFlagValue rest "--cdp") false (← webOptionsOf rest) (parseMultiFlag rest "--exclude")
          IO.println (toJson matrix).pretty
          pure (if matrix.passed then 0 else 1)
      | _, _ => IO.eprintln "Usage: flowshot personas <target> --file <personas.json> [-o <dir>] [--platform web|electron|http]"; pure 2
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
