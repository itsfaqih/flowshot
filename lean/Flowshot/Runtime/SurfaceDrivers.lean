import Lean.Data.Json
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Trace
import Flowshot.UrlPattern
import Flowshot.Inventory
import Flowshot.Runtime.Driver
import Flowshot.Runtime.Net
import Flowshot.Runtime.Ansi

namespace Flowshot.Runtime.SurfaceDrivers

open Lean (Json ToJson toJson)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Trace
open Flowshot.UrlPattern
open Flowshot.Inventory
open Flowshot.Runtime.Driver
open Flowshot.Runtime.Net
open Flowshot.Runtime.Ansi

-- Minimal valid 1x1 dark-slate PNG for non-graphical surfaces (CLI, TUI, HTTP, WS, MCP)
-- so `manifest.json` screenshots always load cleanly in the viewer alongside `.txt` captures.
private def placeholderPng : ByteArray :=
  ByteArray.mk #[
    0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A,
    0x00, 0x00, 0x00, 0x0D, 0x49, 0x48, 0x44, 0x52,
    0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01,
    0x08, 0x02, 0x00, 0x00, 0x00, 0x90, 0x77, 0x53,
    0xDE, 0x00, 0x00, 0x00, 0x0C, 0x49, 0x44, 0x41,
    0x54, 0x08, 0xD7, 0x63, 0x18, 0x19, 0x1D, 0x00,
    0x00, 0x00, 0x35, 0x00, 0x1E, 0x49, 0xD5, 0x49,
    0x00, 0x00, 0x00, 0x00, 0x49, 0x45, 0x4E, 0x44,
    0xAE, 0x42, 0x60, 0x82
  ]

private def writeSurfaceCapture (filePath : System.FilePath) (textCapture : String) : IO Unit := do
  IO.FS.writeBinFile filePath placeholderPng
  let txtPath := System.FilePath.mk (filePath.toString ++ ".txt")
  IO.FS.writeFile txtPath textCapture

/-- Project any JSON value into a canonical structural `A11yNode` schema tree
    (field names & primitive value kinds only, ignoring volatile data values). -/
partial def jsonToShapeNode (label : String) (depth : Nat := 0) : Json → A11yNode
  | .null => .node s!"json:{label}:null" none [] []
  | .bool _ => .node s!"json:{label}:bool" none [] []
  | .num _ => .node s!"json:{label}:num" none [] []
  | .str _ => .node s!"json:{label}:str" none [] []
  | .arr elems =>
      if depth >= 6 then .node s!"json:{label}:arr" none [] []
      else
        let children := (elems.toList.take 12).map (jsonToShapeNode "item" (depth + 1))
        .node s!"json:{label}:arr" none [] children
  | .obj kvs =>
      if depth >= 6 then .node s!"json:{label}:obj" none [] []
      else
        let sorted := kvs.toList.mergeSort (fun a b => a.1 ≤ b.1)
        let children := (sorted.take 32).map fun (k, v) => jsonToShapeNode k (depth + 1) v
        .node s!"json:{label}:obj" none [] children

private def splitCommandString (raw : String) : String × Array String :=
  let parts := (raw.trimAscii.toString.splitOn " ").filter (!·.isEmpty)
  match parts with
  | [] => ("", #[])
  | c :: rest => (c, rest.toArray)

-- ============================================================================
-- 1. Native Lean 4 CLI Path-Finding Driver (`--platform cli`)
-- ============================================================================

private def isCliTokenChar (c : Char) : Bool :=
  c.isAlphanum || c == '-' || c == '_' || c == ':'

/-- Parse subcommands and flags from `--help` text (supports clap, cobra, commander,
    yargs, argparse, and custom CLI help layouts). -/
def parseCliHelp (binName helpText : String) : List String × List String :=
  Id.run do
    let mut subcommands : Array String := #[]
    let mut flags : Array String := #[]
    let mut seenSub : Std.HashSet String := {}
    let mut seenFlag : Std.HashSet String := {}
    let mut inCmdSection := false
    let baseName := (binName.splitOn "/").getLastD binName

    for rawLine in helpText.splitOn "\n" do
      let trimmed := rawLine.trimAscii.toString
      let lower := trimmed.toLower
      if trimmed.isEmpty then continue
      if lower.startsWith "commands:" || lower.startsWith "subcommands:" ||
         lower.startsWith "available commands:" || lower == "commands" || lower == "subcommands" then
        inCmdSection := true
        continue
      if lower.startsWith "options:" || lower.startsWith "flags:" || lower.startsWith "arguments:" ||
         lower.startsWith "global flags:" || lower.startsWith "examples:" then
        inCmdSection := false
        continue
      -- Extract `--flag` tokens anywhere
      for tok in trimmed.splitOn " " do
        let clean := tok.trimAscii.toString
        if clean.startsWith "--" && clean.length > 2 then
          let fl := String.ofList ((clean.toList).takeWhile isCliTokenChar)
          if fl.length > 2 && !seenFlag.contains fl then
            seenFlag := seenFlag.insert fl
            flags := flags.push fl
      -- Extract subcommand names inside Commands section or `  <bin> <subcmd> ...` lines
      let indented := rawLine.startsWith "  " || rawLine.startsWith "\t"
      if inCmdSection && indented && !trimmed.startsWith "-" then
        let words := (trimmed.splitOn " ").filter (!·.isEmpty)
        let candidate? :=
          match words with
          | w0 :: w1 :: _ =>
              if w0 == baseName || w0 == "flowshot" then some w1 else some w0
          | [w0] => if w0 == baseName then none else some w0
          | [] => none
        if let some cand := candidate? then
          let clean := String.ofList (cand.toList.takeWhile isCliTokenChar)
          if !clean.isEmpty && !clean.startsWith "-" && clean != "help" &&
             clean.length <= 28 && !seenSub.contains clean then
            seenSub := seenSub.insert clean
            subcommands := subcommands.push clean
    (subcommands.toList, flags.toList)

/-- Create a native Lean 4 CLI path-finding driver (`--platform cli`). -/
def createCliDriver (targetCmd : String) (extraArgs : Array String := #[]) : IO AppDriver := do
  let (cmd, baseArgs) := splitCommandString targetCmd
  let allBase := baseArgs ++ extraArgs
  let curPathRef ← IO.mkRef ([] : List String)
  let lastCaptureRef ← IO.mkRef ""

  let inspectPath (subArgs : List String) : IO DriverSnapshot := do
    let helpArgs := allBase ++ subArgs.toArray ++ #["--help"]
    let out ← IO.Process.output { cmd, args := helpArgs }
    let combined := (out.stdout ++ "\n" ++ out.stderr).trimAscii.toString
    let (subs, flags) := parseCliHelp cmd combined
    let loc :=
      if subArgs.isEmpty then "cli:/"
      else "cli:/" ++ String.intercalate "/" subArgs
    let title :=
      if subArgs.isEmpty then (cmd.splitOn "/").getLastD cmd
      else ((cmd.splitOn "/").getLastD cmd) ++ " " ++ String.intercalate " " subArgs
    let subNodes := subs.map fun s => A11yNode.node ("command:" ++ s) none [] []
    let flagNodes := (flags.take 24).map fun f => A11yNode.node ("flag:" ++ f) none [] []
    let tree : List A11yNode := [
      .node s!"cli_exit:{out.exitCode}" none []
        [ .node "commands" none [] subNodes
        , .node "flags" none [] flagNodes ]
    ]
    let actions := subs.map fun s =>
      { kind := "subcommand", role := "command", name := s, target := "cmd:" ++ s : Action }
    lastCaptureRef.set s!"$ {cmd} {String.intercalate " " helpArgs.toList}\nexit: {out.exitCode}\n\n{combined}"
    pure {
      location := loc
      url := loc
      title
      tree
      actions
      errors := if out.exitCode != 0 && subs.isEmpty && flags.isEmpty then [s!"CLI exited {out.exitCode}"] else []
    }

  pure {
    platform := "cli"
    startTarget := targetCmd
    reset := curPathRef.set []
    snapshot := do
      let p ← curPathRef.get
      inspectPath p
    perform := fun act => do
      let sub := if act.target.startsWith "cmd:" then (act.target.drop 4).toString else act.name
      let p ← curPathRef.get
      curPathRef.set (p ++ [sub])
    screenshot := fun fp => do
      let cap ← lastCaptureRef.get
      writeSurfaceCapture fp cap
    close := pure ()
    runPath := some fun replay act => do
      let toSub := fun (a : Action) =>
        if a.target.startsWith "cmd:" then (a.target.drop 4).toString else a.name
      let next := (replay.map toSub) ++ [toSub act]
      curPathRef.set next
      inspectPath next
  }

-- ============================================================================
-- 2. Native Lean 4 TUI Path-Finding Driver (`--platform tui`, POSIX PTY + ANSI)
-- ============================================================================

private def ptyRunnerScript : String :=
  "import os, pty, select, signal, struct, fcntl, termios, time, sys, json\n" ++
  "cfg = json.loads(sys.stdin.read())\n" ++
  "argv = cfg['argv']\n" ++
  "keys = cfg['keys']\n" ++
  "rows, cols = cfg.get('rows', 24), cfg.get('cols', 80)\n" ++
  "pid, fd = pty.fork()\n" ++
  "if pid == 0:\n" ++
  "  os.environ['TERM'] = 'xterm-256color'\n" ++
  "  os.environ['COLUMNS'] = str(cols)\n" ++
  "  os.environ['LINES'] = str(rows)\n" ++
  "  os.execvp(argv[0], argv)\n" ++
  "try:\n" ++
  "  fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', rows, cols, 0, 0))\n" ++
  "  def drain(timeout=0.18, max_wall=1.2, max_bytes=65536):\n" ++
  "    buf = bytearray()\n" ++
  "    now = time.monotonic()\n" ++
  "    end = now + timeout\n" ++
  "    hard_end = now + max_wall\n" ++
  "    while len(buf) < max_bytes:\n" ++
  "      cur = time.monotonic()\n" ++
  "      rem = min(end, hard_end) - cur\n" ++
  "      if rem <= 0: break\n" ++
  "      r, _, _ = select.select([fd], [], [], min(rem, 0.05))\n" ++
  "      if not r:\n" ++
  "        if buf: break\n" ++
  "        continue\n" ++
  "      try:\n" ++
  "        chunk = os.read(fd, 4096)\n" ++
  "        if not chunk: break\n" ++
  "        buf.extend(chunk)\n" ++
  "        end = min(hard_end, time.monotonic() + 0.06)\n" ++
  "      except OSError:\n" ++
  "        break\n" ++
  "    return bytes(buf)\n" ++
  "  out = bytearray(drain(0.35, 1.5))\n" ++
  "  for k in keys:\n" ++
  "    try:\n" ++
  "      os.write(fd, k.encode('utf-8'))\n" ++
  "    except OSError:\n" ++
  "      break\n" ++
  "    out.extend(drain(0.25, 1.0))\n" ++
  "finally:\n" ++
  "  try: os.close(fd)\n" ++
  "  except OSError: pass\n" ++
  "  try: os.kill(pid, signal.SIGTERM)\n" ++
  "  except OSError: pass\n" ++
  "  reaped = False\n" ++
  "  for _ in range(10):\n" ++
  "    try:\n" ++
  "      wpid, _ = os.waitpid(pid, os.WNOHANG)\n" ++
  "      if wpid == pid:\n" ++
  "        reaped = True\n" ++
  "        break\n" ++
  "    except ChildProcessError:\n" ++
  "      reaped = True\n" ++
  "      break\n" ++
  "    time.sleep(0.02)\n" ++
  "  if not reaped:\n" ++
  "    try: os.kill(pid, signal.SIGKILL)\n" ++
  "    except OSError: pass\n" ++
  "    try: os.waitpid(pid, 0)\n" ++
  "    except OSError: pass\n" ++
  "sys.stdout.write(out.decode('utf-8', errors='replace'))\n"

/-- Create a native Lean 4 TUI path-finding driver (`--platform tui`).
    Replays keystroke paths inside an isolated 80x24 POSIX PTY and parses the
    terminal state with Lean 4's pure VT100/ANSI parser (`Flowshot.Runtime.Ansi`). -/
def createTuiDriver (targetCmd : String) (extraArgs : Array String := #[])
    (rows : Nat := 24) (cols : Nat := 80) : IO AppDriver := do
  let (cmd, baseArgs) := splitCommandString targetCmd
  let argv := (#[cmd] ++ baseArgs ++ extraArgs).toList
  let curKeysRef ← IO.mkRef ([] : List String)
  let lastCaptureRef ← IO.mkRef ""

  let decodeKey (a : Action) : String :=
    if a.target.startsWith "key:" then (a.target.drop 4).toString else a.name

  let runKeys (keys : List String) : IO DriverSnapshot := do
    let payload := Json.mkObj [
      ("argv", toJson argv),
      ("keys", toJson keys),
      ("rows", toJson rows),
      ("cols", toJson cols)
    ]
    let child ← IO.Process.spawn {
      cmd := "python3"
      args := #["-c", ptyRunnerScript]
      stdin := .piped
      stdout := .piped
      stderr := .piped
    }
    child.stdin.putStr payload.compress
    child.stdin.flush
    let (_, child) ← child.takeStdin
    let stdout ← child.stdout.readToEnd
    let stderr ← child.stderr.readToEnd
    let code ← child.wait
    let screen := parseAnsiScreen stdout rows cols
    let (tree, actions) := ansiScreenToTreeAndActions screen
    let textGrid := String.intercalate "\n" screen.lines
    lastCaptureRef.set s!"TUI: {screen.title}\nKeys: {keys.length}\n---\n{textGrid}"
    pure {
      location := "tui:/" ++ (screen.title.replace " " "-").toLower
      url := "tui://" ++ screen.title
      title := screen.title
      tree
      actions
      errors := if code != 0 && stdout.isEmpty then [s!"TUI runner exited {code}: {stderr.trimAscii}"] else []
    }

  pure {
    platform := "tui"
    startTarget := targetCmd
    reset := curKeysRef.set []
    snapshot := do
      let ks ← curKeysRef.get
      runKeys ks
    perform := fun act => do
      let ks ← curKeysRef.get
      curKeysRef.set (ks ++ [decodeKey act])
    screenshot := fun fp => do
      let cap ← lastCaptureRef.get
      writeSurfaceCapture fp cap
    close := pure ()
    runPath := some fun replay act => do
      let next := (replay.map decodeKey) ++ [decodeKey act]
      curKeysRef.set next
      runKeys next
  }

-- ============================================================================
-- 3. Native Lean 4 HTTP/REST API Path-Finding Driver (`--platform http`)
-- ============================================================================

private def originOf (url : String) : String :=
  match parseEndpointUrl url with
  | some ep => s!"{ep.scheme}://{ep.host}:{ep.port}"
  | none => ""

private def joinHttpPath (origin rawPath : String) : Option String :=
  let p := rawPath.trimAscii.toString
  if p.startsWith "http://" || p.startsWith "https://" then
    if originOf p == origin then some p else none
  else if p.startsWith "/" then some (origin ++ p)
  else none

private def isSafeGetDiscoveryPath (raw : String) : Bool :=
  let s := raw.trimAscii.toString
  let lower := s.toLower
  s.startsWith "/" && !s.contains ' ' && !s.contains '\n' &&
  !s.contains ':' && !s.contains '{' && !s.contains '}' && !s.contains '*' &&
  (lower.splitOn "/settle").length == 1 && (lower.splitOn "/delete").length == 1 &&
  (lower.splitOn "/destroy").length == 1 && (lower.splitOn "/logout").length == 1 &&
  (lower.splitOn "/cancel").length == 1 && (lower.splitOn "/dispatch").length == 1

/-- Extract safe GET links from JSON HATEOAS fields (`href`, `url`, `next`, `prev`, `_links`,
    `health`, `mcp`, `status`, `board`, `/api/...` paths) or OpenAPI `paths` objects.
    Skips parameterized templates (`/:id`, `/{id}`) and destructive/mutation paths. -/
private partial def extractJsonLinks (origin : String) (depth : Nat := 0) : Json → List String
  | .str s =>
      if (s.startsWith "/api/" || s.startsWith "/v1/" || s.startsWith "/v2/") && isSafeGetDiscoveryPath s then
        match joinHttpPath origin s with | some u => [u] | none => []
      else []
  | .arr xs =>
      if depth >= 4 then []
      else (xs.toList.take 16).flatMap (extractJsonLinks origin (depth + 1))
  | .obj kvs =>
      if depth >= 4 then []
      else
        kvs.toList.flatMap fun (k, v) =>
          let kl := k.toLower
          if kl == "href" || kl == "url" || kl == "next" || kl == "prev" || kl == "self" ||
             kl == "health" || kl == "status" || kl == "board" || kl == "docs" || kl == "openapi" then
            match v with
            | .str s =>
                if isSafeGetDiscoveryPath s then
                  match joinHttpPath origin s with | some u => [u] | none => []
                else []
            | _ => extractJsonLinks origin (depth + 1) v
          else if kl == "paths" then
            -- OpenAPI 3 / Swagger 2 `paths` object: keys are route templates!
            match v with
            | .obj pathMap =>
                pathMap.toList.filterMap fun (routeKey, methodsObj) =>
                  let hasGet :=
                    match methodsObj.getObjVal? "get" with
                    | .ok _ => true
                    | .error _ => false
                  if hasGet && routeKey.startsWith "/" then
                    let sampleRoute := routeKey.replace "{id}" "1" |>.replace "{slug}" "sample"
                    joinHttpPath origin sampleRoute
                  else none
            | _ => []
          else extractJsonLinks origin (depth + 1) v
  | _ => []

/-- Create a native Lean 4 HTTP/REST API path-finding driver (`--platform http`)
    with optional auth headers (for multi-persona RBAC audits) and passive network trace capture. -/
def createHttpDriver (startUrl : String) (seed? : Option SeedConfig := none)
    (extraRoutes : List String := []) (extraHeaders : List (String × String) := []) : IO AppDriver := do
  let origin := originOf startUrl
  let curUrlRef ← IO.mkRef startUrl
  let lastCaptureRef ← IO.mkRef ""
  let discoveredSpecRoutesRef ← IO.mkRef ([] : List String)
  let t0 ← IO.monoMsNow

  let discoverOpenApi : IO Unit := do
    let mut found : Array String := #[]
    for specPath in ["/openapi.json", "/swagger.json", "/api/openapi.json"] do
      if let some u := joinHttpPath origin specPath then
        try
          let resp ← httpRequest "GET" u extraHeaders
          if resp.status >= 200 && resp.status < 300 then
            if let .ok j := Json.parse resp.body then
              for link in extractJsonLinks origin 0 j do
                if !found.contains link then found := found.push link
        catch _ => pure ()
    discoveredSpecRoutesRef.set found.toList

  let probeUrl (targetUrl : String) : IO DriverSnapshot := do
    let reqStart := (← IO.monoMsNow) - t0
    let resp ← httpRequest "GET" targetUrl extraHeaders
    let reqEnd := (← IO.monoMsNow) - t0
    let dur := if reqEnd >= reqStart then reqEnd - reqStart else 0
    let ctype := (resp.headers.lookup "content-type").getD "application/octet-stream"
    let baseCtype := (ctype.splitOn ";").headD ctype |>.trimAscii.toString
    let statusClass := s!"http_{resp.status}"
    let mut actions : Array Action := #[]
    let mut seen : Std.HashSet String := {}
    let mut bodyNodes : List A11yNode := []
    match Json.parse resp.body with
    | .ok j =>
        bodyNodes := [jsonToShapeNode "body" 0 j]
        for link in extractJsonLinks origin 0 j do
          if link != targetUrl && !seen.contains link then
            seen := seen.insert link
            let pat := locationPatternOf link
            actions := actions.push { kind := "http", role := "GET", name := "GET " ++ pat, target := link }
    | .error _ =>
        bodyNodes := [.node s!"text:{baseCtype}" none [] []]
    -- Include OpenAPI / seed / static route candidates from root
    if targetUrl == startUrl then
      let specRoutes ← discoveredSpecRoutesRef.get
      let seedUrls := (seed?.map (·.extraUrls)).getD []
      for r in specRoutes ++ extraRoutes ++ seedUrls do
        if let some u := joinHttpPath origin r then
          if u != targetUrl && !seen.contains u then
            seen := seen.insert u
            let pat := locationPatternOf u
            actions := actions.push { kind := "http", role := "GET", name := "GET " ++ pat, target := u }
    let loc := "GET " ++ locationPatternOf targetUrl
    let safeBodyPreview := redactSecretFields ((resp.body.take 4000).toString)
    lastCaptureRef.set s!"GET {redactUrl targetUrl}\nHTTP {resp.status} ({baseCtype})\n\n{safeBodyPreview}"
    let netEntry : NetworkEntry := redactNetworkEntry {
      tStartMs := reqStart, tEndMs := reqEnd, durationMs := dur,
      method := "GET", url := targetUrl, status := resp.status,
      resourceType := baseCtype, failed := resp.status >= 400,
      resSize := resp.body.length, reqHeaders := extraHeaders, resHeaders := resp.headers,
      resBody := some ((resp.body.take 2000).toString)
    }
    pure {
      location := loc
      url := targetUrl
      title := loc
      tree := [.node statusClass none [] [.node ("ctype:" ++ baseCtype) none [] bodyNodes]]
      actions := actions.toList
      errors := if resp.status >= 500 then [s!"HTTP {resp.status} at {targetUrl}"] else []
      networkEntries := [netEntry]
      httpStatus := resp.status
    }

  pure {
    platform := "http"
    startTarget := startUrl
    reset := do
      let prev ← discoveredSpecRoutesRef.get
      if prev.isEmpty then discoverOpenApi
      curUrlRef.set startUrl
    snapshot := do
      let u ← curUrlRef.get
      probeUrl u
    perform := fun act => do
      curUrlRef.set act.target
    screenshot := fun fp => do
      let cap ← lastCaptureRef.get
      writeSurfaceCapture fp cap
    close := pure ()
    runPath := some fun _ act => do
      curUrlRef.set act.target
      probeUrl act.target
  }

-- ============================================================================
-- 4. Native Lean 4 WebSocket (RFC 6455) Path-Finding Driver (`--platform ws`)
-- ============================================================================

private def extractWsActionsFromJson (j : Json) : List Action :=
  Id.run do
    let mut out : Array Action := #[]
    for key in ["commands", "methods", "actions", "events", "operations"] do
      if let .ok (.arr items) := j.getObjVal? key then
        for item in items do
          match item with
          | .str opName =>
              let msg := (Json.mkObj [("op", toJson opName)]).compress
              out := out.push { kind := "ws_send", role := "ws", name := opName, target := msg }
          | .obj _ =>
              let opName :=
                ((item.getObjVal? "op").bind Json.getStr?).toOption.orElse
                  (fun _ => ((item.getObjVal? "name").bind Json.getStr?).toOption)
                |>.getD "message"
              out := out.push { kind := "ws_send", role := "ws", name := opName, target := item.compress }
          | _ => pure ()
    out.toList

/-- Create a native Lean 4 RFC 6455 WebSocket path-finding driver (`--platform ws`). -/
def createWsDriver (wsUrl : String) (seedMessages : List String := []) : IO AppDriver := do
  let lastCaptureRef ← IO.mkRef ""
  let defaultProbes : List Action :=
    if seedMessages.isEmpty then
      [ { kind := "ws_send", role := "ws", name := "ping", target := "{\"op\":\"ping\"}" }
      , { kind := "ws_send", role := "ws", name := "states", target := "{\"op\":\"states\"}" }
      , { kind := "ws_send", role := "ws", name := "topology", target := "{\"op\":\"topology\"}" } ]
    else
      seedMessages.zipIdx.map fun (msg, idx) =>
        let nm :=
          match Json.parse msg with
          | .ok j => (j.getObjVal? "op").bind Json.getStr? |>.toOption |>.getD s!"msg_{idx}"
          | .error _ => s!"msg_{idx}"
        { kind := "ws_send", role := "ws", name := nm, target := msg }

  let runWsSequence (seq : List Action) : IO DriverSnapshot := do
    let client ← wsConnect wsUrl
    try
      let mut lastText := ""
      let mut lastOp := "connected"
      if seq.isEmpty then
        -- Send an initial ping/capabilities probe so servers that wait for client frames respond
        wsSendText client "{\"op\":\"ping\"}"
        lastText := (← wsRecvText? client).getD ""
      else
        for act in seq do
          wsSendText client act.target
          lastOp := act.name
          lastText := (← wsRecvText? client).getD ""
      let mut tree : List A11yNode := [.node ("ws:" ++ lastOp) none [] []]
      let mut discoveredActions := defaultProbes
      match Json.parse lastText with
      | .ok j =>
          tree := [.node ("ws:" ++ lastOp) none [] [jsonToShapeNode "frame" 0 j]]
          let dynamic := extractWsActionsFromJson j
          if !dynamic.isEmpty then
            let existing := discoveredActions.map (·.target)
            discoveredActions := discoveredActions ++ dynamic.filter (fun a => !existing.contains a.target)
      | .error _ =>
          tree := [.node ("ws:" ++ lastOp) none [] [.node "ws:text" none [] []]]
      lastCaptureRef.set s!"WS {wsUrl}\nLast op: {lastOp}\n\n{lastText.take 4000}"
      pure {
        location := "ws:/" ++ lastOp
        url := wsUrl
        title := s!"ws:{lastOp}"
        tree
        actions := discoveredActions
      }
    finally
      wsClose client

  let curSeqRef ← IO.mkRef ([] : List Action)
  pure {
    platform := "ws"
    startTarget := wsUrl
    reset := curSeqRef.set []
    snapshot := do
      let s ← curSeqRef.get
      runWsSequence s
    perform := fun act => do
      let s ← curSeqRef.get
      curSeqRef.set (s ++ [act])
    screenshot := fun fp => do
      let cap ← lastCaptureRef.get
      writeSurfaceCapture fp cap
    close := pure ()
    runPath := some fun replay act => do
      let next := replay ++ [act]
      curSeqRef.set next
      runWsSequence next
  }

-- ============================================================================
-- 5. Native Lean 4 MCP Server Path-Finding Driver (`--platform mcp`)
-- ============================================================================

private def synthesizeSampleArgs (schema : Json) : Option Json :=
  let props :=
    match schema.getObjVal? "properties" with
    | .ok (.obj kvs) => kvs.toList
    | _ => []
  let reqKeys : List String :=
    match (schema.getObjVal? "required").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
    | .error _ => []
  -- Only auto-synthesize safe probes when required args have defaults/enums or are empty/simple
  let pairs? : Option (List (String × Json)) :=
    reqKeys.foldlM (fun acc k =>
      match props.lookup k with
      | none => none
      | some prop =>
          match prop.getObjVal? "default" with
          | .ok d => some (acc ++ [(k, d)])
          | .error _ =>
              match (prop.getObjVal? "enum").bind Json.getArr? with
              | .ok arr => if h : arr.size > 0 then some (acc ++ [(k, arr[0])]) else none
              | .error _ =>
                  let typ := (prop.getObjVal? "type").bind Json.getStr? |>.toOption |>.getD "string"
                  if typ == "number" || typ == "integer" then some (acc ++ [(k, toJson (0 : Nat))])
                  else if typ == "boolean" then some (acc ++ [(k, toJson false)])
                  else if typ == "array" then some (acc ++ [(k, Json.arr #[])])
                  else if k == "sourceDir" || k == "dir" then some (acc ++ [(k, toJson ".")])
                  else none
    ) []
  pairs?.map Json.mkObj

/-- Create a native Lean 4 MCP stdio path-finding driver (`--platform mcp`).
    Connects to any local MCP stdio server, runs `initialize` + `tools/list`,
    and explores safe read-only tool calls deterministically. -/
def createMcpDriver (targetCmd : String) (extraArgs : Array String := #[]) : IO AppDriver := do
  let (cmd, baseArgs) := splitCommandString targetCmd
  let allArgs := baseArgs ++ extraArgs
  let lastCaptureRef ← IO.mkRef ""
  let curSeqRef ← IO.mkRef ([] : List Action)

  let runMcpSeq (seq : List Action) : IO DriverSnapshot := do
    let child ← IO.Process.spawn {
      cmd, args := allArgs, stdin := .piped, stdout := .piped, stderr := .piped
    }
    try
      let readLineTimeout := fun (timeoutMs : UInt32) => do
        let p ← IO.Promise.new
        let _ ← IO.asTask do
          try
            let ln ← child.stdout.getLine
            p.resolve (some ln)
          catch _ =>
            p.resolve none
        let _ ← IO.asTask do
          IO.sleep timeoutMs
          p.resolve none
        pure p.result!.get

      let sendRpc := fun (id : Nat) (method : String) (params : Json) => do
        let req := Json.mkObj [
          ("jsonrpc", toJson "2.0"), ("id", toJson id),
          ("method", toJson method), ("params", params)
        ]
        child.stdin.putStrLn req.compress
        child.stdin.flush
        -- Skip any JSON-RPC server notifications until a response matching `id` arrives (bounded)
        let mut attempts : Nat := 0
        let mut matched : Except String Json := .error s!"MCP server timed out waiting for response to {method}"
        while attempts < 32 do
          attempts := attempts + 1
          match ← readLineTimeout 5000 with
          | none =>
              matched := .error s!"MCP server timed out on {method}"
              break
          | some line =>
              if line.isEmpty then
                matched := .error s!"MCP server closed stdout on {method}"
                break
              match Json.parse line.trimAscii.toString with
              | .error e =>
                  matched := .error e
                  break
              | .ok j =>
                  match (j.getObjVal? "id").bind Json.getNat? with
                  | .ok rid =>
                      if rid == id then
                        matched := .ok j
                        break
                  | .error _ =>
                      -- Notification without matching numeric id; continue reading
                      pure ()
        pure matched

      let mut nextId : Nat := 1
      let initRes ← sendRpc nextId "initialize" (Json.mkObj [
        ("protocolVersion", toJson "2024-11-05"),
        ("clientInfo", Json.mkObj [("name", toJson "flowshot-pathfinder"), ("version", toJson "0.3.0")]),
        ("capabilities", Json.mkObj [])
      ])
      nextId := nextId + 1
      let listRes ← sendRpc nextId "tools/list" (Json.mkObj [])
      nextId := nextId + 1

      let mut toolActions : Array Action := #[]
      let mut toolNodes : Array A11yNode := #[]
      if let .ok j := listRes then
        if let .ok tools := (j.getObjVal? "result").bind (·.getObjVal? "tools") |>.bind Json.getArr? then
          for t in tools do
            let tname := (t.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
            if !tname.isEmpty then
              toolNodes := toolNodes.push (.node ("mcp_tool:" ++ tname) none [] [])
              let schema := (t.getObjVal? "inputSchema").toOption.getD (Json.mkObj [])
              if let some sampleArgs := synthesizeSampleArgs schema then
                let callPayload := Json.mkObj [("name", toJson tname), ("arguments", sampleArgs)]
                toolActions := toolActions.push {
                  kind := "mcp_call", role := "tool", name := tname, target := callPayload.compress
                }

      let mut lastLoc := "mcp:/tools"
      let mut lastTitle := "MCP Server"
      let mut lastTree : List A11yNode := [.node "mcp:catalog" none [] toolNodes.toList]
      let mut errs : Array String := #[]
      let mut capture := s!"MCP {targetCmd}\nTools: {toolNodes.size}\n"

      for act in seq do
        match Json.parse act.target with
        | .ok callParams =>
            let callRes ← sendRpc nextId "tools/call" callParams
            nextId := nextId + 1
            lastLoc := "mcp:/tool/" ++ act.name
            lastTitle := "MCP · " ++ act.name
            match callRes with
            | .ok rj =>
                let isErr := ((rj.getObjVal? "result").bind (·.getObjVal? "isError") |>.bind Json.getBool?).toOption.getD false
                if isErr then errs := errs.push s!"MCP tool {act.name} returned isError=true"
                lastTree := [.node ("mcp_result:" ++ act.name) none (if isErr then ["error"] else [])
                  [jsonToShapeNode "result" 0 rj]]
                capture := capture ++ s!"\n--> {act.name}\n{rj.pretty.take 2000}\n"
            | .error e =>
                errs := errs.push s!"MCP error on {act.name}: {e}"
        | .error e =>
            errs := errs.push s!"Invalid MCP action payload: {e}"

      if let .error e := initRes then errs := errs.push s!"MCP initialize failed: {e}"
      lastCaptureRef.set capture
      pure {
        location := lastLoc
        url := "mcp://" ++ cmd
        title := lastTitle
        tree := lastTree
        actions := toolActions.toList
        errors := errs.toList
      }
    finally
      try child.kill catch _ => pure ()
      let _ ← try child.wait catch _ => pure 0
      pure ()

  pure {
    platform := "mcp"
    startTarget := targetCmd
    reset := curSeqRef.set []
    snapshot := do
      let s ← curSeqRef.get
      runMcpSeq s
    perform := fun act => do
      let s ← curSeqRef.get
      curSeqRef.set (s ++ [act])
    screenshot := fun fp => do
      let cap ← lastCaptureRef.get
      writeSurfaceCapture fp cap
    close := pure ()
    runPath := some fun replay act => do
      let next := replay ++ [act]
      curSeqRef.set next
      runMcpSeq next
  }

end Flowshot.Runtime.SurfaceDrivers
