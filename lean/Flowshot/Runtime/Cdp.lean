import Lean.Data.Json
import Std.Data.HashMap
import Std.Sync.Mutex
import Flowshot.Trace
import Flowshot.Runtime.Net
import Flowshot.Runtime.Media

namespace Flowshot.Runtime.Cdp

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Runtime.Net
open Flowshot.Trace

-- ============================================================================
-- 1. Browser / System Dependency Discovery & Doctor
-- ============================================================================

inductive BrowserKind where
  | chrome
  | canary
  | chromium
  | brave
  | edge
  | arc
  | custom
  deriving Repr, BEq, DecidableEq, Inhabited

structure BrowserBinary where
  kind : BrowserKind
  path : System.FilePath
  source : String
  deriving Repr, BEq, Inhabited

structure DependencyStatus where
  name : String
  requiredFor : String
  status : String
  path? : Option String := none
  installHint : String
  deriving Repr, BEq, Inhabited

instance : ToJson DependencyStatus where
  toJson d := Json.mkObj [
    ("name", toJson d.name),
    ("requiredFor", toJson d.requiredFor),
    ("status", toJson d.status),
    ("path", match d.path? with | some p => toJson p | none => Json.null),
    ("installHint", toJson d.installHint)
  ]

structure DoctorReport where
  os : String
  browser : DependencyStatus
  ffmpeg : DependencyStatus
  allWebReady : Bool
  allMediaReady : Bool
  deriving Repr, BEq, Inhabited

instance : ToJson DoctorReport where
  toJson r := Json.mkObj [
    ("os", toJson r.os),
    ("browser", toJson r.browser),
    ("ffmpeg", toJson r.ffmpeg),
    ("allWebReady", toJson r.allWebReady),
    ("allMediaReady", toJson r.allMediaReady)
  ]

/-- Current host OS identifier (`macos`, `linux`, `windows`, or `unknown`). -/
def currentOs : String :=
  if System.Platform.isOSX then "macos"
  else if System.Platform.isLinux then "linux"
  else if System.Platform.isWindows then "windows"
  else "unknown"

/-- Pure OS-specific browser installation hint. -/
def browserInstallHint (os : String) : String :=
  let l := os.toLower
  if l == "macos" || l == "darwin" || l == "osx" then
    "Install a Chromium-based browser: `brew install --cask chromium` (or `brew install --cask google-chrome`), or set FLOWSHOT_CHROME_BIN=/path/to/chrome. You can also attach to an existing browser with `--cdp <ws-url>`."
  else if l == "linux" || l == "debian" || l == "ubuntu" then
    "Install a Chromium-based browser: `sudo apt-get update && sudo apt-get install -y chromium` (Debian/Ubuntu) or your distro's chromium package, or set FLOWSHOT_CHROME_BIN=/path/to/chrome. You can also attach to an existing browser with `--cdp <ws-url>`."
  else
    "Install a Chromium-based browser (Chrome, Chromium, Brave, Edge, or Arc), or set FLOWSHOT_CHROME_BIN=/path/to/chrome. You can also attach to an existing browser with `--cdp <ws-url>`."

theorem browserInstallHint_deterministic (os : String) :
    browserInstallHint os = browserInstallHint os := rfl

/-- Pure OS-specific ffmpeg installation hint. -/
def ffmpegInstallHint (os : String) : String :=
  let l := os.toLower
  if l == "macos" || l == "darwin" || l == "osx" then
    "Install ffmpeg for video clips and slow-mo export: `brew install ffmpeg` (filmstrip contact sheets still work via the pure-CDP canvas fallback)."
  else if l == "linux" || l == "debian" || l == "ubuntu" then
    "Install ffmpeg for video clips and slow-mo export: `sudo apt-get update && sudo apt-get install -y ffmpeg` (filmstrip contact sheets still work via the pure-CDP canvas fallback)."
  else
    "Install ffmpeg for video clips and slow-mo export (filmstrip contact sheets still work via the pure-CDP canvas fallback)."

private def isExistingFile (p : System.FilePath) : IO Bool := do
  try
    if ← p.pathExists then pure (!(← p.isDir)) else pure false
  catch _ => pure false

private def kindOfPath (s : String) : BrowserKind :=
  let l := s.toLower
  if l.contains "canary" then .canary
  else if l.contains "brave" then .brave
  else if l.contains "edge" then .edge
  else if l.contains "arc.app" || l.contains "/arc" then .arc
  else if l.contains "chromium" then .chromium
  else if l.contains "chrome" then .chrome
  else .custom

private def envBinary (varName : String) : IO (Option BrowserBinary) := do
  match ← IO.getEnv varName with
  | none => pure none
  | some v =>
      let t := v.trimAscii.toString
      if t.isEmpty then pure none
      else
        let p := System.FilePath.mk t
        if ← isExistingFile p then
          pure (some { kind := kindOfPath t, path := p, source := s!"env:{varName}" })
        else pure none

private def findInPath (names : List String) : IO (Option (String × System.FilePath)) := do
  let pathEnv := (← IO.getEnv "PATH").getD ""
  let dirs := (pathEnv.splitOn ":").filter (fun d => !d.isEmpty)
  for dir in dirs do
    for name in names do
      let p := System.FilePath.mk dir / name
      if ← isExistingFile p then
        return some (name, p)
  pure none

private def macAppCandidates : IO (List (BrowserKind × System.FilePath)) := do
  if !System.Platform.isOSX then return []
  let home := (← IO.getEnv "HOME").getD ""
  let roots := ["/Applications"] ++ (if home.isEmpty then [] else [home ++ "/Applications"])
  let rels : List (BrowserKind × String) := [
    (.chrome, "Google Chrome.app/Contents/MacOS/Google Chrome"),
    (.canary, "Google Chrome Canary.app/Contents/MacOS/Google Chrome Canary"),
    (.chromium, "Chromium.app/Contents/MacOS/Chromium"),
    (.brave, "Brave Browser.app/Contents/MacOS/Brave Browser"),
    (.edge, "Microsoft Edge.app/Contents/MacOS/Microsoft Edge"),
    (.arc, "Arc.app/Contents/MacOS/Arc")
  ]
  pure (roots.flatMap fun root =>
    rels.map fun (k, rel) => (k, System.FilePath.mk s!"{root}/{rel}"))

private def playwrightCacheRoots : IO (List System.FilePath) := do
  let mut roots : List System.FilePath := []
  match ← IO.getEnv "PLAYWRIGHT_BROWSERS_PATH" with
  | some p =>
      if !p.trimAscii.toString.isEmpty then
        roots := System.FilePath.mk p.trimAscii.toString :: roots
  | none => pure ()
  match ← IO.getEnv "HOME" with
  | some h =>
      if System.Platform.isOSX then
        roots := roots ++ [System.FilePath.mk h / "Library" / "Caches" / "ms-playwright"]
      else if System.Platform.isLinux then
        roots := roots ++ [System.FilePath.mk h / ".cache" / "ms-playwright"]
  | none => pure ()
  pure roots

private partial def scanForChromeBinary (dir : System.FilePath) (depth : Nat) : IO (Option System.FilePath) := do
  if depth == 0 then return none
  let entries? ← try some <$> dir.readDir catch _ => pure none
  match entries? with
  | none => pure none
  | some entries =>
      for ent in entries do
        let name := ent.fileName
        if name == "chrome" || name == "Chromium" || name == "Google Chrome for Testing" then
          if ← isExistingFile ent.path then
            return some ent.path
      for ent in entries do
        if ← ent.path.isDir then
          let nm := ent.fileName
          if nm.startsWith "chrom" || nm.contains "Chromium" || nm.contains "Google Chrome" ||
              nm.endsWith ".app" || nm == "Contents" || nm == "MacOS" then
            let found? ← scanForChromeBinary ent.path (depth - 1)
            if let some p := found? then return some p
      pure none

/-- Locate a usable Chromium-based browser binary without spawning a shell:
    env overrides, macOS `.app` bundles, `PATH`, then Playwright's Chromium cache. -/
def detectBrowserBinary : IO (Option BrowserBinary) := do
  -- 1. Explicit env overrides
  for varName in ["FLOWSHOT_CHROME_BIN", "CHROME_PATH"] do
    if let some b ← envBinary varName then return some b
  -- 2. macOS application bundles
  if System.Platform.isOSX then
    for (kind, path) in (← macAppCandidates) do
      if ← isExistingFile path then
        return some { kind, path, source := "macos-app" }
  -- 3. PATH executables (manual directory lookup, no `which` shell)
  let pathNames := [
    "google-chrome", "google-chrome-stable", "chromium", "chromium-browser",
    "brave-browser", "microsoft-edge", "microsoft-edge-stable"
  ]
  if let some (name, path) ← findInPath pathNames then
    return some { kind := kindOfPath name, path, source := "path" }
  -- 4. Playwright Chromium cache (CI environments)
  for root in (← playwrightCacheRoots) do
    if ← root.pathExists then
      let found? ← scanForChromeBinary root 6
      if let some p := found? then
        return some { kind := .chromium, path := p, source := "playwright-cache" }
  pure none

private def findFfmpegPath : IO (Option System.FilePath) := do
  match ← findInPath ["ffmpeg"] with
  | some (_, p) => pure (some p)
  | none => pure none

/-- Probe all external runtime dependencies (Chromium browser + ffmpeg). -/
def runDoctor : IO DoctorReport := do
  let os := currentOs
  let browser? ← detectBrowserBinary
  let browserStatus : DependencyStatus :=
    match browser? with
    | some b => {
        name := "chromium-browser",
        requiredFor := "Web & Electron apps (native CDP browser automation)",
        status := "ok",
        path? := some b.path.toString,
        installHint := ""
      }
    | none => {
        name := "chromium-browser",
        requiredFor := "Web & Electron apps (native CDP browser automation)",
        status := "missing",
        path? := none,
        installHint := browserInstallHint os
      }
  let ffmpegPath? ← findFfmpegPath
  let ffmpegRunnable ← try Flowshot.Runtime.Media.checkFfmpeg catch _ => pure false
  let ffmpegReady := ffmpegRunnable && ffmpegPath?.isSome
  let ffmpegStatus : DependencyStatus :=
    if ffmpegReady then {
      name := "ffmpeg",
      requiredFor := "Flight Recorder video clips, slow-mo export, and ffmpeg filmstrip",
      status := "ok",
      path? := ffmpegPath?.map (fun p => p.toString),
      installHint := ""
    } else {
      name := "ffmpeg",
      requiredFor := "Flight Recorder video clips, slow-mo export, and ffmpeg filmstrip",
      status := "missing",
      path? := none,
      installHint := ffmpegInstallHint os
    }
  let browserOk := browser?.isSome
  pure {
    os,
    browser := browserStatus,
    ffmpeg := ffmpegStatus,
    allWebReady := browserOk,
    allMediaReady := browserOk && ffmpegReady
  }

def formatDoctorReport (r : DoctorReport) : String :=
  let statusLine (d : DependencyStatus) : String :=
    let pathInfo := match d.path? with | some p => s!" ({p})" | none => ""
    let hintInfo := if d.status == "ok" || d.installHint.isEmpty then "" else s!"\n      fix: {d.installHint}"
    s!"  [{(if d.status == "ok" then "OK" else "MISSING")}] {d.name}{pathInfo} — {d.requiredFor}{hintInfo}"
  String.intercalate "\n" [
    s!"flowshot doctor (os: {r.os})",
    "  Zero external dependencies: core CLI, MCP server, static Codeflow analysis, and the CLI/TUI/HTTP/WS/MCP drivers need nothing beyond the flowshot binary.",
    statusLine r.browser,
    statusLine r.ffmpeg,
    s!"  Web/Electron ready: {if r.allWebReady then "yes" else "no"}",
    s!"  Media ready: {if r.allMediaReady then "yes" else "no (filmstrip falls back to pure-CDP canvas)"}",
    "  Chromium above is needed only for Web/Electron exploration; ffmpeg is optional (MP4 video, slow-mo, step clips)."
  ]

/-- Actionable error raised when no Chromium browser binary can be found. -/
def missingBrowserError : IO String := do
  let os := currentOs
  pure s!"No Chromium-based browser binary was found.\n\nflowshot is zero-dependency and drives Web/Electron apps directly over the Chrome DevTools Protocol (CDP), which requires a Chromium browser binary (Chrome, Chromium, Brave, Edge, or Arc).\n\nDetected OS: {os}\n{browserInstallHint os}\n\nYou can also point flowshot at a specific binary with FLOWSHOT_CHROME_BIN or CHROME_PATH, or attach to a running browser with --cdp <ws-url>."

-- ============================================================================
-- 2. Pure Mock Route Matching
-- ============================================================================

structure MockRoute where
  urlPattern : String
  abort : Bool := false
  body : Option String := none
  deriving Repr, BEq, Inhabited

private partial def globMatchChars (pat text : List Char) : Bool :=
  match pat with
  | [] => text.isEmpty
  | '*' :: pr =>
      globMatchChars pr text ||
      (match text with
       | [] => false
       | _ :: tr => globMatchChars ('*' :: pr) tr)
  | '?' :: pr =>
      match text with
      | [] => false
      | _ :: tr => globMatchChars pr tr
  | c :: pr =>
      match text with
      | [] => false
      | t :: tr => c == t && globMatchChars pr tr

/-- Match a request URL against a mock route pattern (`*` glob or plain substring). -/
def mockRouteMatches (pattern url : String) : Bool :=
  if pattern == "*" then true
  else if pattern.contains '*' then globMatchChars pattern.toList url.toList
  else if pattern.isEmpty then false
  else url.contains pattern

/-- First matching mock route for `url`, if any. -/
def findMockRoute (routes : Array MockRoute) (url : String) : Option MockRoute :=
  routes.find? (fun r => mockRouteMatches r.urlPattern url)

-- ============================================================================
-- 3. Persistent Native CDP WebSocket Client
-- ============================================================================

structure ScreencastFrame where
  tMs : Nat
  path : System.FilePath
  deriving Repr, BEq, Inhabited

structure NetworkRecord where
  requestId : String
  tStartMs : Nat := 0
  tEndMs : Nat := 0
  method : String := "GET"
  url : String := ""
  resourceType : String := "fetch"
  reqHeaders : List (String × String) := []
  reqBody : Option String := none
  status : Nat := 0
  resHeaders : List (String × String) := []
  resSize : Nat := 0
  failed : Bool := false
  errorText : String := ""
  finished : Bool := false
  /-- The document that sent it. Empty for a worker's script, whose end only the worker is told, and
      for a WebSocket, which tells its own end. -/
  loaderId : String := ""
  /-- What a WebSocket sent (`>> `) and what a socket or an event stream received (`<< `). -/
  frames : Array String := #[]
  /-- It was handed out by `drainNetwork` and stays only because it is still open. -/
  drained : Bool := false
  deriving Repr, BEq, Inhabited

private abbrev ChromeStdioCfg : IO.Process.StdioConfig :=
  { stdin := .null, stdout := .null, stderr := .piped }

structure CdpSession where
  ws : WsClient
  wsUrl : String
  sendMutex : Std.Mutex Unit
  nextId : IO.Ref Nat
  pending : IO.Ref (Std.HashMap Nat (IO.Promise (Except String Json)))
  closed : IO.Ref Bool
  consoleBuf : IO.Ref (Array ConsoleEntry)
  networkMap : IO.Ref (Std.HashMap String NetworkRecord)
  networkOrder : IO.Ref (Array String)
  mockRoutes : IO.Ref (Array MockRoute)
  screencastDir : IO.Ref (Option System.FilePath)
  screencastFrames : IO.Ref (Array ScreencastFrame)
  screencastStartMonoMs : IO.Ref Nat
  screencastSeq : IO.Ref Nat
  startMonoMs : Nat
  chromeChild? : Option (IO.Process.Child ChromeStdioCfg)
  ephemeralProfileDir? : Option System.FilePath
  ownsBrowser : Bool

-- ---------------------------------------------------------------------------
-- JSON helpers
-- ---------------------------------------------------------------------------

private def jField (j : Json) (k : String) : Option Json :=
  (j.getObjVal? k).toOption

private def jStr (j : Json) (k : String) (defVal : String := "") : String :=
  match jField j k with
  | some (.str s) => s
  | _ => defVal

private def jBool (j : Json) (k : String) (defVal : Bool := false) : Bool :=
  match jField j k with
  | some (.bool b) => b
  | _ => defVal

private def jsonNat? (j : Json) : Option Nat :=
  match j with
  | .num n =>
      if n.mantissa < 0 then none
      else
        let m := n.mantissa.natAbs
        if n.exponent == 0 then some m else some (m / (10 ^ n.exponent))
  | _ => none

private def jNat (j : Json) (k : String) (defVal : Nat := 0) : Nat :=
  match jField j k with
  | some v => (jsonNat? v).getD defVal
  | none => defVal

private def jArr (j : Json) (k : String) : Array Json :=
  match jField j k with
  | some (.arr a) => a
  | _ => #[]

private def jsonDisplayString (j : Json) : String :=
  match j with
  | .str s => s
  | .num n => toString n
  | .bool b => if b then "true" else "false"
  | .null => "null"
  | _ => j.compress

private def argToString (a : Json) : String :=
  match jField a "value" with
  | some v => jsonDisplayString v
  | none =>
      match jField a "description" with
      | some (.str d) => d
      | _ => a.compress

private def headersFromJson (j : Json) : List (String × String) :=
  match j.getObj? with
  | .ok tm => tm.toList.filterMap fun (k, v) =>
      match v.getStr? with
      | .ok s => some (k, s)
      | .error _ => none
  | .error _ => []

private def stackFromJson (j : Json) : String × String × Nat :=
  Id.run do
    let frames := jArr j "callFrames"
    let mut lines : Array String := #[]
    let mut url := ""
    let mut line := 0
    for (fr, i) in frames.toList.zipIdx do
      let fn := jStr fr "functionName" ""
      let u := jStr fr "url" ""
      let ln := jNat fr "lineNumber" 0
      let col := jNat fr "columnNumber" 0
      if i == 0 then
        url := u
        line := ln
      let label := if fn.isEmpty then "<anonymous>" else fn
      lines := lines.push s!"  at {label} ({u}:{ln}:{col})"
    (String.intercalate "\n" lines.toList, url, line)

-- ---------------------------------------------------------------------------
-- Low-level transport
-- ---------------------------------------------------------------------------

private def sendFrame (s : CdpSession) (opcode : UInt8) (payload : ByteArray) : IO Unit := do
  s.sendMutex.atomically do
    wsSendFrame s.ws opcode payload

private def sendJson (s : CdpSession) (j : Json) : IO Unit :=
  sendFrame s 0x1 j.compress.toUTF8

private def relMs (s : CdpSession) : IO Nat := do
  let now ← IO.monoMsNow
  pure (if now >= s.startMonoMs then now - s.startMonoMs else 0)

private def nextRequestId (s : CdpSession) : IO Nat :=
  s.nextId.modifyGet fun n => (n, n + 1)

private def resolvePending (s : CdpSession) (id : Nat) (res : Except String Json) : IO Unit := do
  let p? ← s.pending.modifyGet fun m =>
    match m.get? id with
    | some p => (some p, m.erase id)
    | none => (none, m)
  match p? with
  | some p => p.resolve res
  | none => pure ()

private def resolveAllPendingClosed (s : CdpSession) : IO Unit := do
  let pend ← s.pending.modifyGet fun m => (m, {})
  for (_, p) in pend.toList do
    p.resolve (.error "CDP connection closed")

private def sendCommandNoWait (s : CdpSession) (method : String) (params : Json := Json.mkObj []) : IO Unit := do
  let id ← nextRequestId s
  let req := Json.mkObj [("id", toJson id), ("method", toJson method), ("params", params)]
  sendJson s req

private def fireAndForget (s : CdpSession) (method : String) (params : Json := Json.mkObj []) : IO Unit := do
  let _ ← IO.asTask do
    try
      sendCommandNoWait s method params
    catch _ => pure ()

-- ---------------------------------------------------------------------------
-- CDP event handling (runs on the single dedicated reader task)
-- ---------------------------------------------------------------------------

private def updateNetworkRecord (s : CdpSession) (rid : String) (f : NetworkRecord → NetworkRecord) : IO Unit := do
  s.networkMap.modify fun m =>
    match m.get? rid with
    | some nrec => m.insert rid (f nrec)
    | none => m

private def addNetworkRecord (s : CdpSession) (nrec : NetworkRecord) : IO Unit := do
  let known := (← s.networkMap.get).contains nrec.requestId
  if !known then
    s.networkOrder.modify (·.push nrec.requestId)
  s.networkMap.modify (·.insert nrec.requestId nrec)

private def pushConsole (s : CdpSession) (entry : ConsoleEntry) : IO Unit :=
  s.consoleBuf.modify (·.push entry)

private def padZeros (n width : Nat) : String :=
  let s := toString n
  if s.length >= width then s
  else String.ofList (List.replicate (width - s.length) '0') ++ s

private def handleConsoleApiCalled (s : CdpSession) (params : Json) : IO Unit := do
  let rawType := jStr params "type" "log"
  let level :=
    if rawType == "warning" then "warn"
    else if rawType == "error" || rawType == "assert" then "error"
    else if rawType == "debug" || rawType == "trace" then "debug"
    else if rawType == "info" then "info" else "log"
  let args := jArr params "args"
  let text := String.intercalate " " (args.toList.map argToString)
  let st := (jField params "stackTrace").getD Json.null
  let (stack, url, line) := stackFromJson st
  let nowMs ← relMs s
  pushConsole s { tMs := nowMs, level, text, sourceUrl := url, line, stack }

private def handleExceptionThrown (s : CdpSession) (params : Json) : IO Unit := do
  let ex := (jField params "exceptionDetails").getD Json.null
  let exObj := (jField ex "exception").getD Json.null
  let text :=
    match jField exObj "description" with
    | some (.str d) => d
    | _ => jStr ex "text" "Uncaught exception"
  let st :=
    match jField exObj "stackTrace" with
    | some st => st
    | none => (jField ex "stackTrace").getD Json.null
  let (stack, url, line) := stackFromJson st
  let url := if url.isEmpty then jStr ex "url" "" else url
  let line := if line == 0 then jNat ex "lineNumber" 0 else line
  let nowMs ← relMs s
  pushConsole s { tMs := nowMs, level := "pageerror", text, sourceUrl := url, line, stack }

private def handleLogEntryAdded (s : CdpSession) (params : Json) : IO Unit := do
  let entry := (jField params "entry").getD Json.null
  let rawLevel := jStr entry "level" "info"
  let level :=
    if rawLevel == "warning" then "warn"
    else if rawLevel == "verbose" then "debug"
    else rawLevel
  let text := jStr entry "text" ""
  if text.isEmpty then return ()
  let url := jStr entry "url" ""
  let line := jNat entry "lineNumber" 0
  let nowMs ← relMs s
  pushConsole s { tMs := nowMs, level, text, sourceUrl := url, line }

private def handleRequestWillBeSent (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let req := (jField params "request").getD Json.null
  let nowMs ← relMs s
  let rtypeRaw := jStr params "type" ""
  let rtype := if rtypeRaw.isEmpty then "fetch" else rtypeRaw.toLower
  let headers := headersFromJson ((jField req "headers").getD Json.null)
  let postData? :=
    match jField req "postData" with
    | some (.str d) => some d
    | _ => none
  let nrec : NetworkRecord := {
    requestId := rid,
    tStartMs := nowMs,
    method := jStr req "method" "GET",
    url := jStr req "url" "",
    resourceType := rtype,
    reqHeaders := headers,
    reqBody := postData?,
    loaderId := jStr params "loaderId" ""
  }
  addNetworkRecord s nrec

private def handleWebSocketCreated (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let nowMs ← relMs s
  addNetworkRecord s {
    requestId := rid, tStartMs := nowMs, tEndMs := nowMs, method := "WS"
    url := jStr params "url" "", resourceType := "websocket", status := 101 }

private def addFrame (s : CdpSession) (params : Json) (mark data : String) : IO Unit := do
  let frame := mark ++ (data.take 200).toString
  updateNetworkRecord s (jStr params "requestId" "") fun nrec => { nrec with frames := nrec.frames.push frame }

private def socketPayload (params : Json) : String :=
  jStr ((jField params "response").getD Json.null) "payloadData" ""

/-- The browser shows another document: what the one before it left open will not be answered. -/
private def handleFrameNavigated (s : CdpSession) (params : Json) : IO Unit := do
  let frame := (jField params "frame").getD Json.null
  if (jStr frame "parentId" "").isEmpty then
    let loader := jStr frame "loaderId" ""
    s.networkMap.modify fun m => m.map fun _ nrec =>
      if nrec.resourceType == "websocket" || nrec.loaderId == loader then nrec else { nrec with finished := true }

private def handleResponseReceived (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let resp := (jField params "response").getD Json.null
  let nowMs ← relMs s
  let rtypeRaw := jStr params "type" ""
  updateNetworkRecord s rid fun nrec => {
    nrec with
    status := jNat resp "status" nrec.status,
    resHeaders := headersFromJson ((jField resp "headers").getD Json.null),
    tEndMs := nowMs,
    resourceType := if rtypeRaw.isEmpty then nrec.resourceType else rtypeRaw.toLower
  }

private def handleLoadingFinished (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let size := jNat params "encodedDataLength" 0
  let nowMs ← relMs s
  updateNetworkRecord s rid fun nrec => {
    nrec with
    resSize := if size > 0 then size else nrec.resSize,
    tEndMs := nowMs,
    finished := true
  }

private def handleLoadingFailed (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let errTxt := jStr params "errorText" "failed"
  let nowMs ← relMs s
  updateNetworkRecord s rid fun nrec => {
    nrec with
    failed := true,
    errorText := errTxt,
    tEndMs := nowMs,
    finished := true
  }

private def handleScreencastFrame (s : CdpSession) (params : Json) : IO Unit := do
  -- Acknowledge immediately off the reader thread so frame delivery never stalls.
  let sessionIdJson := (jField params "sessionId").getD (Json.num 0)
  fireAndForget s "Page.screencastFrameAck" (Json.mkObj [("sessionId", sessionIdJson)])
  let data := jStr params "data" ""
  if data.isEmpty then return ()
  let dir? ← s.screencastDir.get
  match dir? with
  | none => pure ()
  | some dir =>
      let bytes := base64Decode data
      if bytes.isEmpty then return ()
      let seq ← s.screencastSeq.modifyGet fun n => (n, n + 1)
      let path := dir / s!"frame-{padZeros seq 6}.jpg"
      try
        IO.FS.writeBinFile path bytes
        let start ← s.screencastStartMonoMs.get
        let now ← IO.monoMsNow
        let tMs := if start > 0 && now >= start then now - start else 0
        s.screencastFrames.modify (·.push { tMs, path })
      catch _ => pure ()

/-- Path of the empty same-origin page flowshot serves itself (through `Fetch` interception), so
    cookies and storage can be captured and restored while no application code is running. -/
def blankPagePath : String := "/__flowshot_blank__"

private def fulfillText (s : CdpSession) (rid contentType body : String) : IO Unit :=
  fireAndForget s "Fetch.fulfillRequest" (Json.mkObj [
    ("requestId", toJson rid),
    ("responseCode", toJson (200 : Nat)),
    ("responseHeaders", Json.arr #[Json.mkObj [
      ("name", toJson "content-type"), ("value", toJson contentType)
    ]]),
    ("body", toJson (base64Encode body.toUTF8))
  ])

private def handleFetchRequestPaused (s : CdpSession) (params : Json) : IO Unit := do
  let rid := jStr params "requestId" ""
  if rid.isEmpty then return ()
  let req := (jField params "request").getD Json.null
  let url := jStr req "url" ""
  if url.endsWith blankPagePath then
    return ← fulfillText s rid "text/html" "<!doctype html><title>flowshot</title>"
  let routes ← s.mockRoutes.get
  match findMockRoute routes url with
  | none =>
      fireAndForget s "Fetch.continueRequest" (Json.mkObj [("requestId", toJson rid)])
  | some route =>
      if route.abort then
        fireAndForget s "Fetch.failRequest" (Json.mkObj [
          ("requestId", toJson rid), ("errorReason", toJson "Failed")
        ])
      else
        match route.body with
        | some body => fulfillText s rid "application/json" body
        | none =>
            fireAndForget s "Fetch.continueRequest" (Json.mkObj [("requestId", toJson rid)])

private def handleCdpEvent (s : CdpSession) (method : String) (params : Json) : IO Unit := do
  match method with
  | "Runtime.consoleAPICalled" => handleConsoleApiCalled s params
  | "Runtime.exceptionThrown" => handleExceptionThrown s params
  | "Log.entryAdded" => handleLogEntryAdded s params
  | "Network.requestWillBeSent" => handleRequestWillBeSent s params
  | "Network.responseReceived" => handleResponseReceived s params
  | "Network.loadingFinished" => handleLoadingFinished s params
  | "Network.loadingFailed" => handleLoadingFailed s params
  | "Network.webSocketCreated" => handleWebSocketCreated s params
  | "Network.webSocketFrameSent" => addFrame s params ">> " (socketPayload params)
  | "Network.webSocketFrameReceived" => addFrame s params "<< " (socketPayload params)
  | "Network.webSocketClosed" => updateNetworkRecord s (jStr params "requestId" "") ({ · with finished := true })
  | "Network.eventSourceMessageReceived" => addFrame s params "<< " (jStr params "data" "")
  | "Page.frameNavigated" => handleFrameNavigated s params
  | "Page.screencastFrame" => handleScreencastFrame s params
  | "Fetch.requestPaused" => handleFetchRequestPaused s params
  | _ => pure ()

private def handleCdpMessage (s : CdpSession) (txt : String) : IO Unit := do
  match Json.parse txt with
  | .error _ => pure ()
  | .ok j =>
      match jField j "id" with
      | some idJ =>
          match jsonNat? idJ with
          | some id =>
              let res : Except String Json :=
                match jField j "error" with
                | some errJ =>
                    let msg := jStr errJ "message" "CDP error"
                    let data := jStr errJ "data" ""
                    .error (if data.isEmpty then msg else s!"{msg} ({data})")
                | none => .ok ((jField j "result").getD (Json.mkObj []))
              resolvePending s id res
          | none => pure ()
      | none =>
          match jField j "method" with
          | some (.str method) =>
              let params := (jField j "params").getD (Json.mkObj [])
              try handleCdpEvent s method params catch _ => pure ()
          | _ => pure ()

private partial def readerLoopCore (s : CdpSession) (fragOpcode : UInt8) (fragAcc : ByteArray) : IO Unit := do
  match ← wsRecvFrame? s.ws with
  | none => pure ()
  | some fr =>
      if fr.opcode == 0x9 then
        try sendFrame s 0xA fr.payload catch _ => pure ()
        readerLoopCore s fragOpcode fragAcc
      else if fr.opcode == 0x8 then
        pure ()
      else if fr.opcode == 0xA then
        readerLoopCore s fragOpcode fragAcc
      else if fr.opcode == 0x1 || fr.opcode == 0x2 then
        if fr.fin then
          if fr.opcode == 0x1 then
            try handleCdpMessage s (bytesToUtf8Safe fr.payload) catch _ => pure ()
          readerLoopCore s 0 ByteArray.empty
        else
          readerLoopCore s fr.opcode fr.payload
      else if fr.opcode == 0x0 then
        let acc := fragAcc ++ fr.payload
        if fr.fin then
          if fragOpcode == 0x1 then
            try handleCdpMessage s (bytesToUtf8Safe acc) catch _ => pure ()
          readerLoopCore s 0 ByteArray.empty
        else
          readerLoopCore s fragOpcode acc
      else
        readerLoopCore s fragOpcode fragAcc

private def readerLoop (s : CdpSession) : IO Unit := do
  try
    readerLoopCore s 0 ByteArray.empty
  catch _ => pure ()
  s.closed.set true
  resolveAllPendingClosed s

-- ---------------------------------------------------------------------------
-- Launch / connect helpers
-- ---------------------------------------------------------------------------

private def stripTrailingSlashes (s : String) : String :=
  let cs := s.toList.reverse.dropWhile (fun c => c == '/')
  String.ofList cs.reverse

private def findPageWsInList (j : Json) : Option String :=
  match j.getArr? with
  | .error _ => none
  | .ok arr =>
      arr.toList.findSome? fun item =>
        if jStr item "type" "" == "page" then
          let ws := jStr item "webSocketDebuggerUrl" ""
          if ws.isEmpty then none else some ws
        else none

private def httpGetJson? (url : String) : IO (Option Json) := do
  try
    let resp ← httpRequest "GET" url
    if resp.status >= 200 && resp.status < 300 then
      match Json.parse resp.body.trimAscii.toString with
      | .ok j => pure (some j)
      | .error _ => pure none
    else pure none
  catch _ => pure none

private def parseWsFromBody (body : String) : Option String :=
  match Json.parse body.trimAscii.toString with
  | .ok j =>
      let ws := jStr j "webSocketDebuggerUrl" ""
      if ws.isEmpty then none else some ws
  | .error _ => none

private def createPageTarget (baseUrl : String) : IO (Option String) := do
  let newUrl := baseUrl ++ "/json/new?about:blank"
  let putResp? ← try
      let r ← httpRequest "PUT" newUrl
      pure (if r.status >= 200 && r.status < 300 then some r else none)
    catch _ => pure none
  match putResp? with
  | some r =>
      match parseWsFromBody r.body with
      | some ws => return some ws
      | none => pure ()
  | none => pure ()
  try
    let r ← httpRequest "GET" newUrl
    if r.status >= 200 && r.status < 300 then pure (parseWsFromBody r.body) else pure none
  catch _ => pure none

private def resolveFromBase (base : String) : IO String := do
  let listJson? ← httpGetJson? (base ++ "/json/list")
  match listJson?.bind findPageWsInList with
  | some ws => pure ws
  | none =>
      match ← createPageTarget base with
      | some ws => pure ws
      | none => throw (IO.userError s!"No page target found at {base} (tried /json/list and /json/new?about:blank)")

private partial def resolveFromBaseWithRetry (base : String) (attempts : Nat) (delayMs : UInt32) : IO String := do
  try
    resolveFromBase base
  catch e =>
    if attempts <= 1 then throw e
    else
      IO.sleep delayMs
      resolveFromBaseWithRetry base (attempts - 1) delayMs

private def resolveCdpUrl (url : String) : IO String := do
  let u := url.trimAscii.toString
  if u.startsWith "http://" || u.startsWith "https://" then
    resolveFromBase (stripTrailingSlashes u)
  else if u.startsWith "ws://" || u.startsWith "wss://" then
    if u.contains "/devtools/page/" then pure u
    else if u.contains "/devtools/browser/" then
      match parseEndpointUrl u with
      | some ep => resolveFromBase s!"http://{ep.host}:{ep.port}"
      | none => throw (IO.userError s!"Invalid CDP WebSocket URL: {url}")
    else pure u
  else
    throw (IO.userError s!"Unsupported --cdp URL: {url} (expected http://, ws://.../devtools/page/..., or ws://.../devtools/browser/...)")

private def safeSessionSlug (name : String) : String :=
  let trimmed := name.trimAscii.toString
  let chars := trimmed.toList.map fun c =>
    if c.isAlphanum || c == '-' || c == '_' || c == '.' then c else '_'
  let s := String.ofList chars
  let s := if s.isEmpty then "default" else s
  if s.startsWith "." then "s" ++ s else s

private def homeSessionsBase : IO System.FilePath := do
  let home := (← IO.getEnv "HOME").getD "/tmp"
  pure (System.FilePath.mk home / ".flowshot" / "sessions")

private def persistentSessionsBase : IO System.FilePath := do
  match ← IO.getEnv "FLOWSHOT_SESSIONS_DIR" with
  | some v =>
      let t := v.trimAscii.toString
      if !t.isEmpty then pure (System.FilePath.mk t) else homeSessionsBase
  | none => homeSessionsBase

private def newEphemeralProfileDir : IO System.FilePath := do
  let tmp := ((← IO.getEnv "TMPDIR").filter (fun v => !v.trimAscii.toString.isEmpty)).getD "/tmp"
  let pid ← IO.Process.getPID
  let stamp ← IO.monoMsNow
  let dir := System.FilePath.mk tmp / s!"flowshot-cdp-{pid}-{stamp}"
  IO.FS.createDirAll dir
  pure dir

private def needsNoSandbox : IO Bool := do
  if !System.Platform.isLinux then pure false
  else if (← IO.getEnv "CI").isSome then pure true
  else
    try
      let out ← IO.Process.output { cmd := "id", args := #["-u"] }
      pure (out.exitCode == 0 && out.stdout.trimAscii.toString == "0")
    catch _ => pure false

private def buildChromeArgs (profileDir : System.FilePath) (viewportW viewportH : Nat)
    (extraArgs : Array String) : IO (Array String) := do
  let mut args : Array String := #[
    "--headless=new",
    "--remote-debugging-address=127.0.0.1",
    "--remote-debugging-port=0",
    s!"--user-data-dir={profileDir.toString}",
    "--no-first-run",
    "--no-default-browser-check",
    "--disable-background-networking",
    "--disable-background-timer-throttling",
    "--disable-renderer-backgrounding",
    "--disable-backgrounding-occluded-windows",
    "--disable-gpu",
    "--mute-audio",
    s!"--window-size={viewportW},{viewportH}"
  ]
  if ← needsNoSandbox then
    args := args.push "--no-sandbox"
  args := args ++ extraArgs
  args := args.push "about:blank"
  pure args

private partial def waitForDevToolsPort (child : IO.Process.Child ChromeStdioCfg)
    (profileDir : System.FilePath) (deadline : Nat) : IO UInt16 := do
  let portFile := profileDir / "DevToolsActivePort"
  if ← portFile.pathExists then
    try
      let content ← IO.FS.readFile portFile
      match content.splitOn "\n" with
      | first :: _ =>
          match first.trimAscii.toString.toNat? with
          | some p =>
              if p > 0 && p < 65536 then return UInt16.ofNat p
          | none => pure ()
      | [] => pure ()
    catch _ => pure ()
  if let some code ← child.tryWait then
    let errTxt ← try child.stderr.readToEnd catch _ => pure ""
    throw (IO.userError s!"Chromium exited early with status {code} before opening DevTools: {errTxt.trimAscii}\n{← missingBrowserError}")
  if (← IO.monoMsNow) >= deadline then
    let errTxt ← try
        try child.kill catch _ => pure ()
        let _ ← try child.wait catch _ => pure 0
        child.stderr.readToEnd
      catch _ => pure ""
    throw (IO.userError s!"Timed out after 10s waiting for Chromium DevToolsActivePort at {portFile}\n{errTxt.trimAscii}")
  IO.sleep 25
  waitForDevToolsPort child profileDir deadline

private def killAndWaitChild (child : IO.Process.Child ChromeStdioCfg) : IO Unit := do
  try child.kill catch _ => pure ()
  try
    let _ ← child.wait
    pure ()
  catch _ => pure ()

private def terminateChild (child : IO.Process.Child ChromeStdioCfg) : IO Unit := do
  try
    if (← child.tryWait).isNone then
      killAndWaitChild child
  catch _ => pure ()

private partial def removeDirWithRetry (dir : System.FilePath) (attempts : Nat := 20) : IO Unit := do
  if attempts == 0 then pure ()
  else
    try
      if ← dir.pathExists then
        IO.FS.removeDirAll dir
      if ← dir.pathExists then
        IO.sleep 50
        removeDirWithRetry dir (attempts - 1)
    catch _ =>
      IO.sleep 50
      removeDirWithRetry dir (attempts - 1)

def CdpSession.call (s : CdpSession) (method : String) (params : Json := Json.mkObj [])
    (timeoutMs : UInt32 := 15000) : IO Json := do
  if ← s.closed.get then
    throw (IO.userError "CDP connection closed")
  let id ← nextRequestId s
  let p ← IO.Promise.new
  s.pending.modify (·.insert id p)
  let req := Json.mkObj [("id", toJson id), ("method", toJson method), ("params", params)]
  try
    sendJson s req
  catch e =>
    let _ ← s.pending.modifyGet fun m => ((), m.erase id)
    throw e
  let mut waited := 0
  while !(← p.isResolved) && waited < timeoutMs.toNat do
    IO.sleep 5
    waited := waited + 5
  if ← p.isResolved then
    match p.result!.get with
    | .ok result => pure result
    | .error msg => throw (IO.userError s!"CDP {method} failed: {msg}")
  else
    let _ ← s.pending.modifyGet fun m => ((), m.erase id)
    throw (IO.userError s!"CDP {method} timed out after {timeoutMs}ms")

def CdpSession.close (s : CdpSession) : IO Unit := do
  let wasClosed ← s.closed.get
  if !wasClosed then
    if s.ownsBrowser then do
      try
        let _ ← s.call "Browser.close" (Json.mkObj []) 1500
      catch _ => pure ()
    s.closed.set true
    try wsClose s.ws catch _ => pure ()
  if let some child := s.chromeChild? then
    terminateChild child
  if let some dir := s.ephemeralProfileDir? then
    removeDirWithRetry dir

def CdpSession.open (sessionName? cdpUrl? : Option String := none)
    (viewportW : Nat := 1280) (viewportH : Nat := 800) (extraArgs : Array String := #[]) : IO CdpSession := do
  let startMonoMs ← IO.monoMsNow
  let mut chromeChild? : Option (IO.Process.Child ChromeStdioCfg) := none
  let mut ephemeralProfileDir? : Option System.FilePath := none
  let ownsBrowser := cdpUrl?.isNone
  let wsUrl ← match cdpUrl? with
    | some url => resolveCdpUrl url
    | none =>
        match ← detectBrowserBinary with
        | none => throw (IO.userError (← missingBrowserError))
        | some bin =>
            let profileDir ← match sessionName? with
              | some name =>
                  let dir := (← persistentSessionsBase) / safeSessionSlug name
                  IO.FS.createDirAll dir
                  pure dir
              | none =>
                  let dir ← newEphemeralProfileDir
                  ephemeralProfileDir? := some dir
                  pure dir
            -- Clear a stale DevToolsActivePort left by a previous run in a persistent profile.
            let stalePortFile := profileDir / "DevToolsActivePort"
            try
              if ← stalePortFile.pathExists then IO.FS.removeFile stalePortFile
            catch _ => pure ()
            let chromeArgs ← buildChromeArgs profileDir viewportW viewportH extraArgs
            let child ← IO.Process.spawn {
              cmd := bin.path.toString,
              args := chromeArgs,
              stdin := .null,
              stdout := .null,
              stderr := .piped
            }
            chromeChild? := some child
            let deadline := (← IO.monoMsNow) + 10000
            let port ← waitForDevToolsPort child profileDir deadline
            let base := s!"http://127.0.0.1:{port.toNat}"
            resolveFromBaseWithRetry base 60 100
  let ws ← try
      wsConnect wsUrl
    catch e =>
      if let some child := chromeChild? then
        terminateChild child
      if let some dir := ephemeralProfileDir? then
        removeDirWithRetry dir
      throw e
  let sendMutex ← Std.Mutex.new ()
  let nextId ← IO.mkRef 1
  let pending ← IO.mkRef ({} : Std.HashMap Nat (IO.Promise (Except String Json)))
  let closed ← IO.mkRef false
  let consoleBuf ← IO.mkRef (#[] : Array ConsoleEntry)
  let networkMap ← IO.mkRef ({} : Std.HashMap String NetworkRecord)
  let networkOrder ← IO.mkRef (#[] : Array String)
  let mockRoutes ← IO.mkRef (#[] : Array MockRoute)
  let screencastDir ← IO.mkRef (none : Option System.FilePath)
  let screencastFrames ← IO.mkRef (#[] : Array ScreencastFrame)
  let screencastStartMonoMs ← IO.mkRef 0
  let screencastSeq ← IO.mkRef 0
  let session : CdpSession := {
    ws, wsUrl, sendMutex, nextId, pending, closed, consoleBuf, networkMap, networkOrder,
    mockRoutes, screencastDir, screencastFrames, screencastStartMonoMs, screencastSeq,
    startMonoMs, chromeChild?, ephemeralProfileDir?, ownsBrowser
  }
  let _ ← IO.asTask (readerLoop session)
  try
    let _ ← session.call "Page.enable"
    let _ ← session.call "Runtime.enable"
    let _ ← session.call "Network.enable"
    let _ ← session.call "Log.enable"
    let _ ← session.call "DOM.enable"
    -- Without the focus, a page is refused the clipboard and holds back what it does for its reader
    let _ ← session.call "Emulation.setFocusEmulationEnabled" (Json.mkObj [("enabled", toJson true)])
    let _ ← session.call "Emulation.setDeviceMetricsOverride" (Json.mkObj [
      ("width", toJson viewportW),
      ("height", toJson viewportH),
      ("deviceScaleFactor", toJson (1 : Nat)),
      ("mobile", toJson false)
    ])
    pure session
  catch e =>
    try session.close catch _ => pure ()
    throw e


-- ---------------------------------------------------------------------------
-- High-level CDP operations
-- ---------------------------------------------------------------------------

/-- Part of the error `navigate` throws when the URL answered without a page to show. -/
def noPageMarker : String := "did not open a page"

/-- Open `url`, and throw when the browser could not show it: the error names the URL and the
    network error. A download or an empty response leaves the current page in place and throws an
    error that contains `noPageMarker`. -/
def CdpSession.navigate (s : CdpSession) (url : String) : IO Unit := do
  let res ← try s.call "Page.navigate" (Json.mkObj [("url", toJson url)]) 30000
    catch e => throw (IO.userError s!"{url} did not load: {e}")
  let err := jStr res "errorText" ""
  if err == "net::ERR_ABORTED" then
    throw (IO.userError s!"{url} {noPageMarker} (a download or an empty response)")
  if !err.isEmpty then
    throw (IO.userError s!"{url} did not load: {err}")

/-- Open the empty same-origin page of `origin`. Answers false when it could not be opened. -/
def CdpSession.openBlankPage (s : CdpSession) (origin : String) : IO Bool := do
  try
    if (← s.mockRoutes.get).isEmpty then
      let _ ← s.call "Fetch.enable" (Json.mkObj [("patterns", Json.arr #[Json.mkObj [
        ("urlPattern", toJson ("*" ++ blankPagePath)), ("requestStage", toJson "Request")
      ]])])
    -- A service worker would otherwise answer for the page before the interception sees it.
    let _ ← s.call "Network.setBypassServiceWorker" (Json.mkObj [("bypass", toJson true)])
    let opened ← try s.navigate (origin ++ blankPagePath); pure true catch _ => pure false
    let _ ← s.call "Network.setBypassServiceWorker" (Json.mkObj [("bypass", toJson false)])
    pure opened
  catch _ => pure false

def CdpSession.evalJson (s : CdpSession) (expr : String) : IO Json := do
  let res ← s.call "Runtime.evaluate" (Json.mkObj [
    ("expression", toJson expr),
    ("returnByValue", toJson true),
    ("awaitPromise", toJson true),
    ("userGesture", toJson true)
  ])
  match jField res "exceptionDetails" with
  | some ex =>
      let exObj := (jField ex "exception").getD Json.null
      let msg :=
        match jField exObj "description" with
        | some (.str d) => d
        | _ => jStr ex "text" "JS evaluation error"
      throw (IO.userError s!"JS evaluation failed: {msg}")
  | none =>
      let result := (jField res "result").getD Json.null
      pure ((jField result "value").getD Json.null)

def CdpSession.evalString (s : CdpSession) (expr : String) : IO String := do
  let j ← s.evalJson expr
  match j with
  | .str str => pure str
  | .null => pure ""
  | _ => pure j.compress

def CdpSession.screenshot (s : CdpSession) (path : System.FilePath) : IO Unit := do
  let res ← s.call "Page.captureScreenshot" (Json.mkObj [("format", toJson "png")])
  let data := jStr res "data" ""
  if data.isEmpty then throw (IO.userError "Page.captureScreenshot returned empty image data")
  let bytes := base64Decode data
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.FS.writeBinFile path bytes

/-- Register a JS snippet that re-executes on every new document, so probes like
    `motionAndWsProbeInitJs` automatically persist across full page navigations. -/
def CdpSession.addInitScript (s : CdpSession) (source : String) : IO Unit := do
  let _ ← s.call "Page.addScriptToEvaluateOnNewDocument" (Json.mkObj [("source", toJson source)])
  pure ()

/-- Capture a single JPEG screenshot (`Page.captureScreenshot`), used as the static-page
    screencast fallback when `Page.startScreencast` emits zero frames. -/
def CdpSession.captureJpeg (s : CdpSession) (path : System.FilePath) (quality : Nat := 80) : IO Bool := do
  try
    let res ← s.call "Page.captureScreenshot" (Json.mkObj [
      ("format", toJson "jpeg"), ("quality", toJson quality)
    ])
    let data := jStr res "data" ""
    if data.isEmpty then return false
    let bytes := base64Decode data
    if bytes.isEmpty then return false
    if let some parent := path.parent then IO.FS.createDirAll parent
    IO.FS.writeBinFile path bytes
    pure true
  catch _ => pure false

private def jsQuote (s : String) : String :=
  (toJson s).compress

private def elementCenterJson (s : CdpSession) (selector : String) : IO (Option (Json × Json)) := do
  let js :=
    "(function(){const el=document.querySelector(" ++ jsQuote selector ++ ");" ++
    "if(!el)return null;try{el.scrollIntoView({block:'center',inline:'center'});}catch(_){}" ++
    "const r=el.getBoundingClientRect();" ++
    "return {x:Math.round(r.left+r.width/2),y:Math.round(r.top+r.height/2)};})()"
  let res ← s.evalJson js
  match jField res "x", jField res "y" with
  | some x, some y => pure (some (x, y))
  | _, _ => pure none

def CdpSession.clickSelector (s : CdpSession) (selector : String) : IO Unit := do
  match ← elementCenterJson s selector with
  | none => throw (IO.userError s!"Selector not found: {selector}")
  | some (x, y) =>
      let _ ← s.call "Input.dispatchMouseEvent" (Json.mkObj [
        ("type", toJson "mousePressed"), ("x", x), ("y", y),
        ("button", toJson "left"), ("clickCount", toJson (1 : Nat))
      ])
      let _ ← s.call "Input.dispatchMouseEvent" (Json.mkObj [
        ("type", toJson "mouseReleased"), ("x", x), ("y", y),
        ("button", toJson "left"), ("clickCount", toJson (1 : Nat))
      ])
      pure ()

def CdpSession.hoverSelector (s : CdpSession) (selector : String) : IO Unit := do
  match ← elementCenterJson s selector with
  | none => throw (IO.userError s!"Selector not found: {selector}")
  | some (x, y) =>
      let _ ← s.call "Input.dispatchMouseEvent" (Json.mkObj [
        ("type", toJson "mouseMoved"), ("x", x), ("y", y)
      ])
      pure ()

def CdpSession.fillSelector (s : CdpSession) (selector value : String) : IO Unit := do
  let js :=
    "(function(){const el=document.querySelector(" ++ jsQuote selector ++ ");" ++
    "if(!el)return false;try{el.focus();}catch(_){}" ++
    "const proto=(el instanceof HTMLTextAreaElement)?HTMLTextAreaElement.prototype:HTMLInputElement.prototype;" ++
    "const desc=Object.getOwnPropertyDescriptor(proto,'value');" ++
    "if(desc&&desc.set){desc.set.call(el," ++ jsQuote value ++ ");}else{el.value=" ++ jsQuote value ++ ";}" ++
    "el.dispatchEvent(new Event('input',{bubbles:true}));" ++
    "el.dispatchEvent(new Event('change',{bubbles:true}));return true;})()"
  let ok ← s.evalJson js
  if ok != Json.bool true then
    throw (IO.userError s!"Selector not found: {selector}")

private def keyInfo (key : String) : String × String × Nat × String :=
  match key with
  | "Enter" | "Return" => ("Enter", "Enter", 13, "\r")
  | "Escape" | "Esc" => ("Escape", "Escape", 27, "")
  | "Tab" => ("Tab", "Tab", 9, "")
  | "ArrowDown" | "Down" => ("ArrowDown", "ArrowDown", 40, "")
  | "ArrowUp" | "Up" => ("ArrowUp", "ArrowUp", 38, "")
  | "ArrowLeft" | "Left" => ("ArrowLeft", "ArrowLeft", 37, "")
  | "ArrowRight" | "Right" => ("ArrowRight", "ArrowRight", 39, "")
  | " " | "Space" => (" ", "Space", 32, " ")
  | "Backspace" => ("Backspace", "Backspace", 8, "")
  | "Delete" => ("Delete", "Delete", 46, "")
  | _ =>
      match key.toList with
      | [c] =>
          let lower := c.toLower
          let upper := c.toUpper
          let code :=
            if 'a' ≤ lower && lower ≤ 'z' then "Key" ++ String.ofList [upper]
            else if '0' ≤ c && c ≤ '9' then "Digit" ++ String.ofList [c]
            else String.ofList [c]
          (String.ofList [c], code, upper.toNat, String.ofList [c])
      | _ => (key, key, 0, "")

def CdpSession.pressKey (s : CdpSession) (key : String) : IO Unit := do
  let (k, code, vk, text) := keyInfo key
  let downPairs : List (String × Json) := [
    ("type", toJson "keyDown"), ("key", toJson k), ("code", toJson code),
    ("windowsVirtualKeyCode", toJson vk), ("nativeVirtualKeyCode", toJson vk)
  ] ++ (if text.isEmpty then [] else [("text", toJson text)])
  let _ ← s.call "Input.dispatchKeyEvent" (Json.mkObj downPairs)
  let upPairs : List (String × Json) := [
    ("type", toJson "keyUp"), ("key", toJson k), ("code", toJson code),
    ("windowsVirtualKeyCode", toJson vk), ("nativeVirtualKeyCode", toJson vk)
  ]
  let _ ← s.call "Input.dispatchKeyEvent" (Json.mkObj upPairs)

def CdpSession.scroll (s : CdpSession) (dir : String) (px : Nat) : IO Unit := do
  let (dx, dy) :=
    match dir with
    | "up" => ("0", s!"-{px}")
    | "left" => (s!"-{px}", "0")
    | "right" => (toString px, "0")
    | _ => ("0", toString px)
  let _ ← s.evalJson ("(function(){window.scrollBy(" ++ dx ++ "," ++ dy ++ ");return true;})()")
  pure ()

/-- Every cookie of the browser context, whatever its domain and path. -/
def CdpSession.allCookies (s : CdpSession) : IO (Array Json) := do
  pure (jArr (← s.call "Network.getAllCookies" (Json.mkObj [])) "cookies")

def CdpSession.setCookie (s : CdpSession) (name value url : String) : IO Unit := do
  let _ ← s.call "Network.setCookie" (Json.mkObj [
    ("name", toJson name), ("value", toJson value), ("url", toJson url)
  ])
  pure ()

private def cookieToCdp (c : Json) : Option Json :=
  let name? := match jField c "name" with | some (.str s) => some s | _ => none
  let value? := match jField c "value" with | some (.str s) => some s | _ => none
  match name?, value? with
  | some n, some v =>
      Id.run do
        let mut pairs : List (String × Json) := [("name", toJson n), ("value", toJson v)]
        match jField c "domain" with
        | some (.str d) => pairs := pairs ++ [("domain", toJson d)]
        | _ => pure ()
        match jField c "path" with
        | some (.str p) => pairs := pairs ++ [("path", toJson p)]
        | _ => pairs := pairs ++ [("path", toJson "/")]
        match jField c "secure" with
        | some (.bool b) => pairs := pairs ++ [("secure", toJson b)]
        | _ => pure ()
        match jField c "httpOnly" with
        | some (.bool b) => pairs := pairs ++ [("httpOnly", toJson b)]
        | _ => pure ()
        match jField c "sameSite" with
        | some (.str ss) => pairs := pairs ++ [("sameSite", toJson ss)]
        | _ => pure ()
        match jField c "expires" with
        | some (.num n) =>
            if n.mantissa > 0 then
              pairs := pairs ++ [("expires", Json.num n)]
        | _ => pure ()
        some (Json.mkObj pairs)
  | _, _ => none

/-- Put the cookies back to `baseline`: cookies added since are deleted and the baseline ones set
    again. A browser flowshot did not start also holds other sites' cookies, so there only the
    cookies of `host` and its parent domains are touched. -/
def CdpSession.restoreCookies (s : CdpSession) (baseline : Array Json) (host : String) : IO Unit := do
  let key (c : Json) := (jStr c "name", jStr c "domain", jStr c "path")
  let ours (c : Json) : Bool :=
    let d := jStr c "domain"
    let bare := if d.startsWith "." then (d.drop 1).toString else d
    s.ownsBrowser || host == bare || host.endsWith ("." ++ bare)
  let known := baseline.map key
  for c in ← s.allCookies do
    if ours c && !known.contains (key c) then
      let (name, domain, path) := key c
      let _ ← s.call "Network.deleteCookies" (Json.mkObj [
        ("name", toJson name), ("domain", toJson domain), ("path", toJson path)
      ])
  let back := (baseline.filter ours).filterMap cookieToCdp
  if !back.isEmpty then
    let _ ← s.call "Network.setCookies" (Json.mkObj [("cookies", Json.arr back)])

/-- Addresses, without their query, of the requests that the document sent and that are still open. An event stream, a
    socket and a `sendBeacon` are left out: no answer of theirs ends. -/
def CdpSession.openRequests (s : CdpSession) : IO (List String) := do
  pure <| (← s.networkMap.get).fold (init := []) fun urls _ nrec =>
    if !nrec.finished && !nrec.loaderId.isEmpty && ["fetch", "xhr", "script", "document"].contains nrec.resourceType then
      (nrec.url.splitOn "?").headD "" :: urls
    else urls

/-- Remove the caches and service workers of `origin`. -/
def CdpSession.clearOfflineCopies (s : CdpSession) (origin : String) : IO Unit := do
  let _ ← s.call "Storage.clearDataForOrigin" (Json.mkObj [
    ("origin", toJson origin), ("storageTypes", toJson "cache_storage,service_workers")])

def CdpSession.loadStorageState (s : CdpSession) (path : System.FilePath) : IO Unit := do
  if !(← path.pathExists) then
    throw (IO.userError s!"storageState file not found: {path}")
  let raw ← IO.FS.readFile path
  match Json.parse raw.trimAscii.toString with
  | .error e => throw (IO.userError s!"Invalid storageState JSON at {path}: {e}")
  | .ok j =>
      let cdpCookies := (jArr j "cookies").filterMap cookieToCdp
      if !cdpCookies.isEmpty then
        let _ ← s.call "Network.setCookies" (Json.mkObj [("cookies", Json.arr cdpCookies)])
      let origins := jArr j "origins"
      let mut originPairs : List (String × Json) := []
      for orig in origins do
        let origin := jStr orig "origin" ""
        if !origin.isEmpty then
          let items := jArr orig "localStorage"
          let mut kv : List (String × Json) := []
          for item in items do
            let n := jStr item "name" ""
            let v := jStr item "value" ""
            if !n.isEmpty then kv := kv ++ [(n, toJson v)]
          originPairs := originPairs ++ [(origin, Json.mkObj kv)]
      if !originPairs.isEmpty then
        let statesJson := Json.mkObj originPairs
        let source :=
          "(function(){const states=" ++ statesJson.compress ++ ";" ++
          "const st=states[location.origin];if(!st)return;" ++
          "try{for(const k of Object.keys(st)){localStorage.setItem(k,st[k]);}}catch(_){}})();"
        let _ ← s.call "Page.addScriptToEvaluateOnNewDocument" (Json.mkObj [("source", toJson source)])
        try let _ ← s.evalJson source catch _ => pure ()
      pure ()

def CdpSession.setExtraHeaders (s : CdpSession) (headers : List (String × String)) : IO Unit := do
  let pairs := headers.map fun (k, v) => (k, toJson v)
  let _ ← s.call "Network.setExtraHTTPHeaders" (Json.mkObj [("headers", Json.mkObj pairs)])
  pure ()

def CdpSession.setOffline (s : CdpSession) (offline : Bool) : IO Unit := do
  let throughput : Int := if offline then 0 else -1
  let _ ← s.call "Network.emulateNetworkConditions" (Json.mkObj [
    ("offline", toJson offline),
    ("latency", toJson (0 : Int)),
    ("downloadThroughput", toJson throughput),
    ("uploadThroughput", toJson throughput)
  ])
  pure ()

/-- Emulate media preferences. One call sets them all: a later call replaces an earlier one. -/
def CdpSession.setMediaPreferences (s : CdpSession) (reduced : Bool)
    (colorScheme? : Option String := none) : IO Unit := do
  let feature (name value : String) := Json.mkObj [("name", toJson name), ("value", toJson value)]
  let features := Json.arr (#[feature "prefers-reduced-motion" (if reduced then "reduce" else "no-preference")] ++
    (colorScheme?.map (feature "prefers-color-scheme")).toArray)
  let _ ← s.call "Emulation.setEmulatedMedia" (Json.mkObj [("features", features)])
  pure ()

def CdpSession.setMockRoutes (s : CdpSession) (routes : List MockRoute) : IO Unit := do
  s.mockRoutes.set routes.toArray
  let patterns := Json.arr #[Json.mkObj [
    ("urlPattern", toJson "*"), ("requestStage", toJson "Request")
  ]]
  let _ ← s.call "Fetch.enable" (Json.mkObj [("patterns", patterns)])
  pure ()

def CdpSession.clearMockRoutes (s : CdpSession) : IO Unit := do
  s.mockRoutes.set #[]
  let _ ← s.call "Fetch.disable" (Json.mkObj [])
  pure ()

def CdpSession.setAnimationPlaybackRate (s : CdpSession) (rate : String) : IO Bool := do
  try
    match Json.parse rate.trimAscii.toString with
    | .ok (.num n) =>
        let _ ← s.call "Animation.enable" (Json.mkObj [])
        let _ ← s.call "Animation.setPlaybackRate" (Json.mkObj [("playbackRate", Json.num n)])
        pure true
    | _ => pure false
  catch _ => pure false

def CdpSession.clearBuffers (s : CdpSession) : IO Unit := do
  s.consoleBuf.set #[]
  s.networkMap.set {}
  s.networkOrder.set #[]

def CdpSession.drainConsole (s : CdpSession) (clear : Bool := true) : IO (List ConsoleEntry) := do
  let arr ← s.consoleBuf.get
  if clear then s.consoleBuf.set #[]
  pure arr.toList

def CdpSession.drainNetwork (s : CdpSession) (clear : Bool := true) (includeBodies : Bool := false) :
    IO (List NetworkEntry) := do
  let order ← s.networkOrder.get
  let map ← s.networkMap.get
  let mut out : Array NetworkEntry := #[]
  for rid in order do
    match map.get? rid with
    | none => pure ()
    | some nrec =>
        if nrec.drained && nrec.frames.isEmpty then continue
        let tEnd := if nrec.tEndMs == 0 then nrec.tStartMs else nrec.tEndMs
        let dur := if tEnd > nrec.tStartMs then tEnd - nrec.tStartMs else 0
        let isApi := nrec.resourceType == "fetch" || nrec.resourceType == "xhr"
        let mut resBody : Option String := none
        if includeBodies && !rid.isEmpty && (nrec.failed || nrec.status >= 400 || isApi) then
          try
            let bodyRes ← s.call "Network.getResponseBody" (Json.mkObj [("requestId", toJson rid)]) 3000
            let b := jStr bodyRes "body" ""
            let isB64 := jBool bodyRes "base64Encoded" false
            let decoded := if isB64 then bytesToUtf8Safe (base64Decode b) else b
            if !decoded.isEmpty then resBody := some decoded
          catch _ => pure ()
        let entry : NetworkEntry := {
          tStartMs := nrec.tStartMs,
          tEndMs := tEnd,
          durationMs := dur,
          requestId := nrec.requestId,
          method := nrec.method,
          url := nrec.url,
          status := nrec.status,
          resourceType := nrec.resourceType,
          failed := nrec.failed || nrec.status >= 400,
          errorText := nrec.errorText,
          resSize := nrec.resSize,
          reqHeaders := nrec.reqHeaders,
          resHeaders := nrec.resHeaders,
          reqBody := nrec.reqBody,
          resBody := resBody,
          wsFrames := nrec.frames.toList
        }
        out := out.push (redactNetworkEntry entry)
  if clear then
    -- What is still open stays: its answer and its next messages are yet to come
    s.networkMap.modify fun m => (m.filter fun _ nrec => !nrec.finished).map fun _ nrec =>
      { nrec with drained := true, frames := #[] }
    let left ← s.networkMap.get
    s.networkOrder.modify (·.filter left.contains)
  pure out.toList

def CdpSession.startScreencast (s : CdpSession) (framesDir : System.FilePath) (fps : Nat := 30) : IO Unit := do
  IO.FS.createDirAll framesDir
  s.screencastDir.set (some framesDir)
  s.screencastStartMonoMs.set (← IO.monoMsNow)
  s.screencastSeq.set 0
  s.screencastFrames.set #[]
  let fpsClean := max 1 fps
  let everyNth := if fpsClean >= 30 then 1 else max 1 (30 / fpsClean)
  let _ ← s.call "Page.startScreencast" (Json.mkObj [
    ("format", toJson "jpeg"),
    ("quality", toJson (80 : Nat)),
    ("everyNthFrame", toJson everyNth)
  ])
  pure ()

def CdpSession.stopScreencast (s : CdpSession) : IO (List ScreencastFrame) := do
  try let _ ← s.call "Page.stopScreencast" (Json.mkObj []) catch _ => pure ()
  let frames ← s.screencastFrames.get
  s.screencastDir.set none
  pure frames.toList

private def sampleFrames (frames : List ScreencastFrame) (maxFrames : Nat) : List ScreencastFrame :=
  if maxFrames == 0 then []
  else
    let arr := frames.toArray
    let n := arr.size
    if n == 0 then []
    else
      let m := max 1 (min maxFrames n)
      if m == 1 then [arr[0]!]
      else
        (List.range m).filterMap fun i =>
          let idx := (i * (n - 1)) / (m - 1)
          arr[idx]?

/-- Pure-CDP filmstrip fallback (no ffmpeg): composites up to `maxFrames` screencast JPEGs
    into a dark-bordered contact sheet inside an offscreen canvas and writes a PNG. -/
def CdpSession.renderFilmstripFromFrames (s : CdpSession) (frames : List ScreencastFrame)
    (outputPng : System.FilePath) (maxFrames : Nat := 6) (cols : Nat := 3) : IO Bool := do
  try
    let picked := sampleFrames frames maxFrames
    let mut srcs : Array String := #[]
    for fr in picked do
      if ← fr.path.pathExists then
        let bytes ← IO.FS.readBinFile fr.path
        if !bytes.isEmpty then
          srcs := srcs.push ("data:image/jpeg;base64," ++ base64Encode bytes)
    if srcs.isEmpty then return false
    let colsClean := max 1 (min cols srcs.size)
    let srcsJson := (Json.arr (srcs.map (fun x => toJson x))).compress
    let js :=
      "(async () => {" ++
      "const srcs=" ++ srcsJson ++ ";" ++
      "const imgs=await Promise.all(srcs.map(s=>new Promise((res,rej)=>{const im=new Image();im.onload=()=>res(im);im.onerror=()=>rej(new Error('image decode failed'));im.src=s;})));" ++
      s!"const cols={colsClean};" ++
      "const gap=6,margin=6,tileW=360;" ++
      "const heights=imgs.map(im=>Math.max(1,Math.round(im.height*tileW/im.width)));" ++
      "const tileH=Math.max(...heights);" ++
      "const rows=Math.ceil(imgs.length/cols);" ++
      "const canvas=document.createElement('canvas');" ++
      "canvas.width=margin*2+cols*tileW+(cols-1)*gap;" ++
      "canvas.height=margin*2+rows*tileH+(rows-1)*gap;" ++
      "const ctx=canvas.getContext('2d');" ++
      "ctx.fillStyle='#18181b';ctx.fillRect(0,0,canvas.width,canvas.height);" ++
      "imgs.forEach((im,i)=>{const cx=margin+(i%cols)*(tileW+gap);const cy=margin+Math.floor(i/cols)*(tileH+gap);ctx.drawImage(im,cx,cy,tileW,heights[i]);});" ++
      "return canvas.toDataURL('image/png');" ++
      "})()"
    let dataUrl ← s.evalString js
    let b64 :=
      match dataUrl.splitOn "," with
      | _ :: rest => String.intercalate "," rest
      | [] => ""
    if b64.isEmpty then return false
    let pngBytes := base64Decode b64
    if pngBytes.isEmpty then return false
    if let some parent := outputPng.parent then IO.FS.createDirAll parent
    IO.FS.writeBinFile outputPng pngBytes
    pure true
  catch _ => pure false

end Flowshot.Runtime.Cdp
