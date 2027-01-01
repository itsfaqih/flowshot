import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Coverage
import Flowshot.Inventory
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Codeflow.FlowDiscovery
import Flowshot.Codeflow.Zoom
import Flowshot.Protocol
import Flowshot.Trace
import Flowshot.Persona
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Net
import Flowshot.Runtime.Driver
import Flowshot.Runtime.SurfaceDrivers
import Flowshot.Runtime.Explore
import Flowshot.Runtime.Record
import Flowshot.Runtime.PersonaRunner

namespace Flowshot.Runtime.Engine

open Lean (Json ToJson FromJson toJson fromJson?)
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Coverage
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
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore
open Flowshot.Runtime.Record
open Flowshot.Runtime.PersonaRunner

/-- Unified stateful engine context shared across CLI, TUI, HTTP, WebSocket, and MCP.
    Tracks active workspace directories, live recording session, and cached 17-language IR
    so repeated agent queries (path-finding, traces, personas, code-links, impact) are instant. -/
structure EngineContext where
  activeOutDir : IO.Ref (Option System.FilePath)
  activeSourceDir : IO.Ref (Option System.FilePath)
  activeTraceDir : IO.Ref (Option System.FilePath)
  activeRecording : IO.Ref (Option LiveRecording)
  irCache : IO.Ref (Std.HashMap String CodeflowIR)

def createContext (defaultOutDir? : Option System.FilePath := none)
    (defaultSourceDir? : Option System.FilePath := none) : IO EngineContext := do
  pure {
    activeOutDir := ← IO.mkRef defaultOutDir?
    activeSourceDir := ← IO.mkRef defaultSourceDir?
    activeTraceDir := ← IO.mkRef none
    activeRecording := ← IO.mkRef none
    irCache := ← IO.mkRef {}
  }

def resolveOutDir (ctx : EngineContext) (explicit? : Option String) : IO System.FilePath := do
  match explicit? with
  | some s =>
      let t := s.trimAscii.toString
      if !t.isEmpty then pure (System.FilePath.mk t)
      else match ← ctx.activeOutDir.get with
        | some d => pure d
        | none => pure "flowshot-output"
  | none =>
      match ← ctx.activeOutDir.get with
      | some d => pure d
      | none => pure "flowshot-output"

def resolveTraceTargetDir (ctx : EngineContext) (explicit? : Option String) : IO System.FilePath := do
  match explicit? with
  | some s =>
      let t := s.trimAscii.toString
      if !t.isEmpty then resolveTraceDir (System.FilePath.mk t)
      else match ← ctx.activeTraceDir.get with
        | some d => resolveTraceDir d
        | none => resolveTraceDir (← resolveOutDir ctx none)
  | none =>
      match ← ctx.activeTraceDir.get with
      | some d => resolveTraceDir d
      | none => resolveTraceDir (← resolveOutDir ctx none)

def resolveSourceDir (ctx : EngineContext) (explicit? : Option String) : IO System.FilePath := do
  match explicit? with
  | some s =>
      let t := s.trimAscii.toString
      if !t.isEmpty then pure (System.FilePath.mk t)
      else match ← ctx.activeSourceDir.get with
        | some d => pure d
        | none => throw (IO.userError "Missing required `sourceDir` (or call `open_workspace` first)")
  | none =>
      match ← ctx.activeSourceDir.get with
      | some d => pure d
      | none => throw (IO.userError "Missing required `sourceDir` (or call `open_workspace` first)")

def getOrAnalyzeIr (ctx : EngineContext) (sourceDir : System.FilePath)
    (extraIgnore : List String := []) (forceRefresh : Bool := false) : IO CodeflowIR := do
  let key := sourceDir.toString
  if !forceRefresh then
    let cache ← ctx.irCache.get
    if let some cached := cache.get? key then
      return cached
  let ir ← analyzeDirectory sourceDir extraIgnore
  ctx.irCache.modify (fun m => m.insert key ir)
  pure ir

def resolveOrKeep (states : List DiscoveredState) (q : String) : StateId :=
  (resolveStateQuery states q).getD q

-- ============================================================================
-- Unified Path-Finding, Topology, Screen & Code Intelligence Queries
-- ============================================================================

structure PathQuery where
  outDir? : Option String := none
  fromQ : String := ""
  toQ : String
  allMode : Bool := false
  mustQs : List String := []
  avoidQs : List String := []
  avoidActions : List String := []
  maxDepth? : Option Nat := none
  maxPaths : Nat := 16
  deriving Repr, Inhabited

/-- Execute any path-finding query (shortest, all simple, or constrained waypoints/avoidance)
    through the single formally verified `Flowshot.Pathfind` core. -/
def queryPath (ctx : EngineContext) (q : PathQuery) : IO (Bool × Json) := do
  let outDir ← resolveOutDir ctx q.outDir?
  let bundle ← loadGraphBundle outDir
  let startId :=
    if q.fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
    else resolveOrKeep bundle.states q.fromQ
  let goalId := resolveOrKeep bundle.states q.toQ
  if startId.isEmpty || goalId.isEmpty then
    throw (IO.userError "Missing `from` or `to` state parameter")
  let maxDepth := q.maxDepth?.getD (max bundle.transitions.length 32)
  if q.allMode then
    let paths := findAllPaths bundle.transitions startId goalId (min maxDepth 12) q.maxPaths
    pure (!paths.isEmpty, allPathsToJson startId goalId paths)
  else if !q.mustQs.isEmpty || !q.avoidQs.isEmpty || !q.avoidActions.isEmpty then
    let mustIds := q.mustQs.map (resolveOrKeep bundle.states)
    let avoidIds := q.avoidQs.map (resolveOrKeep bundle.states)
    let p? := findConstrainedPath bundle.transitions startId goalId mustIds avoidIds q.avoidActions maxDepth
    pure (p?.isSome, pathToJson startId goalId p?)
  else
    let p? := findShortestPath bundle.transitions startId goalId maxDepth
    pure (p?.isSome, pathToJson startId goalId p?)

/-- Compute verified graph topology (reachability partition, dead-ends, cycles, journeys). -/
def queryTopology (ctx : EngineContext) (outDir? : Option String) (startQ : String := "") : IO TopologyReport := do
  let outDir ← resolveOutDir ctx outDir?
  let bundle ← loadGraphBundle outDir
  let startId :=
    if startQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
    else resolveOrKeep bundle.states startQ
  pure (analyzeTopology bundle.states bundle.transitions startId)

structure ScreenDetail where
  state : DiscoveredState
  incoming : List Transition
  outgoing : List Transition
  screenshotPath : Option String
  screenshotBase64 : Option String
  textCapture : Option String
  deriving Repr, Inhabited

/-- Fetch a screen/state by ID, location, or title, enforcing strict `resolveContainedFile`
    containment (blocking directory reads and symlink escapes) for both PNG and text captures. -/
def queryScreen (ctx : EngineContext) (outDir? : Option String) (query : String)
    (includeImage : Bool := true) : IO ScreenDetail := do
  let outDir ← resolveOutDir ctx outDir?
  let bundle ← loadGraphBundle outDir
  let targetId := resolveOrKeep bundle.states query
  if !isSafeFilename targetId then
    throw (IO.userError s!"Invalid screen ID: {targetId}")
  let st ← match bundle.states.find? (fun s => s.id == targetId) with
    | some s => pure s
    | none => throw (IO.userError s!"Screen `{query}` not found in {outDir}")
  let screensDir := outDir / "screens"
  let imgPath? ← resolveContainedFile screensDir (st.id ++ ".png")
  let txtPath? ← resolveContainedFile screensDir (st.id ++ ".png.txt")
  let textCapture? ← match txtPath? with
    | some tp =>
        let raw ← IO.FS.readBinFile tp
        pure (some (bytesToUtf8Safe raw))
    | none => pure none
  let b64? ←
    if includeImage then
      match imgPath? with
      | some ip =>
          let pngBytes ← IO.FS.readBinFile ip
          pure (some (base64Encode pngBytes))
      | none => pure none
    else pure none
  pure {
    state := st
    incoming := bundle.transitions.filter (fun tr => tr.toState == st.id)
    outgoing := bundle.transitions.filter (fun tr => tr.fromState == st.id)
    screenshotPath := imgPath?.map (·.toString)
    screenshotBase64 := b64?
    textCapture := textCapture?
  }

/-- Bind an active workspace (`outputDir` and optional `sourceDir`) on the engine session
    and return a compact state/topology summary for immediate agent orientation. -/
def openWorkspace (ctx : EngineContext) (outDirStr : String) (sourceDir? : Option String := none) : IO Json := do
  let outDir := System.FilePath.mk outDirStr
  if !(← outDir.pathExists) || !(← try outDir.isDir catch _ => pure false) then
    throw (IO.userError s!"Workspace outputDir does not exist or is not a directory: {outDir}")
  ctx.activeOutDir.set (some outDir)
  if let some sd := sourceDir? then
    let trimmed := sd.trimAscii.toString
    if !trimmed.isEmpty then
      ctx.activeSourceDir.set (some (System.FilePath.mk trimmed))
  let hasQa ← (outDir / "qa-report.json").pathExists
  let hasManifest ← (outDir / "manifest.json").pathExists
  let hasCodeGraph ← (outDir / "code-graph.json").pathExists
  let summaryObj ←
    if hasQa then
      let bundle ← loadGraphBundle outDir
      let startId := (bundle.states.head?.map (·.id)).getD ""
      let topo := analyzeTopology bundle.states bundle.transitions startId
      pure (Json.mkObj [
        ("outputDir", toJson outDir.toString),
        ("sourceDir", match ← ctx.activeSourceDir.get with | some d => toJson d.toString | none => Json.null),
        ("hasManifest", toJson hasManifest),
        ("hasQaReport", toJson true),
        ("hasCodeGraph", toJson hasCodeGraph),
        ("stateCount", toJson bundle.states.length),
        ("transitionCount", toJson bundle.transitions.length),
        ("deadEndCount", toJson topo.deadEndStates.length),
        ("cycleCount", toJson topo.cycleWitnesses.length)
      ])
    else
      pure (Json.mkObj [
        ("outputDir", toJson outDir.toString),
        ("sourceDir", match ← ctx.activeSourceDir.get with | some d => toJson d.toString | none => Json.null),
        ("hasManifest", toJson hasManifest),
        ("hasQaReport", toJson false),
        ("hasCodeGraph", toJson hasCodeGraph)
      ])
  pure summaryObj

def queryCodeLinks (ctx : EngineContext) (outDir? sourceDir? : Option String)
    (persist : Bool := false) : IO (CodeflowIR × CodeLinkReport) := do
  let outDir ← resolveOutDir ctx outDir?
  let srcDir ← resolveSourceDir ctx sourceDir?
  let bundle ← loadGraphBundle outDir
  let targets ← extractStaticInventory srcDir
  if persist then
    let (ir, linkRep) ← writeCodeGraphBundle outDir srcDir targets bundle.states
    ctx.irCache.modify (fun m => m.insert srcDir.toString ir)
    pure (ir, linkRep)
  else
    let ir ← getOrAnalyzeIr ctx srcDir [outDir.toString]
    let linkRep := linkScreensToCode targets (irToCodeGraph ir) bundle.states
    pure (ir, linkRep)

def queryCodeImpact (ctx : EngineContext) (outDir? sourceDir? : Option String)
    (changedPaths : List String) : IO ImpactReport := do
  let (ir, linkRep) ← queryCodeLinks ctx outDir? sourceDir? false
  pure (computeCodeImpact changedPaths (irToCodeGraph ir) linkRep.links)

def queryCoverage (ctx : EngineContext) (outDir? sourceDir? : Option String)
    (platform? : Option String := none) : IO Json := do
  let outDir ← resolveOutDir ctx outDir?
  let srcDir ← resolveSourceDir ctx sourceDir?
  let bundle ← loadGraphBundle outDir
  let allTargets ← extractStaticInventory srcDir
  -- What the run itself reported: an audit of a run with failed steps or a spent budget is not complete
  let run ← try
      pure ((Json.parse (← IO.FS.readFile (outDir / "qa-report.json"))).toOption.getD Json.null)
    catch _ => pure Json.null
  let platform := (platform?.orElse fun _ => (run.getObjValAs? String "platform").toOption).getD "web"
  let targets := auditedTargets allTargets platform
  let stat (k : String) := ((run.getObjVal? "stats").bind (·.getObjVal? k)).toOption
  let failed := (stat "failedSteps").bind (·.getNat?.toOption) |>.getD 0
  let spent := (stat "budgetExhausted").bind (·.getBool?.toOption) |>.getD false
  let report := auditCoverage targets bundle.states bundle.transitions spent
  let warnings := inventoryWarnings targets platform srcDir ++
    (if failed > 0 then [s!"{failed} step(s) of this run failed, so what they lead to is not in the map"] else [])
  pure (((toJson report).setObjVal! "complete" (toJson (report.complete && failed == 0 && !targets.isEmpty)))
    |>.setObjVal! "failedSteps" (toJson failed) |>.setObjVal! "warnings" (toJson warnings))

/-- Resolve and load cached Codeflow IR for `/api/code-zoom` from `outDir/code-graph.json`. -/
def queryCodeZoomFromOutDir (ctx : EngineContext) (outDir : System.FilePath)
    (mode : String) (level : Nat) (focus? : Option String) : IO (Option EmittedMermaid) := do
  let cgPath := outDir / "code-graph.json"
  if !(← cgPath.pathExists) then return none
  let raw ← IO.FS.readFile cgPath
  match Json.parse raw with
  | .ok j =>
      match (j.getObjVal? "sourceDir").bind Json.getStr? with
      | .ok sd =>
          let ir ← getOrAnalyzeIr ctx (System.FilePath.mk sd) [outDir.toString]
          pure (some (emitMermaid ir level focus? mode))
      | .error _ => pure none
  | .error _ => pure none

/-- Run static automatic algorithm & state-machine flow discovery on a source directory (cached IR). -/
def queryCodeFlows (ctx : EngineContext) (sourceDir? : Option String)
    (opts : FlowDiscoveryOptions := {}) : IO CodeFlowDiscoveryReport := do
  let srcDir ← resolveSourceDir ctx sourceDir?
  let ir ← getOrAnalyzeIr ctx srcDir
  pure (discoverCodeFlows ir opts)

/-- Load or compute algorithm flow discovery for an explored output directory (used by HTTP `/api/code-flows` & WS). -/
def queryCodeFlowsFromOutDir (ctx : EngineContext) (outDir : System.FilePath)
    (opts : FlowDiscoveryOptions := {}) : IO (Option CodeFlowDiscoveryReport) := do
  let cgPath := outDir / "code-graph.json"
  if ← cgPath.pathExists then
    let raw ← IO.FS.readFile cgPath
    match Json.parse raw with
    | .ok j =>
        match (j.getObjVal? "sourceDir").bind Json.getStr? with
        | .ok sd =>
            let ir ← getOrAnalyzeIr ctx (System.FilePath.mk sd) [outDir.toString]
            return some (discoverCodeFlows ir opts)
        | .error _ => pure ()
    | .error _ => pure ()
  pure none

-- ============================================================================
-- Unified Surface Driver Factory & Execution
-- ============================================================================

structure ExploreRequest where
  target : String
  outDir : System.FilePath := "flowshot-output"
  sourceDir? : Option System.FilePath := none
  platform : String := "web"
  maxDepth : Nat := 2
  maxStates : Nat := 45
  maxSteps : Nat := 80
  samples : Nat := 2
  templateDedup : Bool := false
  quiet : Bool := false
  session? : Option String := none
  cdp? : Option String := none
  keepSession : Bool := false
  runeBin? : Option String := none
  scene? : Option String := none
  theme : String := "dark"
  size : String := "1280x800"
  driverCmd? : Option String := none
  driverArgs : Array String := #[]
  iosUdid? : Option String := none
  androidSerial? : Option String := none
  extraArgs : Array String := #[]
  wsMessages : List String := []
  seedFile? : Option System.FilePath := none
  focusSymbol? : Option String := none
  web : WebOptions := {}
  /-- Controls and links whose name or target contains one of these are left alone. -/
  exclude : List String := []
  /-- Shell command that puts the application's own data back before each replay. -/
  resetCmd? : Option String := none
  deriving Repr, Inhabited

/-- Run the person's reset command before every reset of the driver, and fail when it fails. -/
private def withResetCommand (driver : AppDriver) (cmd? : Option String) : AppDriver :=
  match cmd? with
  | none => driver
  | some cmd => { driver with
      reset := do
        let (code, out, err) ← runCmd "sh" #["-c", cmd]
        if code != 0 then
          throw (IO.userError s!"the reset command exited {code}: {(out ++ err).trimAscii}")
        driver.reset }

/-- Instantiate the appropriate surface driver and run `exploreApp` through one unified entry point,
    updating `ctx.activeOutDir` and `ctx.activeSourceDir` on completion. -/
def runExplore (ctx : EngineContext) (req : ExploreRequest) : IO ExploreSummary := do
  if req.platform == "code" || req.platform == "codeflow" then
    let srcDir := req.sourceDir?.getD (System.FilePath.mk req.target)
    let (summary, ir, _) ← exploreCodeRepository srcDir req.outDir {
      focusSymbol? := req.focusSymbol?
      maxCallDepth := max req.maxDepth 4
      maxNodes := max req.maxStates 120
      maxPaths := 24
    } req.quiet
    ctx.irCache.modify (fun m => m.insert srcDir.toString ir)
    ctx.activeOutDir.set (some req.outDir)
    ctx.activeSourceDir.set (some srcDir)
    return summary
  let seed? ← match req.seedFile? with
    | some sp => some <$> readSeedConfig sp
    | none => pure none
  let driver ←
    match req.runeBin?, req.driverCmd? with
    | some rbin, _ =>
        createRuneDesktopDriver rbin (req.scene?.getD req.target) req.theme req.size
    | none, some dcmd =>
        createExternalCmdDriver dcmd req.driverArgs req.platform req.target
    | none, none =>
        if req.platform == "cli" then createCliDriver req.target req.extraArgs
        else if req.platform == "tui" then createTuiDriver req.target req.extraArgs
        else if req.platform == "http" then
          let staticRoutes ← match req.sourceDir? with
            | some sd => do
                let inv ← extractStaticInventory sd
                pure ((filterInventoryForPlatform inv "http").filterMap fun t =>
                  if t.pattern.startsWith "GET " then some ((t.pattern.drop 4).toString) else none)
            | none => pure []
          createHttpDriver req.target seed? staticRoutes
        else if req.platform == "ws" then createWsDriver req.target req.wsMessages
        else if req.platform == "mcp" then createMcpDriver req.target req.extraArgs
        else if req.platform == "mobile" || req.platform == "ios" || req.platform == "android" then
          createNativeMobileDriver req.target req.platform req.iosUdid? req.androidSerial?
        else if req.platform == "desktop" then
          createMacOsDesktopDriver req.target
        else
          createCdpWebDriver req.target req.platform req.session? req.cdp?
            (seed?.map fun sd => Json.mkObj (sd.formValues.map fun fv => (fv.matchPattern, toJson fv.value)))
            (req.keepSession || req.session?.isSome) none req.web
  let kw := (seed?.bind (·.destructiveKeywords)).getD ({} : ExplorerConfig).destructiveKeywords
  let summary ← exploreApp (withResetCommand driver req.resetCmd?) {
    outDir := req.outDir
    sourceDir := req.sourceDir?
    maxDepth := req.maxDepth
    maxStates := req.maxStates
    maxSteps := req.maxSteps
    samplesPerPattern := req.samples
    templateDedup := req.templateDedup
    quiet := req.quiet
    hasResetCmd := req.resetCmd?.isSome
    destructiveKeywords := kw ++ req.exclude
  }
  ctx.activeOutDir.set (some req.outDir)
  ctx.activeSourceDir.set req.sourceDir?
  if ← (req.outDir / "trace" / "trace.json").pathExists then
    ctx.activeTraceDir.set (some (req.outDir / "trace"))
  pure summary

-- ============================================================================
-- Unified Causal Flight Recorder, Frame Extraction, Motion Diff & Multi-Persona APIs
-- ============================================================================

structure FlowRecordInput where
  target : String := ""
  outDir : System.FilePath := "flowshot-trace"
  workspaceDir? : Option String := none
  sourceDir? : Option String := none
  platform : String := "web"
  fromQ? : Option String := none
  toQ? : Option String := none
  mustQs : List String := []
  avoidQs : List String := []
  steps : List Action := []
  video : Bool := true
  fps : Nat := 30
  cursor : Bool := true
  slowMo? : Option String := none
  filmstrip : Bool := true
  filmstripFrames : Nat := 6
  clipSteps : Bool := true
  har : Bool := true
  motionTelemetry : Bool := true
  playbackRate? : Option String := none
  reducedMotion : Bool := false
  checkReducedMotion : Bool := false
  offline : Bool := false
  mockRoutes : List MockRouteRule := []
  settleMs : Nat := 300
  session? : Option String := none
  cdp? : Option String := none
  keepSession : Bool := false
  iosUdid? : Option String := none
  androidSerial? : Option String := none
  runeBin? : Option String := none
  scene? : Option String := none
  theme : String := "dark"
  size : String := "1280x800"
  web : WebOptions := {}
  persona? : Option PersonaSpec := none
  baselineTraceDir? : Option System.FilePath := none
  deriving Repr, Inhabited

/-- Resolve a flow recording request: compiles `from -> to` via verified `Flowshot.Pathfind` when
    provided, links affected source files via Codeflow, bootstraps optional Persona auth, and
    executes the Causal Flight Recorder end-to-end. -/
def runRecordFlow (ctx : EngineContext) (inp : FlowRecordInput) : IO (Json × Option String) := do
  let mut steps := inp.steps
  let mut stepStates : List (String × String) := []
  let mut target := inp.target
  let mut linkedFiles : List String := []
  if inp.toQ?.isSome && steps.isEmpty then
    let wsDir ← resolveOutDir ctx inp.workspaceDir?
    let bundle ← loadGraphBundle wsDir
    let startId :=
      match inp.fromQ? with
      | some fq => if fq.isEmpty then (bundle.states.head?.map (·.id)).getD "" else resolveOrKeep bundle.states fq
      | none => (bundle.states.head?.map (·.id)).getD ""
    let goalId := resolveOrKeep bundle.states (inp.toQ?.getD "")
    let maxD := max bundle.transitions.length 32
    let path? :=
      if !inp.mustQs.isEmpty || !inp.avoidQs.isEmpty then
        findConstrainedPath bundle.transitions startId goalId
          (inp.mustQs.map (resolveOrKeep bundle.states)) (inp.avoidQs.map (resolveOrKeep bundle.states)) [] maxD
      else
        findShortestPath bundle.transitions startId goalId maxD
    match path? with
    | none => throw (IO.userError s!"No verified path found from `{startId}` to `{goalId}` in {wsDir}")
    | some trs =>
        steps := trs.map (·.action)
        stepStates := trs.map fun tr => (tr.fromState, tr.toState)
        -- If target URL wasn't given explicitly, infer from qa-report.json startTarget
        if target.isEmpty then
          let raw ← IO.FS.readFile (wsDir / "qa-report.json")
          if let .ok j := Json.parse raw then
            target := (j.getObjVal? "startTarget").bind Json.getStr? |>.toOption |>.getD ""
        -- Link involved screen source files if code-graph or sourceDir is available
        if inp.sourceDir?.isSome || (← ctx.activeSourceDir.get).isSome then
          try
            let (_, linkRep) ← queryCodeLinks ctx (some wsDir.toString) inp.sourceDir? false
            let stateIds := startId :: trs.map (·.toState)
            for lnk in linkRep.links do
              if stateIds.contains lnk.stateId then
                for m in lnk.entryModules do
                  let f := if m.startsWith "mod:" then (m.drop 4).toString else m
                  if !linkedFiles.contains f then linkedFiles := linkedFiles ++ [f]
          catch _ => pure ()
  let mut sess? := inp.session?
  let mut boot? : Option WebBootstrapConfig := none
  if let some persona := inp.persona? then
    if inp.platform == "web" || inp.platform == "electron" then
      if persona.authKind == "session" then
        match persona.sessionName with
        | some s => sess? := some s
        | none => throw (IO.userError s!"Persona `{persona.id}` has authKind `session` but missing `sessionName`")
      else
        boot? := some (← personaWebBootstrap persona target)
    if target.isEmpty then target := persona.startTarget.getD ""

  let (bundle, mAudit, bugs, reg?, failed?) ←
    recordFlow {
      target, outDir := inp.outDir, platform := inp.platform, steps, stepStates,
      video := inp.video, fps := inp.fps, cursor := inp.cursor, slowMo? := inp.slowMo?,
      filmstrip := inp.filmstrip, filmstripFrames := inp.filmstripFrames, clipSteps := inp.clipSteps,
      har := inp.har, motionTelemetry := inp.motionTelemetry, playbackRate? := inp.playbackRate?,
      reducedMotion := inp.reducedMotion, checkReducedMotion := inp.checkReducedMotion,
      offline := inp.offline, mockRoutes := inp.mockRoutes, settleMs := inp.settleMs,
      session? := sess?, cdp? := inp.cdp?, keepSession := inp.keepSession,
      bootstrap? := boot?,
      iosUdid? := inp.iosUdid?, androidSerial? := inp.androidSerial?,
      runeBin? := inp.runeBin?, scene? := inp.scene?, theme := inp.theme, size := inp.size,
      web := inp.web, linkedFiles, baselineTraceDir? := inp.baselineTraceDir?
    }

  ctx.activeTraceDir.set (some inp.outDir)
  let stripB64? ← match bundle.filmstripPath with
    | some rel =>
        match ← resolveContainedFile inp.outDir rel with
        | some fp => pure (some (base64Encode (← IO.FS.readBinFile fp)))
        | none => pure none
    | none => pure none
  let payload := Json.mkObj [
    ("traceDir", toJson inp.outDir.toString),
    ("id", toJson bundle.id),
    ("passed", toJson failed?.isNone),
    ("failedStep", toJson failed?),
    ("platform", toJson bundle.platform),
    ("target", toJson bundle.target),
    ("durationMs", toJson bundle.durationMs),
    ("fps", toJson bundle.fps),
    ("playbackRate", toJson bundle.playbackRate),
    ("reducedMotion", toJson bundle.reducedMotion),
    ("videoPath", match bundle.videoPath with | some p => toJson (inp.outDir / p).toString | none => Json.null),
    ("slowMoPath", match bundle.slowMoPath with | some p => toJson (inp.outDir / p).toString | none => Json.null),
    ("filmstripPath", match bundle.filmstripPath with | some p => toJson (inp.outDir / p).toString | none => Json.null),
    ("harPath", match bundle.harPath with | some p => toJson (inp.outDir / p).toString | none => Json.null),
    ("stepCount", toJson bundle.steps.length),
    ("consoleCount", toJson bundle.console.length),
    ("networkCount", toJson bundle.network.length),
    ("motionSampleCount", toJson bundle.motion.length),
    ("anomalyCount", toJson bundle.anomalies.length),
    ("bugBundleCount", toJson bugs.length),
    ("motionAudit", toJson mAudit),
    ("anomalies", toJson bundle.anomalies),
    ("regressionDiff", match reg? with | some r => toJson r | none => Json.null)
  ]
  pure (payload, stripB64?)

def runRecordStart (ctx : EngineContext) (req : RecordRequest) : IO Json := do
  if (← ctx.activeRecording.get).isSome then
    throw (IO.userError "A live recording is already active; call `record_stop` first")
  let rec ← startLiveRecording req
  ctx.activeRecording.set (some rec)
  ctx.activeTraceDir.set (some req.outDir)
  pure (Json.mkObj [
    ("recordingId", toJson rec.id),
    ("platform", toJson rec.platform),
    ("target", toJson rec.target),
    ("outDir", toJson rec.outDir.toString),
    ("fps", toJson rec.fps),
    ("video", toJson rec.video),
    ("har", toJson rec.har)
  ])

def runRecordMark (ctx : EngineContext) (label : String) (action? : Option Action := none)
    (settleMs : Nat := 150) : IO Json := do
  match ← ctx.activeRecording.get with
  | none => throw (IO.userError "No active live recording; call `record_start` first")
  | some rec =>
      let mk ← markLiveRecording rec label action? settleMs
      pure (toJson mk)

def runRecordStop (ctx : EngineContext) (baselineTraceDir? : Option System.FilePath := none) :
    IO (Json × Option String) := do
  match ← ctx.activeRecording.get with
  | none => throw (IO.userError "No active live recording; call `record_start` first")
  | some rec =>
      ctx.activeRecording.set none
      let (bundle, mAudit, bugs, reg?) ← stopLiveRecording rec baselineTraceDir?
      ctx.activeTraceDir.set (some rec.outDir)
      let stripB64? ← match bundle.filmstripPath with
        | some rel =>
            match ← resolveContainedFile rec.outDir rel with
            | some fp => pure (some (base64Encode (← IO.FS.readBinFile fp)))
            | none => pure none
        | none => pure none
      let payload := Json.mkObj [
        ("traceDir", toJson rec.outDir.toString),
        ("id", toJson bundle.id),
        ("durationMs", toJson bundle.durationMs),
        ("videoPath", match bundle.videoPath with | some p => toJson (rec.outDir / p).toString | none => Json.null),
        ("slowMoPath", match bundle.slowMoPath with | some p => toJson (rec.outDir / p).toString | none => Json.null),
        ("filmstripPath", match bundle.filmstripPath with | some p => toJson (rec.outDir / p).toString | none => Json.null),
        ("harPath", match bundle.harPath with | some p => toJson (rec.outDir / p).toString | none => Json.null),
        ("steps", toJson bundle.steps),
        ("consoleCount", toJson bundle.console.length),
        ("networkCount", toJson bundle.network.length),
        ("motionAudit", toJson mAudit),
        ("anomalies", toJson bundle.anomalies),
        ("bugBundles", toJson bugs),
        ("regressionDiff", match reg? with | some r => toJson r | none => Json.null)
      ]
      pure (payload, stripB64?)

structure TraceQuery where
  traceDir? : Option String := none
  sectionName : String := "summary"  -- "summary" | "network" | "console" | "motion" | "anomalies" | "bugs" | "steps" | "all"
  status? : Option String := none
  method? : Option String := none
  url? : Option String := none
  failedOnly : Bool := false
  level? : Option String := none
  text? : Option String := none
  stepIndex? : Option Nat := none
  limit : Nat := 100
  deriving Repr, Inhabited

/-- Query any Causal Trace Bundle (`network`, `console`, `motion`, `anomalies`, `bugs`, `steps`). -/
def queryTrace (ctx : EngineContext) (q : TraceQuery) : IO Json := do
  let tDir ← resolveTraceTargetDir ctx q.traceDir?
  let bundle ← loadTraceBundle tDir
  let net := (filterNetwork bundle.network q.status? q.method? q.url? q.failedOnly q.stepIndex?).take q.limit
  let con := (filterConsole bundle.console q.level? q.text? q.stepIndex?).take q.limit
  let mot : List MotionSample := (match q.stepIndex? with
    | some si => bundle.motion.filter (fun (m : MotionSample) => m.stepIndex == some si)
    | none => bundle.motion).take q.limit
  let mAudit := auditMotion bundle.motion none
  let bugs := buildBugBundles bundle (bundle.steps.map (·.action)) []
  match q.sectionName with
  | "network" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("count", toJson net.length), ("entries", toJson net)])
  | "console" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("count", toJson con.length), ("entries", toJson con)])
  | "motion" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("audit", toJson mAudit), ("samples", toJson mot)])
  | "anomalies" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("count", toJson bundle.anomalies.length), ("anomalies", toJson bundle.anomalies)])
  | "bugs" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("count", toJson bugs.length), ("bugBundles", toJson bugs)])
  | "steps" =>
      pure (Json.mkObj [("traceDir", toJson tDir.toString), ("steps", toJson bundle.steps)])
  | "all" =>
      pure (Json.mkObj [
        ("traceDir", toJson tDir.toString), ("bundle", toJson bundle),
        ("motionAudit", toJson mAudit), ("bugBundles", toJson bugs)
      ])
  | _ =>
      pure (Json.mkObj [
        ("traceDir", toJson tDir.toString), ("id", toJson bundle.id),
        ("platform", toJson bundle.platform), ("target", toJson bundle.target),
        ("createdAt", toJson bundle.createdAt), ("durationMs", toJson bundle.durationMs),
        ("fps", toJson bundle.fps), ("videoPath", match bundle.videoPath with | some p => toJson p | none => Json.null),
        ("slowMoPath", match bundle.slowMoPath with | some p => toJson p | none => Json.null),
        ("filmstripPath", match bundle.filmstripPath with | some p => toJson p | none => Json.null),
        ("harPath", match bundle.harPath with | some p => toJson p | none => Json.null),
        ("stepCount", toJson bundle.steps.length),
        ("consoleCount", toJson bundle.console.length),
        ("networkCount", toJson bundle.network.length),
        ("motionAudit", toJson mAudit),
        ("anomalies", toJson bundle.anomalies),
        ("bugBundleCount", toJson bugs.length)
      ])

def queryAssertTrace (baselineDir currentDir : System.FilePath) (slowThresholdMs : Nat := 1500) : IO RegressionDiff := do
  let base ← loadTraceBundle baselineDir
  let cur ← loadTraceBundle currentDir
  pure (diffTracesForRegression base cur slowThresholdMs)

def runExplorePersonas (ctx : EngineContext) (target : String) (personas : List PersonaSpec)
    (outDir : System.FilePath) (platform : String := "web")
    (sourceDir? : Option System.FilePath := none)
    (maxDepth : Nat := 2) (maxStates : Nat := 35) (maxSteps : Nat := 60)
    (cdp? : Option String := none) (quiet : Bool := true) (web : WebOptions := {})
    (exclude : List String := []) : IO PersonaMatrixReport := do
  let (matrix, _) ← runMultiPersonaExplore target personas outDir platform sourceDir? maxDepth maxStates maxSteps cdp? quiet web
    (({} : ExplorerConfig).destructiveKeywords ++ exclude)
  ctx.activeOutDir.set (some outDir)
  ctx.activeSourceDir.set sourceDir?
  pure matrix

end Flowshot.Runtime.Engine
