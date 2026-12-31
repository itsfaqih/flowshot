import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Coverage
import Flowshot.Inventory
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Codeflow.Zoom
import Flowshot.Protocol
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Net
import Flowshot.Runtime.Driver
import Flowshot.Runtime.SurfaceDrivers
import Flowshot.Runtime.Explore

namespace Flowshot.Runtime.Engine

open Lean (Json ToJson toJson)
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Coverage
open Flowshot.Inventory
open Flowshot.Codeflow
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyze
open Flowshot.Codeflow.Zoom
open Flowshot.Protocol
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Net
open Flowshot.Runtime.Driver
open Flowshot.Runtime.SurfaceDrivers
open Flowshot.Runtime.Explore

/-- Unified stateful engine context shared across CLI, TUI, HTTP, WebSocket, and MCP.
    Tracks active workspace directories and caches analyzed 16-language Codeflow IR
    so repeated agent queries (path-finding, topology, code-links, impact, zoom) are instant. -/
structure EngineContext where
  activeOutDir : IO.Ref (Option System.FilePath)
  activeSourceDir : IO.Ref (Option System.FilePath)
  irCache : IO.Ref (Std.HashMap String CodeflowIR)

def createContext (defaultOutDir? : Option System.FilePath := none)
    (defaultSourceDir? : Option System.FilePath := none) : IO EngineContext := do
  pure {
    activeOutDir := ← IO.mkRef defaultOutDir?
    activeSourceDir := ← IO.mkRef defaultSourceDir?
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
    (platform : String := "web") : IO CoverageReport := do
  let outDir ← resolveOutDir ctx outDir?
  let srcDir ← resolveSourceDir ctx sourceDir?
  let bundle ← loadGraphBundle outDir
  let allTargets ← extractStaticInventory srcDir
  let targets := filterInventoryForPlatform allTargets platform
  pure (auditCoverage targets bundle.states bundle.transitions false)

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
  extraArgs : Array String := #[]
  wsMessages : List String := []
  seedFile? : Option System.FilePath := none
  deriving Repr, Inhabited

/-- Instantiate the appropriate surface driver and run `exploreApp` through one unified entry point,
    updating `ctx.activeOutDir` and `ctx.activeSourceDir` on completion. -/
def runExplore (ctx : EngineContext) (req : ExploreRequest) : IO ExploreSummary := do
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
        else
          createAgentBrowserDriver req.target req.platform req.session? req.cdp? seed?
            (req.keepSession || req.session?.isSome)
  let kw := (seed?.bind (·.destructiveKeywords)).getD ({} : ExplorerConfig).destructiveKeywords
  let summary ← exploreApp driver {
    outDir := req.outDir
    sourceDir := req.sourceDir?
    maxDepth := req.maxDepth
    maxStates := req.maxStates
    maxSteps := req.maxSteps
    samplesPerPattern := req.samples
    templateDedup := req.templateDedup
    quiet := req.quiet
    destructiveKeywords := kw
  }
  ctx.activeOutDir.set (some req.outDir)
  if let some sd := req.sourceDir? then
    ctx.activeSourceDir.set (some sd)
  pure summary

end Flowshot.Runtime.Engine
