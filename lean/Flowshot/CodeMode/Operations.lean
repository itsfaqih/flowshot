import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Inventory
import Flowshot.Trace
import Flowshot.Persona
import Flowshot.Codeflow.FlowDiscovery
import Flowshot.Codeflow.Zoom
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Driver
import Flowshot.Protocol
import Flowshot.Runtime.Record
import Flowshot.Runtime.PersonaRunner
import Flowshot.Runtime.Engine
import Flowshot.CodeMode.Images

namespace Flowshot.CodeMode

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Inventory
open Flowshot.Trace
open Flowshot.Persona
open Flowshot.Codeflow.FlowDiscovery
open Flowshot.Codeflow.Zoom
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Driver
open Flowshot.Protocol
open Flowshot.Runtime.Record
open Flowshot.Runtime.PersonaRunner
open Flowshot.Runtime.Engine

private instance : Repr Json where
  reprPrec j _ := repr j.compress

/-- Result of one Code Mode operation: structured JSON value plus any inline images produced. -/
structure OperationOutcome where
  value : Lean.Json
  images : Array ImageAttachment := #[]
  deriving Repr, Inhabited

private def getOptStr (args : Json) (key : String) : Option String :=
  (args.getObjVal? key).bind Json.getStr? |>.toOption

private def getStrArray (args : Json) (key : String) : List String :=
  match (args.getObjVal? key).bind Json.getArr? with
  | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
  | .error _ => []

private def getNatOpt (args : Json) (key : String) : Option Nat :=
  (args.getObjVal? key).bind Json.getNat? |>.toOption

private def getNatD (args : Json) (key : String) (default : Nat) : Nat :=
  (getNatOpt args key).getD default

private def getBoolD (args : Json) (key : String) (default : Bool) : Bool :=
  (args.getObjVal? key).bind Json.getBool? |>.toOption |>.getD default

private def readContainedJson (outDir : System.FilePath) (rel : String) : IO Json := do
  match ← resolveContainedFile outDir rel with
  | none => throw (IO.userError s!"{rel} not found inside {outDir}")
  | some fp =>
      let raw ← IO.FS.readFile fp
      pure (match Json.parse raw with
        | .ok j => j
        | .error _ => toJson raw)

private def webOptionsOf (args : Json) : IO WebOptions :=
  readWebOptions (getBoolD args "reducedMotion" false) (getOptStr args "theme") (getOptStr args "size")
    (getOptStr args "initScript") (getOptStr args "storageState") (getOptStr args "excludeWithin")
    (getNatOpt args "settleTimeoutMs")

/-- Dispatch one Code Mode operation against the shared engine context, matching the behavior of
    the legacy MCP tool handlers but returning structured JSON values and image attachments. -/
def dispatchOperation (ctx : Flowshot.Runtime.Engine.EngineContext) (name : String)
    (args : Lean.Json) : IO OperationOutcome := do
  let outDir? := getOptStr args "outputDir"
  let srcDir? := getOptStr args "sourceDir"
  match name with
  | "open_workspace" =>
      let outDir ← match outDir? with
        | some s => pure s | none => throw (IO.userError "Missing required `outputDir`")
      let summary ← openWorkspace ctx outDir srcDir?
      pure { value := summary }
  | "find_path" =>
      let toQ ← match getOptStr args "to" with
        | some s => pure s | none => throw (IO.userError "Missing required `to`")
      let (_, payload) ← queryPath ctx {
        outDir?, fromQ := (getOptStr args "from").getD "", toQ,
        maxDepth? := getNatOpt args "maxDepth"
      }
      pure { value := payload }
  | "find_all_paths" =>
      let toQ ← match getOptStr args "to" with
        | some s => pure s | none => throw (IO.userError "Missing required `to`")
      let (_, payload) ← queryPath ctx {
        outDir?, fromQ := (getOptStr args "from").getD "", toQ, allMode := true,
        maxDepth? := some (getNatD args "maxDepth" 8),
        maxPaths := getNatD args "maxPaths" 16
      }
      pure { value := payload }
  | "find_constrained_path" =>
      let toQ ← match getOptStr args "to" with
        | some s => pure s | none => throw (IO.userError "Missing required `to`")
      let (_, payload) ← queryPath ctx {
        outDir?, fromQ := (getOptStr args "from").getD "", toQ,
        mustQs := getStrArray args "mustVisit",
        avoidQs := getStrArray args "avoidStates",
        avoidActions := getStrArray args "avoidActions"
      }
      pure { value := payload }
  | "analyze_topology" =>
      let topo ← queryTopology ctx outDir? ((getOptStr args "start").getD "")
      pure { value := toJson topo }
  | "get_screen" =>
      let query ← match getOptStr args "stateId" with
        | some s => pure s | none => throw (IO.userError "Missing required `stateId`")
      let includeImg := getBoolD args "includeImage" true
      let det ← queryScreen ctx outDir? query includeImg
      let metaObj := Json.mkObj [
        ("state", toJson det.state),
        ("incomingTransitions", toJson det.incoming),
        ("outgoingTransitions", toJson det.outgoing),
        ("screenshotPath", match det.screenshotPath with | some p => toJson p | none => Json.null),
        ("textCapture", match det.textCapture with | some t => toJson t | none => Json.null)
      ]
      let images : Array ImageAttachment :=
        match det.screenshotBase64 with
        | some b64 => #[{ data := b64, mimeType := "image/png" }]
        | none => #[]
      pure { value := metaObj, images := images }
  | "audit_coverage" =>
      let report ← queryCoverage ctx outDir? srcDir? ((getOptStr args "platform").getD "web")
      pure { value := report }
  | "link_code" =>
      let (_, linkRep) ← queryCodeLinks ctx outDir? srcDir? true
      pure { value := toJson linkRep }
  | "analyze_code" =>
      let srcDir ← resolveSourceDir ctx srcDir?
      let mode := (getOptStr args "mode").getD "code"
      let level := getNatD args "level" 0
      let focus? := getOptStr args "focusId"
      let fmt := (getOptStr args "format").getD "mermaid"
      let ir ← getOrAnalyzeIr ctx srcDir
      if fmt == "ir" then pure { value := toJson ir }
      else pure { value := toJson (emitMermaid ir level focus? mode).code }
  | "discover_code_flows" =>
      let opts : FlowDiscoveryOptions := {
        focusSymbol? := getOptStr args "focusSymbol"
        maxCallDepth := getNatD args "maxCallDepth" 6
        maxNodes := getNatD args "maxNodes" 300
        maxPaths := getNatD args "maxPaths" 24
      }
      let report ←
        match srcDir? with
        | some _ => queryCodeFlows ctx srcDir? opts
        | none =>
            match ← ctx.activeSourceDir.get with
            | some _ => queryCodeFlows ctx none opts
            | none =>
                let outDir ← resolveOutDir ctx outDir?
                match ← queryCodeFlowsFromOutDir ctx outDir opts with
                | some r => pure r
                | none => throw (IO.userError "Missing required `sourceDir` (or explore with `--platform code` / `--source` first)")
      let fmt := (getOptStr args "format").getD "json"
      if fmt == "mermaid" then
        pure { value := toJson (emitAlgorithmMermaid report opts.maxNodes) }
      else if fmt == "both" then
        pure { value := Json.mkObj [
          ("report", toJson report),
          ("mermaid", toJson (emitAlgorithmMermaid report opts.maxNodes))
        ] }
      else
        pure { value := toJson report }
  | "get_screen_code" =>
      let outDir ← resolveOutDir ctx outDir?
      let (_, linkRep) ← queryCodeLinks ctx outDir? srcDir? false
      match getOptStr args "stateId" with
      | some sid =>
          let bundle ← loadGraphBundle outDir
          let resolved := resolveOrKeep bundle.states sid
          match linkRep.links.find? (fun l => l.stateId == resolved) with
          | some lnk => pure { value := toJson lnk }
          | none => throw (IO.userError s!"Screen {sid} not found")
      | none => pure { value := toJson linkRep }
  | "get_code_impact" =>
      let impact ← queryCodeImpact ctx outDir? srcDir? (getStrArray args "changedPaths")
      pure { value := toJson impact }
  | "get_qa_checklist" =>
      let outDir ← resolveOutDir ctx outDir?
      let j ← readContainedJson outDir "qa-report.json"
      let platform := (j.getObjVal? "platform").bind Json.getStr? |>.toOption |>.getD "web"
      -- The coverage of the report covers the source that the run was given, which may be none
      let active? ← ctx.activeSourceDir.get
      match srcDir?.orElse (fun _ => active?.map (·.toString)) with
      | some src =>
          let audit ← queryCoverage ctx outDir? (some src) platform
          pure { value := (j.setObjVal! "coverage" audit).setObjVal! "coverageSource" (toJson src) }
      | none =>
          let note := "the source the run was given, if any; pass sourceDir to check against the routes in your code"
          pure { value := j.setObjVal! "coverageSource" (toJson note) }
  | "list_screens" =>
      let outDir ← resolveOutDir ctx outDir?
      let j ← readContainedJson outDir "manifest.json"
      pure { value := j }
  | "get_inventory" =>
      let srcDir ← resolveSourceDir ctx srcDir?
      let plat := (getOptStr args "platform").getD "web"
      let all ← extractStaticInventory srcDir
      pure { value := toJson (filterInventoryForPlatform all plat) }
  | "crawl_site" =>
      let url ← match getOptStr args "url" with
        | some s => pure s | none => throw (IO.userError "Missing required `url`")
      let outDir ← resolveOutDir ctx outDir?
      let summary ← runExplore ctx {
        target := url, outDir, sourceDir? := srcDir?.map System.FilePath.mk, platform := "web",
        maxDepth := getNatD args "maxDepth" 3,
        maxStates := getNatD args "maxPages" 50,
        maxSteps := getNatD args "maxSteps" 120,
        samples := getNatD args "samples" 2,
        templateDedup := true, quiet := true,
        session? := getOptStr args "session", cdp? := getOptStr args "cdp"
        web := ← webOptionsOf args, exclude := getStrArray args "exclude", resetCmd? := getOptStr args "resetCmd"
      }
      pure { value := Json.mkObj [
        ("outDir", toJson summary.outDir.toString), ("platform", toJson "web"),
        ("discoveredCount", toJson summary.discoveredCount), ("transitionCount", toJson summary.transitionCount),
        ("stepsExecuted", toJson summary.stepsExecuted), ("errorCount", toJson summary.errorCount),
        ("warnings", toJson summary.warnings),
        ("complete", toJson summary.complete), ("budgetExhausted", toJson summary.budgetExhausted),
        ("failedSteps", toJson summary.failedSteps),
        ("mappedScreens", toJson summary.mappedScreens), ("orphanComponents", toJson summary.orphanComponents)
      ] }
  | "record_flow" =>
      let parseMockRoutes : List MockRouteRule :=
        match (args.getObjVal? "mockRoutes").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap fun item =>
            match (item.getObjVal? "urlPattern").bind Json.getStr? with
            | .ok pat =>
                some {
                  urlPattern := pat
                  abort := (item.getObjVal? "abort").bind Json.getBool? |>.toOption |>.getD false
                  body := (item.getObjVal? "body").bind Json.getStr? |>.toOption
                }
            | .error _ => none
        | .error _ => []
      let steps ← IO.ofExcept (parseWrittenSteps args "steps")
      let platform := (getOptStr args "platform").getD "web"
      let persona? : Option PersonaSpec ←
        match args.getObjVal? "persona" with
        | .ok .null | .error _ => pure none
        | .ok pj => match fromJson? pj with
          | .ok p => pure (some p)
          | .error e => throw (IO.userError s!"Invalid persona: {e}")
      let outPath := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-trace")
      let (payload, stripB64?) ← runRecordFlow ctx {
        target := (getOptStr args "target").getD ""
        outDir := outPath
        workspaceDir? := getOptStr args "workspaceDir"
        sourceDir? := srcDir?
        platform := (getOptStr args "platform").getD "web"
        fromQ? := getOptStr args "from"
        toQ? := getOptStr args "to"
        mustQs := getStrArray args "mustVisit"
        avoidQs := getStrArray args "avoidStates"
        steps
        video := getBoolD args "video" true
        fps := getNatD args "fps" 30
        cursor := getBoolD args "cursor" true
        slowMo? := getOptStr args "slowMo"
        filmstrip := getBoolD args "filmstrip" true
        filmstripFrames := getNatD args "filmstripFrames" 6
        clipSteps := getBoolD args "clipSteps" true
        har := getBoolD args "har" true
        motionTelemetry := getBoolD args "motionTelemetry" true
        playbackRate? := getOptStr args "playbackRate"
        reducedMotion := getBoolD args "reducedMotion" false
        checkReducedMotion := getBoolD args "checkReducedMotion" false
        offline := getBoolD args "offline" false
        mockRoutes := parseMockRoutes
        settleMs := getNatD args "settleMs" 300
        session? := getOptStr args "session"
        cdp? := getOptStr args "cdp"
        iosUdid? := getOptStr args "iosUdid"
        androidSerial? := getOptStr args "androidSerial"
        runeBin? := getOptStr args "runeBin"
        scene? := getOptStr args "scene"
        persona?
        baselineTraceDir? := (getOptStr args "baselineTraceDir").map System.FilePath.mk
        theme := (getOptStr args "theme").getD "dark", size := (getOptStr args "size").getD "1280x800"
        web := ← (if platform == "desktop" then pure {} else webOptionsOf args)
      }
      let images : Array ImageAttachment :=
        match stripB64? with
        | some b64 => #[{ data := b64, mimeType := "image/png" }]
        | none => #[]
      pure { value := payload, images := images }
  | "record_start" =>
      let res ← runRecordStart ctx {
        target := (getOptStr args "target").getD ""
        outDir := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-trace")
        platform := (getOptStr args "platform").getD "web"
        fps := getNatD args "fps" 30
        cursor := getBoolD args "cursor" true
        video := getBoolD args "video" true
        har := getBoolD args "har" true
        slowMo? := getOptStr args "slowMo"
        playbackRate? := getOptStr args "playbackRate"
        reducedMotion := getBoolD args "reducedMotion" false
        offline := getBoolD args "offline" false
        session? := getOptStr args "session"
        cdp? := getOptStr args "cdp"
        iosUdid? := getOptStr args "iosUdid"
        androidSerial? := getOptStr args "androidSerial"
      }
      pure { value := res }
  | "record_mark" =>
      let label ← match getOptStr args "label" with
        | some s => pure s | none => throw (IO.userError "Missing required `label`")
      let act? : Option Action ← match args.getObjVal? "action" with
        | .ok .null | .error _ => pure none
        | .ok aj => some <$> IO.ofExcept (parseWrittenStep aj)
      let settle := getNatD args "settleMs" 150
      let mk ← runRecordMark ctx label act? settle
      pure { value := mk }
  | "record_stop" =>
      let (payload, stripB64?) ← runRecordStop ctx ((getOptStr args "baselineTraceDir").map System.FilePath.mk)
      let images : Array ImageAttachment :=
        match stripB64? with
        | some b64 => #[{ data := b64, mimeType := "image/png" }]
        | none => #[]
      pure { value := payload, images := images }
  | "inspect_trace" =>
      let res ← queryTrace ctx {
        traceDir? := (getOptStr args "traceDir").orElse (fun _ => outDir?)
        sectionName := (getOptStr args "section").getD "summary"
        status? := getOptStr args "status"
        method? := getOptStr args "method"
        url? := getOptStr args "url"
        failedOnly := getBoolD args "failedOnly" false
        level? := getOptStr args "level"
        text? := getOptStr args "text"
        stepIndex? := getNatOpt args "stepIndex"
        limit := getNatD args "limit" 100
      }
      pure { value := res }
  | "extract_frames" =>
      let targetPath ← match getOptStr args "traceDir" with
        | some s => pure (System.FilePath.mk s)
        | none => resolveTraceTargetDir ctx none
      let extr ← extractTraceFrames targetPath none
        (getNatOpt args "atMs")
        (getNatOpt args "startMs")
        (getNatOpt args "endMs")
        (getNatOpt args "stepIndex")
        (getNatD args "frames" 6)
        (getNatD args "cols" 3)
      let metaObj := Json.mkObj [
        ("imagePath", toJson extr.imagePath.toString),
        ("mode", toJson extr.mode)
      ]
      pure { value := metaObj, images := #[{ data := extr.imageBase64, mimeType := "image/png" }] }
  | "compare_motion" =>
      let bDir ← match getOptStr args "beforeTraceDir" with
        | some s => pure (System.FilePath.mk s)
        | none => throw (IO.userError "Missing required `beforeTraceDir`")
      let aDir ← match getOptStr args "afterTraceDir" with
        | some s => pure (System.FilePath.mk s)
        | none => throw (IO.userError "Missing required `afterTraceDir`")
      let oDir ← match getOptStr args "outputDir" with
        | some s => pure (System.FilePath.mk s)
        | none => throw (IO.userError "Missing required `outputDir`")
      let (rep, stripB64?) ← compareMotionTraces bDir aDir oDir (getNatOpt args "stepIndex")
      let images : Array ImageAttachment :=
        match stripB64? with
        | some b64 => #[{ data := b64, mimeType := "image/png" }]
        | none => #[]
      pure { value := rep, images := images }
  | "assert_trace" =>
      let bDir ← match getOptStr args "baselineTraceDir" with
        | some s => pure (System.FilePath.mk s)
        | none => throw (IO.userError "Missing required `baselineTraceDir`")
      let cDir ← match getOptStr args "currentTraceDir" with
        | some s => pure (System.FilePath.mk s)
        | none => resolveTraceTargetDir ctx none
      let slowMs := getNatD args "slowThresholdMs" 1500
      let diff ← queryAssertTrace bDir cDir slowMs
      pure { value := toJson diff }
  | "explore_personas" =>
      let target ← match getOptStr args "target" with
        | some s => pure s | none => throw (IO.userError "Missing required `target`")
      let outDir := System.FilePath.mk ((getOptStr args "outputDir").getD "flowshot-personas")
      let personas : List PersonaSpec ←
        match getOptStr args "personasFile" with
        | some pf => loadPersonasFile (System.FilePath.mk pf)
        | none =>
            match (args.getObjVal? "personas").bind Json.getArr? with
            | .ok arr => arr.toList.mapM fun item =>
                match fromJson? item with
                | .ok p => pure p
                | .error e => throw (IO.userError s!"Invalid PersonaSpec: {e}")
            | .error _ => throw (IO.userError "Provide either `personas` array or `personasFile`")
      let matrix ← runExplorePersonas ctx target personas outDir
        ((getOptStr args "platform").getD "web")
        (srcDir?.map System.FilePath.mk)
        (getNatD args "maxDepth" 2)
        (getNatD args "maxStates" 35)
        (getNatD args "maxSteps" 60)
        (getOptStr args "cdp") true (← webOptionsOf args) (getStrArray args "exclude")
      pure { value := toJson matrix }
  | "diff_personas" =>
      let entries : List (PersonaSpec × System.FilePath) ←
        match (args.getObjVal? "personas").bind Json.getArr? with
        | .ok arr => arr.toList.mapM fun item => do
            let sp ← match fromJson? item with
              | .ok p => pure p
              | .error e => throw (IO.userError s!"Invalid persona entry: {e}")
            let dirStr ← match (item.getObjVal? "outputDir").bind Json.getStr? with
              | .ok d => pure d
              | .error _ => throw (IO.userError s!"Persona `{sp.id}` missing `outputDir`")
            pure (sp, System.FilePath.mk dirStr)
        | .error _ => throw (IO.userError "Missing required `personas` array")
      let matrix ← diffExploredPersonas entries ((getOptStr args "target").getD "") ((getOptStr args "platform").getD "web")
      pure { value := toJson matrix }
  | "explore_app" =>
      let target ← match getOptStr args "target" with
        | some s => pure s | none => throw (IO.userError "Missing required `target`")
      let outDir ← resolveOutDir ctx outDir?
      let summary ← runExplore ctx {
        target, outDir, sourceDir? := srcDir?.map System.FilePath.mk,
        platform := (getOptStr args "platform").getD "web",
        maxDepth := getNatD args "maxDepth" 2,
        maxStates := getNatD args "maxStates" 45,
        maxSteps := getNatD args "maxSteps" 80,
        quiet := true,
        session? := getOptStr args "session", cdp? := getOptStr args "cdp",
        runeBin? := getOptStr args "runeBin", scene? := getOptStr args "scene",
        theme := (getOptStr args "theme").getD "dark", size := (getOptStr args "size").getD "1280x800",
        iosUdid? := getOptStr args "iosUdid", androidSerial? := getOptStr args "androidSerial",
        driverCmd? := getOptStr args "driverCmd", driverArgs := (getStrArray args "driverArgs").toArray,
        extraArgs := (getStrArray args "extraArgs").toArray, wsMessages := getStrArray args "wsMessages",
        seedFile? := (getOptStr args "seedFile").map System.FilePath.mk,
        focusSymbol? := getOptStr args "focusSymbol"
        web := ← (if getOptStr args "platform" == some "desktop" then pure {} else webOptionsOf args)
        exclude := getStrArray args "exclude", resetCmd? := getOptStr args "resetCmd"
      }
      pure { value := Json.mkObj [
        ("outDir", toJson summary.outDir.toString), ("platform", toJson summary.platform),
        ("discoveredCount", toJson summary.discoveredCount), ("transitionCount", toJson summary.transitionCount),
        ("stepsExecuted", toJson summary.stepsExecuted), ("errorCount", toJson summary.errorCount),
        ("warnings", toJson summary.warnings),
        ("complete", toJson summary.complete), ("budgetExhausted", toJson summary.budgetExhausted),
        ("failedSteps", toJson summary.failedSteps),
        ("mappedScreens", toJson summary.mappedScreens), ("orphanComponents", toJson summary.orphanComponents)
      ] }
  | other => throw (IO.userError s!"Unknown operation: {other}")

end Flowshot.CodeMode
