import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Trace
import Flowshot.Codeflow
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Net
import Flowshot.Runtime.Driver
import Flowshot.Runtime.Cdp
import Flowshot.Runtime.Media
import Flowshot.Runtime.NativeRecorder

namespace Flowshot.Runtime.Record

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Trace
open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Net
open Flowshot.Runtime.Driver
open Flowshot.Runtime.Cdp
open Flowshot.Runtime.Media
open Flowshot.Runtime.NativeRecorder

structure MockRouteRule where
  urlPattern : String
  abort : Bool := false
  body : Option String := none
  deriving Repr, BEq, Inhabited

structure RecordRequest where
  target : String
  outDir : System.FilePath := "flowshot-trace"
  platform : String := "web"
  steps : List Action := []
  stepStates : List (String × String) := []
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
  bootstrap? : Option WebBootstrapConfig := none
  iosUdid? : Option String := none
  androidSerial? : Option String := none
  runeBin? : Option String := none
  scene? : Option String := none
  theme : String := "dark"
  size : String := "1280x800"
  web : WebOptions := {}
  linkedFiles : List String := []
  baselineTraceDir? : Option System.FilePath := none
  deriving Repr, Inhabited

structure LiveRecording where
  id : String
  platform : String
  target : String
  outDir : System.FilePath
  createdAt : String
  startMonoMs : Nat
  fps : Nat
  cursor : Bool
  video : Bool
  har : Bool
  slowMo? : Option String
  filmstrip : Bool
  filmstripFrames : Nat
  playbackRate : String
  reducedMotion : Bool
  cdp? : Option CdpSession
  framesDir? : Option System.FilePath
  mockRoutes : List MockRouteRule
  offline : Bool
  videoPath : System.FilePath
  harPath : System.FilePath
  nativeHandle? : Option NativeRecordingHandle := none
  steps : IO.Ref (Array StepMarker)
  stepConsole : IO.Ref (Array ConsoleEntry)
  stepNetwork : IO.Ref (Array NetworkEntry)
  linkedFiles : List String := []

private def writeJsonLines [ToJson α] (path : System.FilePath) (items : List α) : IO Unit := do
  let lines := items.map (fun x => (toJson x).compress)
  IO.FS.writeFile path (if lines.isEmpty then "" else String.intercalate "\n" lines ++ "\n")

/-- Resolve `trace.json` inside either `dir/trace.json` or `dir/trace/trace.json`. -/
def resolveTraceDir (dir : System.FilePath) : IO System.FilePath := do
  if ← (dir / "trace.json").pathExists then pure dir
  else if ← (dir / "trace" / "trace.json").pathExists then pure (dir / "trace")
  else pure dir

/-- Load a persisted `TraceBundle` from `trace.json`. -/
def loadTraceBundle (dir : System.FilePath) : IO TraceBundle := do
  let tDir ← resolveTraceDir dir
  let p := tDir / "trace.json"
  if !(← p.pathExists) then
    throw (IO.userError s!"No trace.json found in {dir}")
  let raw ← IO.FS.readFile p
  match Json.parse raw with
  | .error e => throw (IO.userError s!"Invalid trace.json: {e}")
  | .ok j =>
      match fromJson? j with
      | .ok b => pure b
      | .error e => throw (IO.userError s!"Failed to decode TraceBundle: {e}")

/-- Persist a complete `TraceBundle` directory: `trace.json`, `console.jsonl`, `network.jsonl`,
    `network.har`, `motion.json`, `motion-audit.json`, `bug-bundles/*.json`, and optional `regression-diff.json`. -/
def saveTraceBundle (outDir : System.FilePath) (bundle : TraceBundle)
    (motionAudit : MotionAuditReport) (bugBundles : List BugBundle)
    (regression? : Option RegressionDiff := none) : IO Unit := do
  IO.FS.createDirAll outDir
  IO.FS.writeFile (outDir / "trace.json") (toJson bundle).pretty
  writeJsonLines (outDir / "console.jsonl") bundle.console
  writeJsonLines (outDir / "network.jsonl") bundle.network
  IO.FS.writeFile (outDir / "motion.json") (toJson bundle.motion).pretty
  IO.FS.writeFile (outDir / "motion-audit.json") (toJson motionAudit).pretty
  -- Always write secret-redacted HAR 1.2 from verified `buildHarJson` (never raw unredacted browser HAR!)
  IO.FS.writeFile (outDir / "network.har") (buildHarJson bundle).pretty
  if !bugBundles.isEmpty then
    let bugsDir := outDir / "bug-bundles"
    IO.FS.createDirAll bugsDir
    for bb in bugBundles do
      IO.FS.writeFile (bugsDir / (bb.id ++ ".json")) (toJson bb).pretty
  if let some reg := regression? then
    IO.FS.writeFile (outDir / "regression-diff.json") (toJson reg).pretty

/-- Convert recorder mock-route rules into the pure-CDP `Fetch` interception routes. -/
private def toCdpMockRoutes (rules : List MockRouteRule) : List MockRoute :=
  rules.map fun r => { urlPattern := r.urlPattern, abort := r.abort, body := r.body }

/-- Scale a wall-clock millisecond timestamp into the actual screencast video duration
    (Chrome screencasts only emit frames on repaint, so video duration can be shorter than wall-clock). -/
private def mapWallToVideoMs (tWallMs traceDurMs videoDurMs : Nat) : Nat :=
  let maxSafe := if videoDurMs > 40 then videoDurMs - 40 else 0
  if videoDurMs == 0 then 0
  else if traceDurMs > videoDurMs && traceDurMs > 0 then
    min maxSafe ((tWallMs * videoDurMs) / traceDurMs)
  else
    min maxSafe tWallMs

private def finalizeMediaArtifacts (outDir : System.FilePath) (videoPath? : Option System.FilePath)
    (steps : List StepMarker) (traceDurationMs : Nat) (slowMo? : Option String) (wantFilmstrip : Bool)
    (filmstripFrames : Nat) (clipSteps : Bool) :
    IO (Option String × Option String × Option String × List (Nat × String)) := do
  match videoPath? with
  | none => pure (none, none, none, [])
  | some vp =>
      if !(← vp.pathExists) then return (none, none, none, [])
      let hasFf ← checkFfmpeg
      let mut slowRel? : Option String := none
      let mut stripRel? : Option String := none
      let mut clips : Array (Nat × String) := #[]
      if hasFf then
        let vidDurMs := (← probeDurationMs vp).getD traceDurationMs
        if let some smFactor := slowMo? then
          let smPath := outDir / "media" / "slowmo.mp4"
          if ← exportSlowMo vp smPath smFactor then
            slowRel? := some "media/slowmo.mp4"
        if wantFilmstrip then
          let fsPath := outDir / "media" / "filmstrip.png"
          if !(← fsPath.pathExists) then
            if ← extractFilmstrip vp fsPath none none filmstripFrames 3 then
              stripRel? := some "media/filmstrip.png"
          else
            stripRel? := some "media/filmstrip.png"
        if clipSteps && !steps.isEmpty && vidDurMs >= 100 then
          let clipsDir := outDir / "media" / "clips"
          IO.FS.createDirAll clipsDir
          for st in steps.take 16 do
            let vStart := mapWallToVideoMs st.tStartMs traceDurationMs vidDurMs
            let vEndRaw := mapWallToVideoMs st.tEndMs traceDurationMs vidDurMs
            let clipStart := if vStart > 100 then vStart - 100 else 0
            let clipEnd := min vidDurMs (max (clipStart + 200) (vEndRaw + 200))
            let clipName := s!"step-{st.stepIndex}.mp4"
            let clipPath := clipsDir / clipName
            if ← clipVideo vp clipPath clipStart clipEnd then
              clips := clips.push (st.stepIndex, s!"media/clips/{clipName}")
      pure (some "media/recording.mp4", slowRel?, stripRel?, clips.toList)

/-- Execute a single action step inside an active CDP browser session. -/
private def performRecordActionCdp (cdp : CdpSession) (act : Action) : IO Unit := do
  let ensureProbe : IO Unit := do
    let _ ← try cdp.evalString motionAndWsProbeInitJs catch _ => pure ""
  match act.kind with
  | "navigate" =>
      cdp.navigate act.target
      waitForPageSettleCdp cdp
      ensureProbe
  | "reload" =>
      -- Offline, the page comes back only when a service worker answers for it
      let _ ← cdp.call "Page.reload"
      IO.sleep 150
      waitForPageSettleCdp cdp
      if (← cdp.evalString "location.href").startsWith "chrome-error:" then
        throw (IO.userError "the page did not load again (offline without a service worker, or the server is gone)")
      ensureProbe
  | "offline" => cdp.setOffline true
  | "online" => cdp.setOffline false
  | "wait" =>
      let ms := act.target.toNat?.getD (act.value.bind String.toNat? |>.getD 300)
      IO.sleep ms.toUInt32
  | "press" => cdp.pressKey act.target
  | "fill" => fillByTarget cdp act.target (act.value.getD "")
  | "hover" => cdp.hoverSelector act.target
  | "scroll" =>
      let dir := if act.target.isEmpty then "down" else act.target
      let px := (act.value.getD "400").toNat?.getD 400
      cdp.scroll dir px
  | "scroll_reveal" =>
      let _ ← cdp.evalString scrollRevealJs
  | "mark" => pure ()
  | "submit_form" =>
      let out ← evalActionWithRetry cdp (submitFormByTargetJs act.target "{}")
      if out.startsWith "ERR:" then
        throw (IO.userError s!"submit_form failed for {act.target}: {out.trimAscii}")
      waitForPageSettleCdp cdp 8
  | _ => clickByTarget cdp act.target

-- ============================================================================
-- 1. Live Interactive / Session Recording (`record_start` / `record_mark` / `record_stop`)
-- ============================================================================

def startLiveRecording (req : RecordRequest) : IO LiveRecording := do
  IO.FS.createDirAll (req.outDir / "media")
  let createdAt ← nowIsoUtc
  let startMonoMs ← IO.monoMsNow
  let recId := (fnv1a64Hex (req.target ++ ":" ++ createdAt ++ ":" ++ toString startMonoMs) |>.take 10).toString
  let videoPath := req.outDir / "media" / "recording.mp4"
  let harPath := req.outDir / "network.har"
  let stepsRef ← IO.mkRef (#[] : Array StepMarker)
  let stepConRef ← IO.mkRef (#[] : Array ConsoleEntry)
  let stepNetRef ← IO.mkRef (#[] : Array NetworkEntry)

  if req.platform == "ios" || req.platform == "android" || (req.platform == "mobile" && (req.iosUdid?.isSome || req.androidSerial?.isSome)) then
    match ← startNativeCapture req.platform videoPath req.iosUdid? req.androidSerial? with
    | .error err => throw (IO.userError err)
    | .ok handle =>
        return {
          id := recId, platform := handle.platform, target := req.target, outDir := req.outDir,
          createdAt, startMonoMs, fps := req.fps, cursor := false, video := req.video,
          har := false, slowMo? := req.slowMo?, filmstrip := req.filmstrip,
          filmstripFrames := req.filmstripFrames, playbackRate := "1.0",
          reducedMotion := false, cdp? := none, framesDir? := none,
          mockRoutes := [], offline := false, videoPath, harPath,
          nativeHandle? := some handle, steps := stepsRef,
          stepConsole := stepConRef, stepNetwork := stepNetRef, linkedFiles := req.linkedFiles
        }

  -- Web / Electron live recording over one native CDP session. Without `--session` the
  -- recording runs in an ephemeral Chromium profile that is removed again on close.
  let validRate? := req.playbackRate?.bind fun pr =>
    if (parseValidPlaybackRate pr).isSome then some pr else none
  let framesDir := req.outDir / "media" / "frames"
  let cdp ← CdpSession.open req.session? req.cdp? req.web.viewportWidth req.web.viewportHeight
  try
    -- Persist the Motion/WS telemetry probe across full page navigations, then bootstrap
    -- persona auth (storage state / headers / cookies / login steps) before any reset.
    cdp.addInitScript motionAndWsProbeInitJs
    applyWebOptions cdp { req.web with reducedMotion := req.reducedMotion || req.web.reducedMotion }
    if let some boot := req.bootstrap? then
      applyWebBootstrap cdp req.target boot
    if req.offline then
      cdp.setOffline true
    if !req.mockRoutes.isEmpty then
      cdp.setMockRoutes (toCdpMockRoutes req.mockRoutes)
    cdp.clearBuffers
    if !req.target.isEmpty then
      cdp.navigate req.target
      waitForPageSettleCdp cdp
    if req.motionTelemetry then
      -- Idempotent: the probe returns 'ALREADY' if `window.__flowshotTrace` exists
      let _ ← try cdp.evalString motionAndWsProbeInitJs catch _ => pure ""
      pure ()
    if let some pr := validRate? then
      let _ ← cdp.setAnimationPlaybackRate pr
      pure ()
    -- CDP screencast captures repaints as JPEG frames; the cursor is not rendered headlessly.
    if req.video then
      cdp.startScreencast framesDir (max 1 (min req.fps 60))
    pure {
      id := recId, platform := req.platform, target := req.target, outDir := req.outDir,
      createdAt, startMonoMs, fps := req.fps, cursor := req.cursor, video := req.video,
      har := req.har, slowMo? := req.slowMo?, filmstrip := req.filmstrip,
      filmstripFrames := req.filmstripFrames, playbackRate := validRate?.getD "1.0",
      reducedMotion := req.reducedMotion,
      cdp? := some cdp, framesDir? := (if req.video then some framesDir else none),
      mockRoutes := req.mockRoutes, offline := req.offline,
      videoPath, harPath, nativeHandle? := none, steps := stepsRef,
      stepConsole := stepConRef, stepNetwork := stepNetRef, linkedFiles := req.linkedFiles
    }
  catch err =>
    -- Roll back the whole session so no browser process, route, or emulation state leaks
    try cdp.close catch _ => pure ()
    throw err

def markLiveRecording (liveRec : LiveRecording) (label : String) (action? : Option Action := none)
    (settleMs : Nat := 150) (fromState : String := "") (toState : String := "") : IO StepMarker := do
  let cur ← liveRec.steps.get
  let idx := cur.size
  let tStart := (← IO.monoMsNow) - liveRec.startMonoMs
  -- Only web/Electron recordings have a CDP session; native captures feed OS logs in later.
  if let some cdp := liveRec.cdp? then
    -- Flush any pre-step ambient console/network logs before starting this step window
    let preCon ← cdp.drainConsole true
    let preNet ← cdp.drainNetwork true true
    for c in preCon do liveRec.stepConsole.modify (·.push c)
    for n in preNet do liveRec.stepNetwork.modify (·.push n)
    if let some act := action? then
      performRecordActionCdp cdp act
    if settleMs > 0 then
      IO.sleep settleMs.toUInt32
    let tEnd := (← IO.monoMsNow) - liveRec.startMonoMs
    -- Harvest and causally stamp console & network events emitted during this step window
    let stepCon ← cdp.drainConsole true
    let stepNet ← cdp.drainNetwork true true
    for c in stepCon do liveRec.stepConsole.modify (·.push { c with stepIndex := some idx })
    for n in stepNet do liveRec.stepNetwork.modify (·.push { n with stepIndex := some idx })
    let marker : StepMarker := {
      stepIndex := idx, action := action?.getD { kind := "mark", role := "mark", name := label, target := label },
      label, fromState, toState, tStartMs := tStart, tEndMs := tEnd
    }
    liveRec.steps.modify (·.push marker)
    pure marker
  else
    let act := action?.getD { kind := "mark", role := "mark", name := label, target := label }
    let marker : StepMarker := {
      stepIndex := idx, action := act, label, fromState, toState, tStartMs := tStart, tEndMs := tStart
    }
    liveRec.steps.modify (·.push marker)
    pure marker

def stopLiveRecording (liveRec : LiveRecording) (baselineTraceDir? : Option System.FilePath := none) :
    IO (TraceBundle × MotionAuditReport × List BugBundle × Option RegressionDiff) := do
  let durationMs := (← IO.monoMsNow) - liveRec.startMonoMs
  let steps := (← liveRec.steps.get).toList

  let mut videoFile? : Option System.FilePath := none
  let mut cdpStrip := false
  let mut consoleEntries : List ConsoleEntry := (← liveRec.stepConsole.get).toList
  let mut networkEntries : List NetworkEntry := (← liveRec.stepNetwork.get).toList
  let mut motionSamples : List MotionSample := []

  match liveRec.nativeHandle? with
  | some nh =>
      let (vid?, osLogs) ← stopNativeCapture nh
      videoFile? := vid?
      consoleEntries := consoleEntries ++ osLogs
  | none =>
      let cleanup : IO Unit := do
        -- Remove the temporary screencast frames directory (frames live inside the MP4/filmstrip now)
        if let some fDir := liveRec.framesDir? then
          try
            if ← fDir.pathExists then IO.FS.removeDirAll fDir
          catch _ => pure ()
        if let some cdp := liveRec.cdp? then
          try cdp.close catch _ => pure ()
      try
        if let some cdp := liveRec.cdp? then
          let restoreEmulation : IO Unit := do
            -- Restore emulation state when attached to an external (--cdp) browser
            if !cdp.ownsBrowser then
              try
                if liveRec.offline then cdp.setOffline false
                if !liveRec.mockRoutes.isEmpty then cdp.clearMockRoutes
                if liveRec.reducedMotion then cdp.setMediaPreferences false
                if liveRec.playbackRate != "1.0" then
                  let _ ← cdp.setAnimationPlaybackRate "1.0"
                pure ()
              catch _ => pure ()
          let mut frames : List ScreencastFrame := []
          if liveRec.video then
            frames ← cdp.stopScreencast
            if frames.isEmpty then
              -- Static pages can emit zero screencast frames: capture a fallback JPEG so the
              -- MP4 / filmstrip pipeline still has at least one frame to work with.
              if let some fDir := liveRec.framesDir? then
                let fPath := fDir / "frame-000000.jpg"
                if ← cdp.captureJpeg fPath then
                  frames := [{ tMs := durationMs, path := fPath }]
          let tailCon ← cdp.drainConsole true
          let tailNet ← cdp.drainNetwork true true
          let (mSamples, wsEntries) ← harvestMotionAndWsProbeCdp cdp
          consoleEntries := consoleEntries ++ tailCon
          networkEntries := networkEntries ++ tailNet ++ wsEntries
          motionSamples := mSamples
          -- Encode the MP4 before teardown; the pure-CDP canvas filmstrip fallback must run
          -- while the session is still connected.
          if !frames.isEmpty then
            if ← screencastFramesToVideo (frames.map fun f => (f.tMs, f.path)) liveRec.videoPath liveRec.fps then
              videoFile? := some liveRec.videoPath
          if videoFile?.isNone && liveRec.filmstrip && !frames.isEmpty then
            if ← cdp.renderFilmstripFromFrames frames (liveRec.outDir / "media" / "filmstrip.png")
                liveRec.filmstripFrames 3 then
              cdpStrip := true
          restoreEmulation
      catch e =>
        cleanup
        throw e
      cleanup

  let attrConsole := attributeConsole steps consoleEntries
  let attrNetwork := attributeNetwork steps networkEntries
  let attrMotion := attributeMotion steps motionSamples
  let (vidRel?, slowRel?, stripRel?, clips) ←
    finalizeMediaArtifacts liveRec.outDir videoFile? steps durationMs liveRec.slowMo? liveRec.filmstrip liveRec.filmstripFrames true
  -- Report the pure-CDP canvas filmstrip even when ffmpeg produced no MP4
  let stripRel? := if stripRel?.isNone && cdpStrip then some "media/filmstrip.png" else stripRel?

  let baseBundle : TraceBundle := {
    id := liveRec.id, platform := liveRec.platform, target := liveRec.target,
    createdAt := liveRec.createdAt, durationMs, fps := liveRec.fps,
    playbackRate := liveRec.playbackRate, reducedMotion := liveRec.reducedMotion,
    videoPath := vidRel?, slowMoPath := slowRel?, filmstripPath := stripRel?,
    harPath := if liveRec.har then some "network.har" else none,
    stepClips := clips, steps, console := attrConsole, network := attrNetwork, motion := attrMotion
  }
  let anomalies := detectTraceAnomalies baseBundle 1500 liveRec.linkedFiles
  let finalBundle := { baseBundle with anomalies }
  let motionAudit := auditMotion finalBundle.motion none
  let replayActs := steps.map (·.action)
  let bugs := buildBugBundles finalBundle replayActs liveRec.linkedFiles
  let reg? ← match baselineTraceDir? with
    | some bDir =>
        try
          let base ← loadTraceBundle bDir
          pure (some (diffTracesForRegression base finalBundle))
        catch _ => pure none
    | none => pure none
  saveTraceBundle liveRec.outDir finalBundle motionAudit bugs reg?
  pure (finalBundle, motionAudit, bugs, reg?)

-- ============================================================================
-- 2. One-Shot Deterministic Flow / Path Recording (`record_flow`)
-- ============================================================================

/-- Record an Anomaly Rune desktop scene & action sequence using Rune's native
    `--video OUT.mp4 --fps N --duration auto --pointer --strip OUT.png --trace OUT.jsonl --script FILE.json`
    (with `--prefer reduce-motion` when requested, falling back to PNG frame stitching if needed). -/
private def recordRuneFlow (req : RecordRequest) (runeBin : String) :
    IO (TraceBundle × MotionAuditReport × List BugBundle × Option RegressionDiff) := do
  IO.FS.createDirAll (req.outDir / "media")
  let createdAt ← nowIsoUtc
  let t0 ← IO.monoMsNow
  let sceneName := req.scene?.getD req.target
  let vidPath := req.outDir / "media" / "recording.mp4"
  let stripPath := req.outDir / "media" / "filmstrip.png"
  let runeTracePath := req.outDir / "media" / "rune-trace.jsonl"
  let scriptPath := req.outDir / "media" / "rune-script.json"
  let fpsVal := max 1 (min req.fps 60)

  let (scriptJson, _) := buildRuneScriptJson req.steps
  let mut steps : Array StepMarker := #[]
  for (act, idx) in req.steps.zipIdx do
    let (fs, ts) := req.stepStates.getD idx ("", "")
    let tS := 50 + idx * 180
    steps := steps.push {
      stepIndex := idx, action := act, label := act.name, fromState := fs, toState := ts,
      tStartMs := tS, tEndMs := tS + 180
    }

  let durArg := if req.steps.isEmpty then "1.0" else "auto"
  let mut args : Array String := #[
    "--scene", sceneName, "--theme", req.theme, "--size", req.size,
    "--fps", toString fpsVal, "--duration", durArg, "--trace", runeTracePath.toString
  ]
  if req.reducedMotion then
    args := args ++ #["--prefer", "reduce-motion"]
  if req.video then
    args := args ++ #["--video", vidPath.toString]
  if req.filmstrip then
    args := args ++ #["--strip", stripPath.toString, "--cols", "3"]
  if !req.steps.isEmpty then
    IO.FS.writeFile scriptPath scriptJson
    args := args ++ #["--script", scriptPath.toString]

  let (code, _, err) ← runCmd runeBin args
  let mut allConsole : Array ConsoleEntry := #[]
  for ln in err.splitOn "\n" do
    let t := ln.trimAscii.toString
    if !t.isEmpty then
      let lv := if (t.toLower.splitOn "error").length > 1 then "error"
        else if (t.toLower.splitOn "warn").length > 1 then "warn"
        else "info"
      allConsole := allConsole.push { tMs := 0, level := lv, text := redactSecretFields t, sourceUrl := "rune:stderr" }
  if code != 0 then
    allConsole := allConsole.push { tMs := 0, level := "error", text := s!"rune native record exited {code}: {err.trimAscii}", sourceUrl := "rune:stderr" }

  let durationMs := (← IO.monoMsNow) - t0
  let hasVid ← vidPath.pathExists
  let (vidRel?, slowRel?, stripRel?, clips) ←
    finalizeMediaArtifacts req.outDir (if hasVid then some vidPath else none) steps.toList durationMs req.slowMo? req.filmstrip req.filmstripFrames req.clipSteps
  let recId := (fnv1a64Hex (sceneName ++ ":" ++ createdAt) |>.take 10).toString
  let baseBundle : TraceBundle := {
    id := recId, platform := "desktop", target := sceneName,
    createdAt, durationMs, fps := fpsVal, reducedMotion := req.reducedMotion,
    videoPath := vidRel?, slowMoPath := slowRel?, filmstripPath := stripRel?,
    harPath := some "network.har", stepClips := clips,
    steps := steps.toList, console := allConsole.toList
  }
  let anomalies := detectTraceAnomalies baseBundle 1500 req.linkedFiles
  let finalBundle := { baseBundle with anomalies }
  let motionAudit := auditMotion finalBundle.motion none
  let bugs := buildBugBundles finalBundle req.steps req.linkedFiles
  let reg? ← match req.baselineTraceDir? with
    | some bDir =>
        try
          let base ← loadTraceBundle bDir
          pure (some (diffTracesForRegression base finalBundle))
        catch _ => pure none
    | none => pure none
  saveTraceBundle req.outDir finalBundle motionAudit bugs reg?
  pure (finalBundle, motionAudit, bugs, reg?)

/-- The last part of the result names the step that failed, if one did; the recording then ends there.

    Record a complete flow (verified path or explicit action script) end-to-end across
    Web, Electron, iOS, Android, or Rune desktop, outputting a complete `TraceBundle`. -/
def recordFlow (req : RecordRequest) :
    IO (TraceBundle × MotionAuditReport × List BugBundle × Option RegressionDiff × Option String) := do
  if let some rb := req.runeBin? then
    let (bundle, audit, bugs, reg?) ← recordRuneFlow req rb
    return (bundle, audit, bugs, reg?, none)

  let liveRec ← startLiveRecording req
  let failedRef ← IO.mkRef (none : Option String)
  let execErrsRef ← IO.mkRef (#[] : Array ConsoleEntry)
  let (bundle0, _, _, reg?) ←
    try
      if req.steps.isEmpty then
        if req.settleMs > 0 then
          IO.sleep req.settleMs.toUInt32
        else
          pure ()
      else
        for (act, idx) in req.steps.zipIdx do
          let (fs, ts) := req.stepStates.getD idx ("", "")
          try
            let _ ← markLiveRecording liveRec (if act.name.isEmpty then act.target else act.name) (some act) req.settleMs fs ts
            pure ()
          catch err =>
            let tNow := (← IO.monoMsNow) - liveRec.startMonoMs
            execErrsRef.modify (·.push { tMs := tNow, level := "error", text := s!"Step `{act.name}` failed: {err}" })
            -- The steps after a failed one would act on the wrong page, so the recording ends here
            failedRef.set (some s!"step {idx + 1} of {req.steps.length} (`{act.name}`) failed: {err}")
            break
      stopLiveRecording liveRec req.baselineTraceDir?
    catch err =>
      let _ ← try stopLiveRecording liveRec none catch _ => pure (({ id := liveRec.id, platform := liveRec.platform, target := liveRec.target } : TraceBundle), auditMotion [] none, [], none)
      throw err
  let execErrs ← execErrsRef.get
  let bundle1 :=
    if execErrs.isEmpty then bundle0
    else
      let mergedConsole := bundle0.console ++ execErrs.toList
      let b' := { bundle0 with console := mergedConsole }
      { b' with anomalies := detectTraceAnomalies b' 1500 req.linkedFiles }

  -- Optional reduced-motion verification pass (`checkReducedMotion := true`)
  let reducedSamples? ←
    if req.checkReducedMotion && !req.reducedMotion && (req.platform == "web" || req.platform == "electron") then
      try
        let rmDir := req.outDir / "reduced-motion-check"
        let rmReq : RecordRequest := { req with
          outDir := rmDir, video := false, har := false, filmstrip := false,
          reducedMotion := true, checkReducedMotion := false,
          session? := none, keepSession := false
        }
        let rmRec ← startLiveRecording rmReq
        let (rmBundle, _, _, _) ←
          try
            for act in req.steps do
              try
                let _ ← markLiveRecording rmRec act.name (some act) req.settleMs
                pure ()
              catch _ => break
            stopLiveRecording rmRec none
          catch err =>
            let _ ← try stopLiveRecording rmRec none catch _ => pure (({ id := rmRec.id, platform := rmRec.platform, target := rmRec.target } : TraceBundle), auditMotion [] none, [], none)
            throw err
        pure (some rmBundle.motion)
      catch _ => pure none
    else pure none

  let finalAudit := auditMotion bundle1.motion reducedSamples?
  let extraRmAnoms := finalAudit.findings.filter (fun f => f.category == "reduced_motion")
  let finalBundle := { bundle1 with anomalies := bundle1.anomalies ++ extraRmAnoms }
  let bugs := buildBugBundles finalBundle req.steps req.linkedFiles
  saveTraceBundle req.outDir finalBundle finalAudit bugs reg?
  pure (finalBundle, finalAudit, bugs, reg?, ← failedRef.get)

-- ============================================================================
-- 3. Frame Extraction & Before/After Side-by-Side Motion Diff
-- ============================================================================

structure ExtractedFrameResult where
  imagePath : System.FilePath
  imageBase64 : String
  mode : String
  deriving Repr, Inhabited

/-- Extract either a single PNG frame at `atMs` or a tiled filmstrip PNG across `[startMs?, endMs?]`
    (or a specific `stepIndex?`) from a trace directory or video path, returning base64 PNG for MCP vision. -/
def extractTraceFrames (traceDirOrVideo : System.FilePath) (outPng? : Option System.FilePath := none)
    (atMs? startMs? endMs? stepIndex? : Option Nat := none)
    (frames : Nat := 6) (cols : Nat := 3) : IO ExtractedFrameResult := do
  let isDir ← try traceDirOrVideo.isDir catch _ => pure false
  let (videoPath, defaultOutDir, stepWin?, traceDurMs) ←
    if isDir then
      let tDir ← resolveTraceDir traceDirOrVideo
      let bundle ← loadTraceBundle tDir
      let vpRel := bundle.videoPath.getD "media/recording.mp4"
      let vp ← match ← resolveContainedFile tDir vpRel with
        | some p => pure p
        | none => throw (IO.userError s!"Recording video `{vpRel}` not found inside {tDir}")
      let sw? := stepIndex?.bind fun si =>
        bundle.steps.find? (fun s => s.stepIndex == si) |>.map fun s => (s.tStartMs, s.tEndMs)
      pure (vp, tDir / "media", sw?, bundle.durationMs)
    else
      if !(← traceDirOrVideo.pathExists) then
        throw (IO.userError s!"Video file not found: {traceDirOrVideo}")
      pure (traceDirOrVideo, traceDirOrVideo.parent.getD ".", none, 0)

  let vidDurMs := (← probeDurationMs videoPath).getD traceDurMs
  let (ok, targetPng, mode) ←
    match atMs? with
    | some t =>
        let mappedT := mapWallToVideoMs t traceDurMs vidDurMs
        let dst := outPng?.getD (defaultOutDir / s!"frame-{t}ms.png")
        let res ← extractFrameAt videoPath dst mappedT
        pure (res, dst, s!"frame@{t}ms(video={mappedT}ms/{vidDurMs}ms)")
    | none =>
        let (s?, e?) := match stepWin? with
          | some (s, e) =>
              let vs := mapWallToVideoMs s traceDurMs vidDurMs
              let ve := mapWallToVideoMs e traceDurMs vidDurMs
              let ws := if vs > 100 then vs - 100 else 0
              let we := min vidDurMs (max (ws + 200) (ve + 200))
              (some ws, some we)
          | none =>
              (startMs?.map (fun s => mapWallToVideoMs s traceDurMs vidDurMs),
               endMs?.map (fun e => mapWallToVideoMs e traceDurMs vidDurMs))
        let suffix := match stepIndex? with
          | some si => s!"filmstrip-step-{si}.png"
          | none => "filmstrip-extracted.png"
        let dst := outPng?.getD (defaultOutDir / suffix)
        let res ← extractFilmstrip videoPath dst s? e? frames cols
        pure (res, dst, s!"filmstrip({frames}f,videoDur={vidDurMs}ms)")
  if !ok then
    throw (IO.userError s!"ffmpeg frame extraction failed for {videoPath} (videoDurationMs={vidDurMs})")
  let bytes ← IO.FS.readBinFile targetPng
  pure { imagePath := targetPng, imageBase64 := base64Encode bytes, mode }

/-- Compare two recorded traces (`before` vs `after`) aligned on a trigger step `stepIndex?`,
    rendering a synchronized side-by-side comparison `.mp4` + comparison filmstrip PNG + motion delta. -/
def compareMotionTraces (beforeDir afterDir outDir : System.FilePath)
    (stepIndex? : Option Nat := none) : IO (Json × Option String) := do
  IO.FS.createDirAll outDir
  let bDir ← resolveTraceDir beforeDir
  let aDir ← resolveTraceDir afterDir
  let before ← loadTraceBundle bDir
  let after ← loadTraceBundle aDir
  let loadPersistedMotionAudit (dir : System.FilePath) (fallback : MotionAuditReport) : IO Json := do
    let p := dir / "motion-audit.json"
    if ← p.pathExists then
      match Json.parse (← IO.FS.readFile p) with
      | .ok j => pure j
      | .error _ => pure (toJson fallback)
    else pure (toJson fallback)
  let bAudit := auditMotion before.motion none
  let aAudit := auditMotion after.motion none
  let bAuditJson ← loadPersistedMotionAudit bDir bAudit
  let aAuditJson ← loadPersistedMotionAudit aDir aAudit
  let bOffset := match stepIndex?.bind (fun si => before.steps.find? (fun s => s.stepIndex == si)) with
    | some s => s.tStartMs | none => 0
  let aOffset := match stepIndex?.bind (fun si => after.steps.find? (fun s => s.stepIndex == si)) with
    | some s => s.tStartMs | none => 0

  let mut diffVideo? : Option String := none
  let mut diffStrip? : Option String := none
  let mut diffStripB64? : Option String := none
  match before.videoPath, after.videoPath with
  | some bvRel, some avRel =>
      match ← resolveContainedFile bDir bvRel, ← resolveContainedFile aDir avRel with
      | some bv, some av =>
          let outMp4 := outDir / "before-after-diff.mp4"
          if ← buildSideBySideDiff bv av outMp4 bOffset aOffset then
            diffVideo? := some outMp4.toString
            let outStrip := outDir / "before-after-filmstrip.png"
            if ← extractFilmstrip outMp4 outStrip none none 6 3 then
              diffStrip? := some outStrip.toString
              let bytes ← IO.FS.readBinFile outStrip
              diffStripB64? := some (base64Encode bytes)
      | _, _ => pure ()
  | _, _ => pure ()

  let report := Json.mkObj [
    ("beforeTrace", toJson bDir.toString),
    ("afterTrace", toJson aDir.toString),
    ("alignedStepIndex", match stepIndex? with | some i => toJson i | none => Json.null),
    ("beforeOffsetMs", toJson bOffset),
    ("afterOffsetMs", toJson aOffset),
    ("diffVideoPath", match diffVideo? with | some p => toJson p | none => Json.null),
    ("diffFilmstripPath", match diffStrip? with | some p => toJson p | none => Json.null),
    ("beforeMotion", bAuditJson),
    ("afterMotion", aAuditJson),
    ("delta", Json.mkObj [
      ("durationMs", toJson ((after.durationMs : Int) - (before.durationMs : Int))),
      ("layoutThrashing", toJson ((aAudit.layoutThrashingCount : Int) - (bAudit.layoutThrashingCount : Int))),
      ("layoutShifts", toJson ((aAudit.layoutShiftCount : Int) - (bAudit.layoutShiftCount : Int))),
      ("longFrames", toJson ((aAudit.longFrameCount : Int) - (bAudit.longFrameCount : Int))),
      ("consoleErrors", toJson (
        ((after.console.filter (fun c => c.level == "error" || c.level == "pageerror")).length : Int) -
        ((before.console.filter (fun c => c.level == "error" || c.level == "pageerror")).length : Int)
      ))
    ])
  ]
  IO.FS.writeFile (outDir / "motion-diff.json") report.pretty
  pure (report, diffStripB64?)

end Flowshot.Runtime.Record
