import Lean.Data.Json
import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Coverage
import Flowshot.UrlPattern
import Flowshot.Inventory
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Protocol
import Flowshot.Runtime.Driver

namespace Flowshot.Runtime.Explore

open Lean (Json ToJson toJson)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Coverage
open Flowshot.UrlPattern
open Flowshot.Inventory
open Flowshot.Codeflow
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyze
open Flowshot.Protocol
open Flowshot.Runtime.Driver

structure ExploreOptions where
  outDir : System.FilePath := "flowshot-output"
  sourceDir : Option System.FilePath := none
  maxDepth : Nat := 2
  maxStates : Nat := 60
  maxSteps : Nat := 120
  samplesPerPattern : Nat := 2
  templateDedup : Bool := false
  quiet : Bool := false
  destructiveKeywords : List String := ({} : ExplorerConfig).destructiveKeywords
  deriving Repr, Inhabited

structure ExploreSummary where
  outDir : System.FilePath
  platform : String
  startTarget : String
  discoveredCount : Nat
  transitionCount : Nat
  stepsExecuted : Nat
  errorCount : Nat
  complete : Bool
  budgetExhausted : Bool
  mappedScreens : Nat
  orphanComponents : Nat
  codeDigest : Option String
  deriving Repr, Inhabited

private def makeStateId (location structSig : String) (templateDedup : Bool) : String :=
  let key := if templateDedup then structSig else location ++ "\n" ++ structSig
  (fnv1a64Hex key |>.take 12).toString

private structure CrawlErrorRecord where
  url : String
  message : String

private structure ExampleRecord where
  url : String
  visited : Bool

private def addExample (mp : Std.HashMap String (List ExampleRecord)) (stateId url : String) (visited : Bool) :
    Std.HashMap String (List ExampleRecord) :=
  let existing := mp.getD stateId []
  if existing.any (fun e => e.url == url) then mp
  else mp.insert stateId (existing ++ [ExampleRecord.mk url visited])

private def buildManifestJson (startTarget : String) (viewportW viewportH pagesVisited urlsMatched statesExplored : Nat)
    (discovered : List DiscoveredState) (transitions : List Transition)
    (examplesByState : Std.HashMap String (List ExampleRecord))
    (kindByState : Std.HashMap String String)
    (patternByState : Std.HashMap String String)
    (structByState : Std.HashMap String String)
    (errors : List CrawlErrorRecord) : Json :=
  let screens := discovered.map fun st =>
    let reached? := transitions.find? (fun t => t.toState == st.id && t.fromState != st.id)
    let screenKind := kindByState.getD st.id (match reached? with
      | some tr => if tr.action.kind == "navigate" then "page" else "state"
      | none => "page")
    let reachedJson := match reached? with
      | none => Json.null
      | some tr => Json.mkObj [
          ("screenId", toJson tr.fromState),
          ("trigger", Json.mkObj [
            ("role", toJson tr.action.role),
            ("name", toJson tr.action.name)
          ])
        ]
    let exs := examplesByState.getD st.id [{ url := st.location, visited := true }]
    let exJson := exs.map fun e => Json.mkObj [("url", toJson e.url), ("visited", toJson e.visited)]
    let urlPat := patternByState.getD st.id st.location
    let structHash := (fnv1a64Hex (structByState.getD st.id "") |>.take 12).toString
    Json.mkObj [
      ("kind", toJson screenKind),
      ("id", toJson st.id),
      ("title", toJson st.title),
      ("urlPattern", toJson urlPat),
      ("structureHash", toJson structHash),
      ("image", toJson ("screens/" ++ st.id ++ ".png")),
      ("examples", Json.arr exJson.toArray),
      ("reachedFrom", reachedJson)
    ]
  let errObjs := errors.map fun e =>
    Json.mkObj [("url", toJson e.url), ("message", toJson e.message)]
  Json.mkObj [
    ("version", toJson (2 : Nat)),
    ("startUrl", toJson startTarget),
    ("createdAt", toJson "1970-01-01T00:00:00.000Z"),
    ("viewport", Json.mkObj [("width", toJson viewportW), ("height", toJson viewportH)]),
    ("stats", Json.mkObj [
      ("pagesVisited", toJson pagesVisited),
      ("urlsMatchedWithoutVisit", toJson urlsMatched),
      ("statesExplored", toJson statesExplored),
      ("durationMs", toJson (0 : Nat))
    ]),
    ("screens", Json.arr screens.toArray),
    ("errors", Json.arr errObjs.toArray)
  ]

private def buildQaReportJson (platform startTarget : String) (stepsExecuted : Nat)
    (discovered : List DiscoveredState) (transitions : List Transition)
    (errors : List String) (coverage : CoverageReport) : Json :=
  Json.mkObj [
    ("version", toJson (1 : Nat)),
    ("platform", toJson platform),
    ("startTarget", toJson startTarget),
    ("engineVersion", toJson "flowshot 0.2.0 (Lean 4 verified, Zero-Node)"),
    ("stats", Json.mkObj [
      ("discoveredStates", toJson discovered.length),
      ("transitions", toJson transitions.length),
      ("stepsExecuted", toJson stepsExecuted),
      ("errors", toJson errors.length),
      ("budgetExhausted", toJson coverage.budgetExhausted)
    ]),
    ("discovered", toJson discovered),
    ("transitions", toJson transitions),
    ("errors", toJson errors),
    ("coverage", toJson coverage)
  ]

/-- Write `code-graph.json` bundle (full Lean 4 IR + Lean 4 verified Screen↔Code links). -/
def writeCodeGraphBundle (outDir : System.FilePath) (sourceDir : System.FilePath)
    (targets : List StaticTarget) (discovered : List DiscoveredState) : IO (CodeflowIR × CodeLinkReport) := do
  let ir ← analyzeDirectory sourceDir [outDir.toString]
  let cg := irToCodeGraph ir
  let linkReport := linkScreensToCode targets cg discovered
  let bundle := Json.mkObj [
    ("version", toJson (1 : Nat)),
    ("engineVersion", toJson "flowshot 0.2.0 (Lean 4 verified, Zero-Node)"),
    ("sourceDir", toJson sourceDir.toString),
    ("ir", toJson ir),
    ("linkReport", toJson linkReport)
  ]
  IO.FS.writeFile (outDir / "code-graph.json") bundle.pretty
  pure (ir, linkReport)

private def slugPrefixPattern (url : String) : Option String :=
  match parseHref url url with
  | none => none
  | some p =>
      let segs := (p.pathname.splitOn "/").filter (!·.isEmpty)
      match segs.reverse with
      | last :: revInit =>
          if revInit.isEmpty || looksLikeId last then none
          else some ("/" ++ String.intercalate "/" (revInit.reverse ++ [":slug"]))
      | [] => none

/-- Template-deduplicated crawl mode (`flowshot crawl`) running in pure Lean 4:
    captures one screenshot per layout template, learns URL parameters (`:id` & `:slug`),
    records matched-without-visit examples, and explores interactive state controls per page. -/
private def runTemplateCrawl (driver : AppDriver) (opts : ExploreOptions) : IO ExploreSummary := do
  let screensDir := opts.outDir / "screens"
  IO.FS.createDirAll screensDir

  let mut discovered : Array DiscoveredState := #[]
  let mut transitions : Array Transition := #[]
  let mut errors : Array CrawlErrorRecord := #[]
  let mut examplesByState : Std.HashMap String (List ExampleRecord) := {}
  let mut kindByState : Std.HashMap String String := {}
  let mut patternByState : Std.HashMap String String := {}
  let mut structByState : Std.HashMap String String := {}
  let mut capturedScreens : Std.HashSet String := {}
  let mut visitedUrls : Std.HashSet String := {}
  let mut queuedUrls : Std.HashSet String := {}
  let mut patternVisits : Std.HashMap String Nat := {}
  let mut patternState : Std.HashMap String String := {}
  let mut slugPrefixCounts : Std.HashMap String (Std.HashSet String) := {}
  let mut pagesVisited : Nat := 0
  let mut urlsMatched : Nat := 0
  let mut statesExplored : Nat := 0
  let mut stepsExecuted : Nat := 0

  -- Queue entries: (url, fromScreenId?, trigger?, depth, replayPath)
  let mut queue : List (String × Option String × Option Action × Nat × List Action) :=
    [(driver.startTarget, none, none, 0, [])]
  queuedUrls := queuedUrls.insert driver.startTarget

  try
    while !queue.isEmpty && pagesVisited < opts.maxStates && stepsExecuted < opts.maxSteps do
      let (url, fromId?, trigger?, depth, replayPath) := queue.head!
      queue := queue.tail!
      if visitedUrls.contains url then continue

      let basePat := locationPatternOf url
      let effectivePat :=
        match slugPrefixPattern url with
        | some sp =>
            let vals := slugPrefixCounts.getD sp {}
            if vals.size >= 3 then sp else basePat
        | none => basePat
      let prevVisits := patternVisits.getD effectivePat 0
      let isParamPat := (effectivePat.splitOn ":id").length > 1 || (effectivePat.splitOn ":slug").length > 1
      if isParamPat && prevVisits >= opts.samplesPerPattern then
        if let some sid := patternState.get? effectivePat then
          examplesByState := addExample examplesByState sid url false
          urlsMatched := urlsMatched + 1
          visitedUrls := visitedUrls.insert url
          continue

      visitedUrls := visitedUrls.insert url
      pagesVisited := pagesVisited + 1
      stepsExecuted := stepsExecuted + 1

      let snap? : Except String DriverSnapshot ←
        try
          if url == driver.startTarget && fromId?.isNone then
            driver.reset
          else
            driver.perform { kind := "navigate", role := "link", name := url, target := url }
          Except.ok <$> driver.snapshot
        catch err =>
          pure (Except.error (toString err))

      match snap? with
      | .error msg =>
          errors := errors.push { url, message := msg }
      | .ok snap =>
          visitedUrls := visitedUrls.insert snap.url
          if snap.httpStatus >= 400 then
            errors := errors.push { url := snap.url, message := s!"HTTP {snap.httpStatus}" }
            continue
          for e in snap.errors do
            errors := errors.push { url := snap.url, message := e }
          let structSig := structureOf snap.tree
          let sid := makeStateId snap.location structSig true
          let isNew := !capturedScreens.contains sid

          patternVisits := patternVisits.insert effectivePat (prevVisits + 1)
          if !patternState.contains effectivePat then
            patternState := patternState.insert effectivePat sid
          examplesByState := addExample examplesByState sid snap.url true
          if !patternByState.contains sid then
            patternByState := patternByState.insert sid effectivePat

          if isNew then
            capturedScreens := capturedScreens.insert sid
            kindByState := kindByState.insert sid "page"
            structByState := structByState.insert sid structSig
            discovered := discovered.push {
              id := sid, title := snap.title, location := effectivePat,
              depth, replayPath
            }
            if let (some fid, some act) := (fromId?, trigger?) then
              transitions := transitions.push { fromState := fid, action := act, toState := sid }
            try
              driver.screenshot (screensDir / (sid ++ ".png"))
            catch err =>
              errors := errors.push { url := snap.url, message := s!"screenshot {sid}: {err}" }

          let safeActions := snap.actions.filter (isSafeAction opts.destructiveKeywords)
          -- Record slug counts for link learning before enqueuing
          for act in safeActions do
            if act.kind == "navigate" then
              if let some sp := slugPrefixPattern act.target then
                let cur := slugPrefixCounts.getD sp {}
                slugPrefixCounts := slugPrefixCounts.insert sp (cur.insert act.target)

          -- Explore interactive state controls (click actions) on this page
          let clickActions := safeActions.filter (fun a => a.kind != "navigate")
          for cact in clickActions do
            if stepsExecuted >= opts.maxSteps then break
            stepsExecuted := stepsExecuted + 1
            statesExplored := statesExplored + 1
            let stateSnap? : Except String DriverSnapshot ←
              try
                driver.perform cact
                Except.ok <$> driver.snapshot
              catch err =>
                pure (Except.error (toString err))
            match stateSnap? with
            | .error msg =>
                errors := errors.push { url := snap.url, message := s!"{cact.name}: {msg}" }
            | .ok ssnap =>
                let sStruct := structureOf ssnap.tree
                let stateId := makeStateId ssnap.location sStruct true
                if !capturedScreens.contains stateId then
                  capturedScreens := capturedScreens.insert stateId
                  kindByState := kindByState.insert stateId "state"
                  structByState := structByState.insert stateId sStruct
                  examplesByState := addExample examplesByState stateId ssnap.url true
                  patternByState := patternByState.insert stateId (locationPatternOf ssnap.url)
                  let stateTitle := s!"{snap.title} · {cact.name}"
                  discovered := discovered.push {
                    id := stateId, title := stateTitle, location := locationPatternOf ssnap.url,
                    depth := depth + 1, replayPath := replayPath ++ [cact]
                  }
                  transitions := transitions.push { fromState := sid, action := cact, toState := stateId }
                  try
                    driver.screenshot (screensDir / (stateId ++ ".png"))
                  catch err =>
                    errors := errors.push { url := ssnap.url, message := s!"screenshot {stateId}: {err}" }
            -- Reload page cleanly before next click control if more remain
            try
              driver.perform { kind := "navigate", role := "link", name := snap.url, target := snap.url }
            catch _ => pure ()

          -- Enqueue discovered links in deterministic DOM order
          if depth < opts.maxDepth then
            for act in safeActions do
              if act.kind == "navigate" && !queuedUrls.contains act.target && !visitedUrls.contains act.target then
                queuedUrls := queuedUrls.insert act.target
                queue := queue ++ [(act.target, some sid, some act, depth + 1, replayPath ++ [act])]
  finally
    driver.close

  let discList := discovered.toList
  let transList := transitions.toList
  let targets ← match opts.sourceDir with
    | some sd => do
        let all ← extractStaticInventory sd
        pure (filterInventoryForPlatform all driver.platform)
    | none => pure []
  let budgetExhausted := !queue.isEmpty
  let coverage := auditCoverage targets discList transList budgetExhausted
  let manifestJson := buildManifestJson driver.startTarget driver.viewportWidth driver.viewportHeight
    pagesVisited urlsMatched statesExplored discList transList
    examplesByState kindByState patternByState structByState errors.toList
  let qaJson := buildQaReportJson driver.platform driver.startTarget stepsExecuted
    discList transList (errors.toList.map fun e => s!"{e.url}: {e.message}") coverage
  IO.FS.writeFile (opts.outDir / "manifest.json") manifestJson.pretty
  IO.FS.writeFile (opts.outDir / "qa-report.json") qaJson.pretty

  let mut mappedScreens : Nat := 0
  let mut orphanComponents : Nat := 0
  let mut codeDigest : Option String := none
  if let some sd := opts.sourceDir then
    let (_, linkRep) ← writeCodeGraphBundle opts.outDir sd targets discList
    mappedScreens := linkRep.mappedStateIds.length
    orphanComponents := linkRep.orphanComponentIds.length
    codeDigest := some linkRep.digest

  pure {
    outDir := opts.outDir
    platform := driver.platform
    startTarget := driver.startTarget
    discoveredCount := discList.length
    transitionCount := transList.length
    stepsExecuted
    errorCount := errors.size
    complete := coverage.complete
    budgetExhausted
    mappedScreens
    orphanComponents
    codeDigest
  }

/-- Run the complete Lean 4 verified BFS state-graph exploration in-process (Zero-Node, Zero-IPC). -/
def exploreApp (driver : AppDriver) (opts : ExploreOptions := {}) : IO ExploreSummary := do
  if opts.templateDedup then
    return ← runTemplateCrawl driver opts

  let screensDir := opts.outDir / "screens"
  IO.FS.createDirAll screensDir

  let cfg : ExplorerConfig := {
    maxDepth := opts.maxDepth
    maxStates := opts.maxStates
    maxSteps := opts.maxSteps
    destructiveKeywords := opts.destructiveKeywords
  }
  let mut sess := initSession cfg
  let mut errors : Array CrawlErrorRecord := #[]
  let mut examplesByState : Std.HashMap String (List ExampleRecord) := {}
  let mut kindByState : Std.HashMap String String := {}
  let mut patternByState : Std.HashMap String String := {}
  let mut structByState : Std.HashMap String String := {}
  let mut titleByState : Std.HashMap String String := {}
  let mut capturedScreens : Std.HashMap String Bool := {}

  try
    driver.reset
    let startSnap ← driver.snapshot
    for e in startSnap.errors do errors := errors.push { url := startSnap.url, message := e }
    let startLoc :=
      if startSnap.httpStatus >= 400 then
        s!"error:http_{startSnap.httpStatus}:{startSnap.location}"
      else startSnap.location
    if startSnap.httpStatus >= 400 then
      errors := errors.push { url := startSnap.url, message := s!"HTTP {startSnap.httpStatus}" }
    let startStruct := structureOf startSnap.tree
    let startId := makeStateId startLoc startStruct false
    examplesByState := addExample examplesByState startId startSnap.url true
    kindByState := kindByState.insert startId "page"
    patternByState := patternByState.insert startId startLoc
    structByState := structByState.insert startId startStruct
    titleByState := titleByState.insert startId startSnap.title
    try
      driver.screenshot (screensDir / (startId ++ ".png"))
      capturedScreens := capturedScreens.insert startId true
    catch err =>
      errors := errors.push { url := startSnap.url, message := s!"screenshot {startId}: {err}" }

    sess := observeStart sess startId startSnap.title startLoc startSnap.actions
    if !opts.quiet then
      IO.println s!"state[d=0] {startId} {startSnap.location} \"{startSnap.title}\""

    -- Deterministic Lean 4 BFS exploration loop
    while !sess.queue.isEmpty && sess.stepsExecuted < sess.config.maxSteps do
      let (cmd, sessNext) := popNext sess
      sess := sessNext
      match cmd with
      | .done _ => break
      | .execute work =>
          let stepResult? : Except String DriverSnapshot ←
            try
              match driver.runPath with
              | some rp => Except.ok <$> rp work.replayPath work.action
              | none =>
                  if work.action.kind == "navigate" then
                    driver.perform work.action
                    Except.ok <$> driver.snapshot
                  else
                    driver.reset
                    for stepAct in work.replayPath do
                      driver.perform stepAct
                    driver.perform work.action
                    Except.ok <$> driver.snapshot
            catch err =>
              pure (Except.error (toString err))
          match stepResult? with
          | .error msg =>
              errors := errors.push { url := driver.startTarget, message := s!"step {work.fromState} --[{work.action.name}]--> {msg}" }
              sess := recordError sess work msg
          | .ok nextSnap =>
              if nextSnap.httpStatus >= 400 then
                let msg := s!"HTTP {nextSnap.httpStatus}"
                errors := errors.push { url := nextSnap.url, message := msg }
                sess := recordError sess work msg
                continue
              for e in nextSnap.errors do errors := errors.push { url := nextSnap.url, message := e }
              let nextStruct := structureOf nextSnap.tree
              let toId := makeStateId nextSnap.location nextStruct false
              let isNew := !sessionHasState sess toId
              let fromTitle := titleByState.getD work.fromState startSnap.title
              let displayTitle :=
                if work.action.kind != "navigate" && nextSnap.title == fromTitle && toId != work.fromState then
                  nextSnap.title ++ " · " ++ work.action.name
                else nextSnap.title
              examplesByState := addExample examplesByState toId nextSnap.url true
              if !opts.quiet then
                IO.println s!"edge   {work.fromState} --[{work.action.role} \"{work.action.name}\"]--> {toId}"
              if isNew then
                if !opts.quiet then
                  IO.println s!"state[d={work.depth + 1}] {toId} {nextSnap.location} \"{displayTitle}\""
                kindByState := kindByState.insert toId (if work.action.kind == "navigate" then "page" else "state")
                patternByState := patternByState.insert toId nextSnap.location
                structByState := structByState.insert toId nextStruct
                titleByState := titleByState.insert toId displayTitle
                if !capturedScreens.contains toId then
                  try
                    driver.screenshot (screensDir / (toId ++ ".png"))
                    capturedScreens := capturedScreens.insert toId true
                  catch err =>
                    errors := errors.push { url := nextSnap.url, message := s!"screenshot {toId}: {err}" }
              sess := recordOutcome sess work toId displayTitle nextSnap.location nextSnap.actions
  finally
    driver.close

  let budgetExhausted := sess.budgetExhausted || !sess.queue.isEmpty
  let targets ← match opts.sourceDir with
    | some sd => do
        let all ← extractStaticInventory sd
        pure (filterInventoryForPlatform all driver.platform)
    | none => pure []
  let coverage := auditCoverage targets sess.discovered sess.transitions budgetExhausted
  let manifestJson := buildManifestJson driver.startTarget driver.viewportWidth driver.viewportHeight
    sess.discovered.length 0 sess.stepsExecuted sess.discovered sess.transitions
    examplesByState kindByState patternByState structByState errors.toList
  let qaJson := buildQaReportJson driver.platform driver.startTarget sess.stepsExecuted
    sess.discovered sess.transitions (errors.toList.map fun e => s!"{e.url}: {e.message}") coverage
  IO.FS.writeFile (opts.outDir / "manifest.json") manifestJson.pretty
  IO.FS.writeFile (opts.outDir / "qa-report.json") qaJson.pretty

  let mut mappedScreens : Nat := 0
  let mut orphanComponents : Nat := 0
  let mut codeDigest : Option String := none
  if let some sd := opts.sourceDir then
    let (_, linkRep) ← writeCodeGraphBundle opts.outDir sd targets sess.discovered
    mappedScreens := linkRep.mappedStateIds.length
    orphanComponents := linkRep.orphanComponentIds.length
    codeDigest := some linkRep.digest

  pure {
    outDir := opts.outDir
    platform := driver.platform
    startTarget := driver.startTarget
    discoveredCount := sess.discovered.length
    transitionCount := sess.transitions.length
    stepsExecuted := sess.stepsExecuted
    errorCount := errors.size
    complete := coverage.complete
    budgetExhausted
    mappedScreens
    orphanComponents
    codeDigest
  }

end Flowshot.Runtime.Explore
