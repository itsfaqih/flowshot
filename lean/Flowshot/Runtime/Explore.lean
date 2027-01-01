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
import Flowshot.Codeflow.FlowDiscovery
import Flowshot.Protocol
import Flowshot.Trace
import Flowshot.Runtime.Driver
import Flowshot.Runtime.Record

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
open Flowshot.Codeflow.FlowDiscovery
open Flowshot.Protocol
open Flowshot.Trace
open Flowshot.Runtime.Cdp (noPageMarker)
open Flowshot.Runtime.Driver
open Flowshot.Runtime.Record

structure ExploreOptions where
  outDir : System.FilePath := "flowshot-output"
  sourceDir : Option System.FilePath := none
  maxDepth : Nat := 2
  maxStates : Nat := 60
  maxSteps : Nat := 120
  samplesPerPattern : Nat := 2
  templateDedup : Bool := false
  quiet : Bool := false
  /-- A reset command runs before every replay, so there is no need to suggest one. -/
  hasResetCmd : Bool := false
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
  warnings : List String := []
  /-- Steps and pages that failed, so what they lead to is not in the map. -/
  failedSteps : Nat := 0
  deriving Repr, Inhabited

private def makeStateId (location structSig : String) (templateDedup : Bool) : String :=
  let key := if templateDedup then structSig else location ++ "\n" ++ structSig
  (fnv1a64Hex key |>.take 12).toString

/-- Names of the buttons of a page, without repeats and with digit runs replaced. It is part of a web
    state's identity, because swapping "Add" for "Remove" leaves the page's structure as it was.
    Links, items of long lists, and the scroll step are left out: they vary with content. -/
private def controlsKey (snap : DriverSnapshot) : String :=
  let names := snap.actions.filterMap fun a =>
    if ["click", "disclose", "submit_form"].contains a.kind then
      some (a.role ++ ":" ++ a.name.toLower)
    else none
  let noDigits (n : String) : String :=
    String.ofList <| (n.toList.foldl (fun acc c =>
      if c.isDigit then (if acc.head? == some '#' then acc else '#' :: acc) else c :: acc) []).reverse
  String.intercalate "\n" (dedupSorted (names.map noDigits))

/-- The first words of `now` that `before` does not have. -/
private def newWords (before now : String) : String :=
  let known := Std.HashSet.ofList (before.splitOn " ")
  String.intercalate " " (((now.splitOn " ").filter (!known.contains ·)).take 12)

/-- What the states of a run were not able to show or offer. -/
private structure Gaps where
  blank : List String := []
  /-- State, address and name of each control that was transparent. -/
  transparent : List (String × String × List String) := []
  /-- Every control that some state did offer, as `role:name`. -/
  offered : Std.HashSet String := {}

private def Gaps.add (g : Gaps) (stateId : String) (snap : DriverSnapshot) : Gaps :=
  let empty := snap.text.isEmpty && snap.actions.isEmpty && snap.tree.isEmpty
  { blank := if empty then g.blank ++ [s!"{snap.url} ({stateId}): the page shows no text and no controls"] else g.blank
    transparent :=
      if snap.transparentControls.isEmpty then g.transparent
      else g.transparent ++ [(stateId, snap.url, snap.transparentControls)]
    offered := snap.actions.foldl (fun seen a => seen.insert (a.role ++ ":" ++ a.name)) g.offered }

/-- Told at the end of a run: a control that was transparent in one state can show in a later one. -/
private def Gaps.warnings (g : Gaps) : List String :=
  g.blank ++ g.transparent.filterMap fun (stateId, url, names) =>
    let hidden := names.filter (!g.offered.contains ·)
    let n := hidden.length
    let shown := String.intercalate ", " (hidden.take 5)
    let more := if n > 5 then s!" and {n - 5} more" else ""
    if n == 0 then none
    else some s!"{url} ({stateId}): {n} control(s) not explored because they stay at opacity 0: {shown}{more}"

/-- One-line run status that never hides errors or skipped controls behind `COMPLETE`. -/
def ExploreSummary.statusLine (s : ExploreSummary) : String :=
  let base :=
    if s.complete then "COMPLETE"
    else if s.failedSteps > 0 then s!"INCOMPLETE ({s.failedSteps} of {s.stepsExecuted} steps failed)"
    else if s.budgetExhausted then "INCOMPLETE (budget exhausted)"
    else "INCOMPLETE"
  let notes :=
    (if s.errorCount > 0 then [s!"{s.errorCount} error(s)"] else []) ++
    (if s.warnings.isEmpty then [] else [s!"{s.warnings.length} warning(s)"])
  if notes.isEmpty then base else s!"{base} with {String.intercalate " and " notes}"

/-- Print one line of progress at once, also when stdout is a file or a pipe. -/
private def progress (quiet : Bool) (line : String) : IO Unit := do
  if !quiet then
    IO.println line
    (← IO.getStdout).flush

/-- Replace a report file in one step, so a run stopped half-way never leaves a cut-off file. -/
private def writeReport (path : System.FilePath) (content : String) : IO Unit := do
  let part := System.FilePath.mk (path.toString ++ ".part")
  IO.FS.writeFile part content
  IO.FS.rename part path

private def actionLabel (a : Action) : String :=
  a.name ++ (a.context.map fun c => s!" ({c})").getD ""

private structure CrawlErrorRecord where
  url : String
  message : String

private structure ExampleRecord where
  url : String
  visited : Bool

/-- Per-state facts that only the report files need. -/
private structure StateMaps where
  examples : Std.HashMap String (List ExampleRecord) := {}
  kind : Std.HashMap String String := {}
  pattern : Std.HashMap String String := {}
  struct : Std.HashMap String String := {}

private def StateMaps.addExample (m : StateMaps) (stateId url : String) (visited : Bool) : StateMaps :=
  let existing := m.examples.getD stateId []
  if existing.any (fun e => e.url == url) then m
  else { m with examples := m.examples.insert stateId (existing ++ [ExampleRecord.mk url visited]) }

private def StateMaps.addState (m : StateMaps) (stateId kind pattern struct : String) : StateMaps :=
  { m with
    kind := m.kind.insert stateId kind
    pattern := m.pattern.insert stateId pattern
    struct := m.struct.insert stateId struct }

/-- Say in a state's title how many other controls lead to it: `Home · Menu (+2 more)`. -/
private def titleWithTriggers (transitions : List Transition) (st : DiscoveredState) : DiscoveredState :=
  let names := (transitions.filterMap fun t =>
    if t.toState == st.id && t.fromState != st.id && t.action.kind != "navigate" then
      some (actionLabel t.action)
    else none).eraseDups
  let others := names.filter fun n => !st.title.endsWith (" · " ++ n)
  if others.isEmpty || others.length == names.length then st
  else { st with title := s!"{st.title} (+{others.length} more)" }

private def buildManifestJson (startTarget : String) (viewportW viewportH pagesVisited urlsMatched statesExplored : Nat)
    (createdAt : String) (durationMs : Nat)
    (discovered : List DiscoveredState) (transitions : List Transition)
    (maps : StateMaps)
    (errors : List CrawlErrorRecord) : Json :=
  let screens := discovered.map fun st =>
    let reached? := transitions.find? (fun t => t.toState == st.id && t.fromState != st.id)
    let screenKind := maps.kind.getD st.id (match reached? with
      | some tr => if tr.action.kind == "navigate" then "page" else "state"
      | none => "page")
    let reachedJson := match reached? with
      | none => Json.null
      | some tr => Json.mkObj [
          ("screenId", toJson tr.fromState),
          ("trigger", Json.mkObj [
            ("role", toJson tr.action.role),
            ("name", toJson (actionLabel tr.action))
          ])
        ]
    let exs := maps.examples.getD st.id [{ url := st.location, visited := true }]
    let exJson := exs.map fun e => Json.mkObj [("url", toJson e.url), ("visited", toJson e.visited)]
    let urlPat := maps.pattern.getD st.id st.location
    let structHash := (fnv1a64Hex (maps.struct.getD st.id "") |>.take 12).toString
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
    ("createdAt", toJson createdAt),
    ("viewport", Json.mkObj [("width", toJson viewportW), ("height", toJson viewportH)]),
    ("stats", Json.mkObj [
      ("pagesVisited", toJson pagesVisited),
      ("urlsMatchedWithoutVisit", toJson urlsMatched),
      ("statesExplored", toJson statesExplored),
      ("durationMs", toJson durationMs)
    ]),
    ("screens", Json.arr screens.toArray),
    ("errors", Json.arr errObjs.toArray)
  ]

/-- What a press that led to no new screen did, from least to most. -/
inductive QuietEffect where
  /-- It left the page as it was. -/
  | noEffect
  /-- It changed only the markup: a drawing, a class, an attribute. -/
  | markupOnlyChanges
  /-- It changed only the words. -/
  | textOnlyChanges
  /-- It led to a known state with other words on it, like a checkout with another price. -/
  | textVariants
  deriving BEq

private structure QuietPress where
  effect : QuietEffect
  press : String

/-- What a state looked like when it was first seen, to compare later visits with. -/
private structure StateFacts where
  title : String
  text : String
  markup : String
  targets : List String

private def buildQaReportJson (platform startTarget : String) (stepsExecuted : Nat)
    (discovered : List DiscoveredState) (transitions : List Transition)
    (errors : List String) (coverage : CoverageReport) (warnings : List String := [])
    (failedSteps : Nat := 0) (quiet : Array QuietPress := #[]) (refused : Array String := #[]) (isPartial : Bool := false) : Json :=
  let presses (effect : QuietEffect) : Json :=
    toJson ((quiet.filter (·.effect == effect)).map (·.press))
  Json.mkObj [
    ("version", toJson (1 : Nat)),
    ("platform", toJson platform),
    ("startTarget", toJson startTarget),
    ("engineVersion", toJson "flowshot 0.3.0 (Lean 4 verified, Zero-Node)"),
    ("stats", Json.mkObj [
      ("discoveredStates", toJson discovered.length),
      ("transitions", toJson transitions.length),
      ("stepsExecuted", toJson stepsExecuted),
      ("errors", toJson errors.length),
      ("failedSteps", toJson failedSteps),
      ("budgetExhausted", toJson coverage.budgetExhausted)
    ]),
    ("discovered", toJson discovered),
    ("transitions", toJson transitions),
    ("errors", toJson errors),
    ("warnings", toJson warnings),
    ("noEffect", presses .noEffect),
    ("markupOnlyChanges", presses .markupOnlyChanges),
    ("textOnlyChanges", presses .textOnlyChanges),
    ("textVariants", presses .textVariants),
    -- Requests of the page that the server answered with an error, and the press they came after.
    ("failedRequests", toJson refused),
    -- True while the run is going on, and so also after it was stopped half-way.
    ("partial", toJson isPartial),
    ("coverage", toJson coverage)
  ]

/-- Write `code-graph.json` bundle (full Lean 4 IR + Lean 4 verified Screen↔Code links).
    Compacts large repositories (`>300` symbols) and drops bulky per-function CFG arrays
    from the on-disk bundle to avoid 50+ MB files while preserving all module/component/symbol links. -/
def writeCodeGraphBundle (outDir : System.FilePath) (sourceDir : System.FilePath)
    (targets : List StaticTarget) (discovered : List DiscoveredState) : IO (CodeflowIR × CodeLinkReport) := do
  let ir ← analyzeDirectory sourceDir [outDir.toString]
  let cg := irToCodeGraph ir
  let linkReport := linkScreensToCode targets cg discovered
  let leanIr : CodeflowIR :=
    if ir.symbols.length > 300 then
      { ir with symbols := ir.symbols.map (fun s => { s with cfg := none }) }
    else ir
  let bundle := Json.mkObj [
    ("version", toJson (1 : Nat)),
    ("engineVersion", toJson "flowshot 0.3.0 (Lean 4 verified, Zero-Node)"),
    ("sourceDir", toJson sourceDir.toString),
    ("ir", toJson leanIr),
    ("linkReport", toJson linkReport)
  ]
  let serialized := if ir.symbols.length > 300 then bundle.compress else bundle.pretty
  IO.FS.writeFile (outDir / "code-graph.json") serialized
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

/-- The targets a coverage audit counts: an error page is left out, because no link leads to it. -/
def auditedTargets (inventory : List StaticTarget) (platform : String) : List StaticTarget :=
  (filterInventoryForPlatform inventory platform).filter (·.kind != errorPageKind)

/-- What a coverage audit against these targets cannot tell. -/
def inventoryWarnings (targets : List StaticTarget) (platform : String) (sourceDir : System.FilePath) : List String :=
  let declare := "declare them in flowshot.inventory.json to have them audited"
  match targets with
  | [] => [s!"no {platform} routes were recognised in {sourceDir}, so its coverage was not checked; {declare}"]
  | [t] =>
      if t.id == "page:/" then
        [s!"only the entry page was recognised in {sourceDir}; routes the code matches itself are not read, so {declare}"]
      else []
  | _ =>
      let others := targets.filter fun t => t.kind == "endpoint" && !t.pattern.startsWith "GET "
      if platform != "http" || others.isEmpty then []
      else
        let shown := String.intercalate ", " ((others.take 8).map (·.pattern))
        let more := if others.length > 8 then s!" and {others.length - 8} more" else ""
        [s!"{others.length} endpoint(s) were not requested, because only GET requests are sent: {shown}{more}"]

/-- The routes the source code declares for this platform, and a warning when it declares none:
    an empty list would otherwise read as full coverage. -/
private def sourceTargets (sourceDir? : Option System.FilePath) (platform : String) :
    IO (List StaticTarget × List String) := do
  match sourceDir? with
  | none => pure ([], [])
  | some sd =>
      let targets := auditedTargets (← extractStaticInventory sd) platform
      pure (targets, inventoryWarnings targets platform sd)

private structure CrawlPage where
  url : String
  fromId? : Option String := none
  trigger? : Option Action := none
  depth : Nat := 0
  replayPath : List Action := []
  deriving Inhabited

/-- The controls of one crawled page that are still to be pressed. -/
private structure ClickPage where
  url : String
  title : String
  id : String
  depth : Nat
  replayPath : List Action
  /-- Each control, and whether it shows up only after scrolling down. -/
  controls : List (Action × Bool)

private def navigateTo (url : String) : Action :=
  { kind := "navigate", role := "link", name := url, target := url }

private def scrollAction : Action :=
  { kind := "scroll_reveal", role := "page", name := "Scroll down the page", target := "page" }

/-- A control with the same role and name is pressed on this many pages of a crawl at most. -/
private def maxPressesPerControl : Nat := 4

/-- Template-deduplicated crawl mode (`flowshot crawl`) running in pure Lean 4:
    captures one screenshot per layout template, learns URL parameters (`:id` & `:slug`) and records
    matched-without-visit examples. Pages come first; the controls are pressed afterwards, one per
    page in turn, so a page full of buttons cannot use up the budget of the pages behind it. Links
    found behind a control join the page queue. -/
private def runTemplateCrawl (driver : AppDriver) (opts : ExploreOptions) : IO ExploreSummary := do
  let screensDir := opts.outDir / "screens"
  IO.FS.createDirAll screensDir
  let createdAt ← nowIsoUtc
  let startMonoMs ← IO.monoMsNow
  let (targets, sourceWarnings) ← sourceTargets opts.sourceDir driver.platform

  let mut discovered : Array DiscoveredState := #[]
  let mut transitions : Array Transition := #[]
  let mut errors : Array CrawlErrorRecord := #[]
  let mut maps : StateMaps := {}
  let mut known : Std.HashSet String := {}
  let mut warnings : List String := sourceWarnings
  let mut gaps : Gaps := {}
  let mut visitedUrls : Std.HashSet String := {}
  let mut queuedUrls : Std.HashSet String := {}
  let mut patternVisits : Std.HashMap String Nat := {}
  let mut patternState : Std.HashMap String String := {}
  let mut slugPrefixCounts : Std.HashMap String (Std.HashSet String) := {}
  let mut presses : Std.HashMap String Nat := {}
  let mut pagesVisited : Nat := 0
  let mut urlsMatched : Nat := 0
  let mut statesExplored : Nat := 0
  let mut stepsExecuted : Nat := 0
  let mut failedSteps : Nat := 0
  let mut lastWriteMs := startMonoMs

  let mut queue : List CrawlPage := [{ url := driver.startTarget }]
  let mut clickPages : List ClickPage := []
  let mut needsReset := false
  queuedUrls := queuedUrls.insert driver.startTarget

  let write (discovered : List DiscoveredState) (transitions : List Transition) (maps : StateMaps)
      (errors : List CrawlErrorRecord) (warnings : List String)
      (pagesVisited urlsMatched statesExplored stepsExecuted failedSteps : Nat)
      (budgetExhausted isPartial : Bool) : IO CoverageReport := do
    let coverage := auditCoverage targets discovered transitions budgetExhausted
    let durationMs := (← IO.monoMsNow) - startMonoMs
    let titled := discovered.map (titleWithTriggers transitions)
    writeReport (opts.outDir / "manifest.json")
      (buildManifestJson driver.startTarget driver.viewportWidth driver.viewportHeight
        pagesVisited urlsMatched statesExplored createdAt durationMs titled transitions maps errors).pretty
    writeReport (opts.outDir / "qa-report.json")
      (buildQaReportJson driver.platform driver.startTarget stepsExecuted titled transitions
        (errors.map fun e => s!"{e.url}: {e.message}") coverage warnings failedSteps
        (isPartial := isPartial)).pretty
    pure coverage

  try
    while stepsExecuted < opts.maxSteps do
      let now ← IO.monoMsNow
      if now - lastWriteMs > 5000 then
        lastWriteMs := now
        let _ ← write discovered.toList transitions.toList maps errors.toList warnings pagesVisited
          urlsMatched statesExplored stepsExecuted failedSteps true true
      if !queue.isEmpty && pagesVisited < opts.maxStates then
        let page := queue.head!
        queue := queue.tail!
        let url := page.url
        if visitedUrls.contains url then continue

        let basePat := locationPatternOf url
        let effectivePat :=
          match slugPrefixPattern url with
          | some sp => if (slugPrefixCounts.getD sp {}).size >= 3 then sp else basePat
          | none => basePat
        let prevVisits := patternVisits.getD effectivePat 0
        let isParamPat := (effectivePat.splitOn ":id").length > 1 || (effectivePat.splitOn ":slug").length > 1
        visitedUrls := visitedUrls.insert url
        if isParamPat && prevVisits >= opts.samplesPerPattern then
          if let some sid := patternState.get? effectivePat then
            maps := maps.addExample sid url false
            urlsMatched := urlsMatched + 1
            continue

        pagesVisited := pagesVisited + 1
        stepsExecuted := stepsExecuted + 1
        let snap? : Except String DriverSnapshot ←
          try
            if page.fromId?.isNone then driver.reset else driver.perform (navigateTo url)
            Except.ok <$> driver.snapshot
          catch err => pure (Except.error (toString err))
        match snap? with
        | .error msg =>
            -- Without its first page there is nothing to crawl: the run fails instead of ending empty
            if page.fromId?.isNone then throw (IO.userError msg)
            if (msg.splitOn noPageMarker).length > 1 then warnings := warnings ++ [msg]
            else
              failedSteps := failedSteps + 1
              errors := errors.push { url, message := msg }
        | .ok snap =>
            visitedUrls := visitedUrls.insert snap.url
            if snap.httpStatus >= 400 then
              errors := errors.push { url := snap.url, message := s!"HTTP {snap.httpStatus}" }
              progress opts.quiet s!"error  {snap.url} HTTP {snap.httpStatus}"
              continue
            for e in snap.errors do errors := errors.push { url := snap.url, message := e }
            let structSig := structureOf snap.tree
            let sid := makeStateId snap.location structSig true
            let isNew := !known.contains sid

            patternVisits := patternVisits.insert effectivePat (prevVisits + 1)
            if !patternState.contains effectivePat then
              patternState := patternState.insert effectivePat sid
            maps := maps.addExample sid snap.url true
            progress opts.quiet s!"page[d={page.depth}] {sid}{if isNew then "" else " (known layout)"} {snap.url} \"{snap.title}\""

            let mut revealed : List Action := []
            if isNew then
              known := known.insert sid
              gaps := gaps.add sid snap
              maps := maps.addState sid "page" effectivePat structSig
              discovered := discovered.push {
                id := sid, title := snap.title, location := effectivePat,
                depth := page.depth, replayPath := page.replayPath
              }
              if let (some fid, some act) := (page.fromId?, page.trigger?) then
                transitions := transitions.push { fromState := fid, action := act, toState := sid }
              try
                driver.screenshot (screensDir / (sid ++ ".png"))
              catch err =>
                errors := errors.push { url := snap.url, message := s!"screenshot {sid}: {err}" }
              if snap.actions.any (·.kind == "scroll_reveal") then
                try
                  driver.perform scrollAction
                  let down ← driver.snapshot
                  let before := snap.actions.map (·.target)
                  revealed := down.actions.filter fun a => a.kind != "scroll_reveal" && !before.contains a.target
                  for e in down.errors do errors := errors.push { url := snap.url, message := e }
                catch err =>
                  errors := errors.push { url := snap.url, message := s!"scrolling down: {err}" }

            let safe (acts : List Action) := acts.filter fun a =>
              a.kind != "scroll_reveal" && isSafeAction opts.destructiveKeywords a
            let links := (safe (snap.actions ++ revealed)).filter (·.kind == "navigate")
            -- Record slug counts for link learning before enqueuing
            for act in links do
              if let some sp := slugPrefixPattern act.target then
                slugPrefixCounts := slugPrefixCounts.insert sp ((slugPrefixCounts.getD sp {}).insert act.target)
            let controls := ((safe snap.actions).filter (·.kind != "navigate")).map (·, false) ++
              ((safe revealed).filter (·.kind != "navigate")).map (·, true)
            if !controls.isEmpty then
              -- The address that was followed: the page can have changed its own since
              clickPages := clickPages ++ [{
                url, title := snap.title, id := sid, depth := page.depth,
                replayPath := page.replayPath, controls }]
            -- Enqueue discovered links in deterministic DOM order
            if page.depth < opts.maxDepth then
              for act in links do
                if !queuedUrls.contains act.target && !visitedUrls.contains act.target then
                  queuedUrls := queuedUrls.insert act.target
                  queue := queue ++ [{
                    url := act.target, fromId? := some sid, trigger? := some act,
                    depth := page.depth + 1, replayPath := page.replayPath ++ [act] }]
      else if let page :: otherPages := clickPages then
        let (cact, needsScroll) :: rest := page.controls | clickPages := otherPages; continue
        clickPages := if rest.isEmpty then otherPages else otherPages ++ [{ page with controls := rest }]
        let tried := presses.getD cact.target 0
        if tried >= maxPressesPerControl then continue
        presses := presses.insert cact.target (tried + 1)
        stepsExecuted := stepsExecuted + 1
        statesExplored := statesExplored + 1
        let stateSnap? : Except String DriverSnapshot ←
          try
            -- A control that changed the page can have stored the change, so start clean after one
            if needsReset then driver.reset
            driver.perform (navigateTo page.url)
            if needsScroll then driver.perform scrollAction
            driver.perform cact
            Except.ok <$> driver.snapshot
          catch err => pure (Except.error (toString err))
        needsReset := true
        match stateSnap? with
        | .error msg =>
            failedSteps := failedSteps + 1
            errors := errors.push { url := page.url, message := s!"{actionLabel cact}: {msg}" }
        | .ok ssnap =>
            for e in ssnap.errors do errors := errors.push { url := ssnap.url, message := e }
            if ssnap.httpStatus >= 400 then
              errors := errors.push { url := ssnap.url, message := s!"HTTP {ssnap.httpStatus}" }
              continue
            let sStruct := structureOf ssnap.tree
            let stateId := makeStateId ssnap.location sStruct true
            needsReset := stateId != page.id
            progress opts.quiet s!"press  {page.id} --[{cact.role} \"{actionLabel cact}\"]--> {stateId}"
            let steps := page.replayPath ++ (if needsScroll then [scrollAction] else []) ++ [cact]
            if !known.contains stateId then
              known := known.insert stateId
              gaps := gaps.add stateId ssnap
              maps := (maps.addState stateId "state" (locationPatternOf ssnap.url) sStruct).addExample stateId ssnap.url true
              discovered := discovered.push {
                id := stateId, title := s!"{page.title} · {actionLabel cact}",
                location := locationPatternOf ssnap.url, depth := page.depth + 1, replayPath := steps
              }
              try
                driver.screenshot (screensDir / (stateId ++ ".png"))
              catch err =>
                errors := errors.push { url := ssnap.url, message := s!"screenshot {stateId}: {err}" }
            if stateId != page.id then
              transitions := (addTransition transitions.toList { fromState := page.id, action := cact, toState := stateId }).toArray
            if page.depth < opts.maxDepth then
              for act in ssnap.actions do
                if act.kind == "navigate" && isSafeAction opts.destructiveKeywords act &&
                    !queuedUrls.contains act.target && !visitedUrls.contains act.target then
                  queuedUrls := queuedUrls.insert act.target
                  queue := queue ++ [{
                    url := act.target, fromId? := some stateId, trigger? := some act,
                    depth := page.depth + 1, replayPath := steps ++ [act] }]
      else break
  finally
    driver.close

  let discList := discovered.toList
  let transList := transitions.toList
  let budgetExhausted := queue.any (fun p => !visitedUrls.contains p.url) || !clickPages.isEmpty
  if budgetExhausted then
    let pages := (queue.filter fun p => !visitedUrls.contains p.url).length
    let controls := clickPages.foldl (fun n p => n + p.controls.length) 0
    warnings := warnings ++ [s!"the budget ended with {pages} page(s) not visited and {controls} control(s) not pressed"]
  warnings := warnings ++ gaps.warnings ++ (← driver.warnings)
  let coverage ← write discList transList maps errors.toList warnings pagesVisited urlsMatched
    statesExplored stepsExecuted failedSteps budgetExhausted false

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
    complete := coverage.complete && failedSteps == 0
    budgetExhausted
    mappedScreens
    orphanComponents
    codeDigest
    warnings
    failedSteps
  }

/-- The page's own requests that got an error answer, as `POST <address> answered 409`. -/
private def refusedRequests (snap : DriverSnapshot) : List String :=
  snap.networkEntries.filterMap fun n =>
    if ["fetch", "xhr"].contains n.resourceType && n.status >= 400 then
      some s!"{n.method} {(n.url.splitOn "?").headD ""} answered {n.status}"
    else none

private def factsOf (title : String) (snap : DriverSnapshot) : StateFacts :=
  { title, text := snap.text, markup := snap.markup, targets := snap.actions.map (·.target) }

/-- Run the complete Lean 4 verified BFS state-graph exploration in-process (Zero-Node, Zero-IPC). -/
def exploreApp (driver : AppDriver) (opts : ExploreOptions := {}) : IO ExploreSummary := do
  if opts.templateDedup then
    return ← runTemplateCrawl driver opts
  let screensDir := opts.outDir / "screens"
  IO.FS.createDirAll screensDir
  let web := driver.platform == "web" || driver.platform == "electron"
  let (targets, sourceWarnings) ← sourceTargets opts.sourceDir driver.platform

  let cfg : ExplorerConfig := {
    maxDepth := opts.maxDepth
    maxStates := opts.maxStates
    maxSteps := opts.maxSteps
    destructiveKeywords := opts.destructiveKeywords
  }
  let mut sess := initSession cfg
  let mut errors : Array CrawlErrorRecord := #[]
  let mut maps : StateMaps := {}
  let mut facts : Std.HashMap String StateFacts := {}
  let mut warnings : List String := sourceWarnings
  let mut gaps : Gaps := {}
  let mut quiet : Array QuietPress := #[]
  let mut refused : Array String := #[]
  let mut refusedKeys : Std.HashSet String := {}
  let mut failedSteps : Nat := 0
  let mut traceSteps : Array StepMarker := #[]
  let mut traceConsole : Array ConsoleEntry := #[]
  let mut traceNetwork : Array NetworkEntry := #[]
  let mut traceMotion : Array MotionSample := #[]

  -- Where opening a URL from a page (not from behind a control) leads; `none` when it failed.
  let mut opened : Std.HashMap String (Option String) := {}
  let mut seenLinks : Std.HashSet String := {}
  let mut scrolledLocations : Std.HashSet String := {}
  -- Links behind a control whose URL was already opened from a page: tried again only at the end.
  let mut later : List PendingWork := []
  let mut lastPass := false

  let createdAt ← nowIsoUtc
  let startMonoMs ← IO.monoMsNow
  let mut lastWriteMs := startMonoMs

  let write (sess : InteractiveSession) (maps : StateMaps) (errors : List CrawlErrorRecord)
      (warnings : List String) (failedSteps : Nat) (quiet : Array QuietPress) (refused : Array String)
      (budgetExhausted isPartial : Bool) : IO CoverageReport := do
    let coverage := auditCoverage targets sess.discovered sess.transitions budgetExhausted
    let durationMs := (← IO.monoMsNow) - startMonoMs
    let titled := sess.discovered.map (titleWithTriggers sess.transitions)
    writeReport (opts.outDir / "manifest.json")
      (buildManifestJson driver.startTarget driver.viewportWidth driver.viewportHeight
        sess.discovered.length 0 sess.stepsExecuted createdAt durationMs titled sess.transitions
        maps errors).pretty
    writeReport (opts.outDir / "qa-report.json")
      (buildQaReportJson driver.platform driver.startTarget sess.stepsExecuted titled sess.transitions
        (errors.map fun e => s!"{e.url}: {e.message}") coverage warnings failedSteps
        quiet refused isPartial).pretty
    pure coverage

  try
    driver.reset
    let startSnap ← driver.snapshot
    for e in startSnap.errors do errors := errors.push { url := startSnap.url, message := e }
    for c in startSnap.consoleEntries do traceConsole := traceConsole.push c
    for n in startSnap.networkEntries do traceNetwork := traceNetwork.push n
    for request in refusedRequests startSnap do
      refusedKeys := refusedKeys.insert request
      refused := refused.push s!"{request} (when the start page opened)"
    for m in startSnap.motionSamples do traceMotion := traceMotion.push m
    let startLoc :=
      if startSnap.httpStatus >= 400 then
        s!"error:http_{startSnap.httpStatus}:{startSnap.location}"
      else startSnap.location
    if startSnap.httpStatus >= 400 then
      errors := errors.push { url := startSnap.url, message := s!"HTTP {startSnap.httpStatus}" }
    let stateIdOf (location : String) (snap : DriverSnapshot) : String :=
      let sig := structureOf snap.tree
      makeStateId location (if web then sig ++ "\n" ++ controlsKey snap else sig) false
    let startId := stateIdOf startLoc startSnap
    maps := (maps.addState startId "page" startLoc (structureOf startSnap.tree)).addExample startId startSnap.url true
    facts := facts.insert startId (factsOf startSnap.title startSnap)
    if web then gaps := gaps.add startId startSnap
    try
      driver.screenshot (screensDir / (startId ++ ".png"))
    catch err =>
      errors := errors.push { url := startSnap.url, message := s!"screenshot {startId}: {err}" }

    sess := observeStart sess startId startSnap.title startLoc startSnap.actions
    for a in startSnap.actions do
      if a.kind == "navigate" then seenLinks := seenLinks.insert a.target
      if a.kind == "scroll_reveal" then scrolledLocations := scrolledLocations.insert startLoc
    progress opts.quiet s!"state[d=0] {startId} {startSnap.location} \"{startSnap.title}\""

    -- Deterministic Lean 4 BFS exploration loop
    let mut dirtyFromClick := false
    while sess.stepsExecuted < sess.config.maxSteps do
      if sess.queue.isEmpty then
        if later.isEmpty then break
        sess := { sess with queue := later }
        later := []
        lastPass := true
      let now ← IO.monoMsNow
      if now - lastWriteMs > 5000 then
        lastWriteMs := now
        let _ ← write sess maps errors.toList warnings failedSteps quiet refused true true
      let (cmd, sessNext) := popNext sess
      let sessBefore := sess
      sess := sessNext
      match cmd with
      | .done _ => break
      | .execute work =>
          let stepIdx := traceSteps.size
          let tStepStart := (← IO.monoMsNow) - startMonoMs
          let isPureNav := work.action.kind == "navigate" && work.replayPath.all (fun a => a.kind == "navigate")
          if web && work.action.kind == "navigate" then
            if let some dest? := opened.get? work.action.target then
              if isPureNav then
                -- Opening the same URL from a page again leads to the same state: no browser step
                sess := { sess with stepsExecuted := sessBefore.stepsExecuted }
                if let some toId := dest? then
                  let again : Transition := { fromState := work.fromState, action := work.action, toState := toId }
                  sess := { sess with transitions := addTransition sess.transitions again }
                continue
              else if !lastPass then
                sess := { sess with stepsExecuted := sessBefore.stepsExecuted }
                later := later ++ [work]
                continue
          -- The page right before the press, when scrolling to the control already changed it
          let mut approached? : Option DriverSnapshot := none
          let stepResult? : Except String DriverSnapshot ←
            try
              match driver.runPath with
              | some rp => Except.ok <$> rp work.replayPath work.action
              | none =>
                  if isPureNav then
                    if dirtyFromClick then
                      driver.reset
                      dirtyFromClick := false
                    driver.perform work.action
                    Except.ok <$> driver.snapshot
                  else
                    dirtyFromClick := true
                    driver.reset
                    for stepAct in work.replayPath do
                      driver.perform stepAct
                    approached? ← driver.approach work.action
                    driver.perform work.action
                    Except.ok <$> driver.snapshot
            catch err =>
              pure (Except.error (toString err))
          let tStepEnd := (← IO.monoMsNow) - startMonoMs
          let label := actionLabel work.action
          match stepResult? with
          | .error msg =>
              if isPureNav then opened := opened.insert work.action.target none
              if (msg.splitOn noPageMarker).length > 1 then
                warnings := warnings ++ [s!"{work.fromState} --[{label}]--> {msg}"]
                continue
              failedSteps := failedSteps + 1
              traceSteps := traceSteps.push {
                stepIndex := stepIdx, action := work.action, label := work.action.name,
                fromState := work.fromState, toState := "", tStartMs := tStepStart, tEndMs := tStepEnd
              }
              traceConsole := traceConsole.push { tMs := tStepEnd, level := "error", text := msg, stepIndex := some stepIdx }
              errors := errors.push { url := driver.startTarget, message := s!"step {work.fromState} --[{label}]--> {msg}" }
              progress opts.quiet s!"failed {work.fromState} --[{work.action.role} \"{label}\"]--> {msg}"
              sess := recordError sess work msg
          | .ok nextSnap =>
              for c in nextSnap.consoleEntries do traceConsole := traceConsole.push { c with stepIndex := some stepIdx }
              for n in nextSnap.networkEntries do traceNetwork := traceNetwork.push { n with stepIndex := some stepIdx }
              for m in nextSnap.motionSamples do traceMotion := traceMotion.push { m with stepIndex := some stepIdx }
              if web then
                for request in refusedRequests nextSnap do
                  if !refusedKeys.contains request then
                    refusedKeys := refusedKeys.insert request
                    refused := refused.push s!"{request} (after {work.fromState} --[{work.action.role} \"{label}\"])"
              -- On HTTP APIs, 400/401/403/405/422 are legitimate auth/validation boundary states,
              -- not crawl crashes; only 500+ (or 404 on guessed routes) are recorded as errors.
              let isFatalHttp :=
                if driver.platform == "http" then
                  nextSnap.httpStatus >= 500 || nextSnap.httpStatus == 404
                else nextSnap.httpStatus >= 400
              if isFatalHttp then
                let msg := s!"HTTP {nextSnap.httpStatus}"
                if isPureNav then opened := opened.insert work.action.target none
                traceSteps := traceSteps.push {
                  stepIndex := stepIdx, action := work.action, label := work.action.name,
                  fromState := work.fromState, toState := s!"error:http_{nextSnap.httpStatus}",
                  tStartMs := tStepStart, tEndMs := tStepEnd
                }
                errors := errors.push { url := nextSnap.url, message := msg }
                progress opts.quiet s!"error  {work.fromState} --[{work.action.role} \"{label}\"]--> {nextSnap.url} {msg}"
                sess := recordError sess work msg
                continue
              for e in nextSnap.errors do errors := errors.push { url := nextSnap.url, message := e }
              let isScroll := work.action.kind == "scroll_reveal"
              -- After scrolling, only what was not there before is new; the rest is explored already
              let origin := facts.getD work.fromState (factsOf startSnap.title startSnap)
              let origin := approached?.elim origin (factsOf origin.title ·)
              let approachedId? := approached?.map fun snap => stateIdOf snap.location snap
              let before := origin.targets
              let shown := if isScroll then nextSnap.actions.filter (!before.contains ·.target) else nextSnap.actions
              let toId :=
                if isScroll && !shown.any (fun a => a.kind != "navigate" && a.kind != "scroll_reveal") then work.fromState
                else
                  let id := stateIdOf nextSnap.location nextSnap
                  -- Only the scrolling changed the page, so the press leads nowhere
                  if approachedId? == some id then work.fromState else id
              let actions := shown.filter fun a =>
                a.kind != "scroll_reveal" || !scrolledLocations.contains nextSnap.location
              if actions.any (·.kind == "scroll_reveal") then
                scrolledLocations := scrolledLocations.insert nextSnap.location
              if isPureNav then opened := opened.insert work.action.target (some toId)
              traceSteps := traceSteps.push {
                stepIndex := stepIdx, action := work.action, label := work.action.name,
                fromState := work.fromState, toState := toId, tStartMs := tStepStart, tEndMs := tStepEnd
              }
              let isNew := !sessionHasState sess toId
              if web && !isNew && !isScroll then
                let press := s!"{work.fromState} --[{work.action.role} \"{label}\"]"
                if toId != work.fromState then
                  let other := newWords ((facts.get? toId).elim "" (·.text)) nextSnap.text
                  if !other.isEmpty then
                    quiet := quiet.push { effect := .textVariants, press := s!"{press}--> {toId} shows: {other}" }
                else if work.action.kind != "navigate" then
                  let passing := newWords origin.text (String.intercalate " " nextSnap.passingTexts)
                  quiet := quiet.push <|
                    if origin.text != nextSnap.text then { effect := .textOnlyChanges, press }
                    else if !passing.isEmpty then
                      { effect := .textOnlyChanges, press := s!"{press} showed for a moment: {passing}" }
                    else if origin.markup != nextSnap.markup then { effect := .markupOnlyChanges, press }
                    else { effect := .noEffect, press }
              let fromTitle := origin.title
              let displayTitle :=
                if work.action.kind != "navigate" &&
                   (nextSnap.title == fromTitle || fromTitle.startsWith (nextSnap.title ++ " · ")) &&
                   toId != work.fromState then
                  nextSnap.title ++ " · " ++ label
                else nextSnap.title
              maps := maps.addExample toId nextSnap.url true
              progress opts.quiet s!"edge   {work.fromState} --[{work.action.role} \"{label}\"]--> {toId}"
              if isNew && sess.discovered.length < sess.config.maxStates then
                progress opts.quiet s!"state[d={work.depth + 1}] {toId} {nextSnap.location} \"{displayTitle}\""
                maps := maps.addState toId (if work.action.kind == "navigate" then "page" else "state")
                  nextSnap.location (structureOf nextSnap.tree)
                facts := facts.insert toId (factsOf displayTitle nextSnap)
                if web then gaps := gaps.add toId nextSnap
                try
                  driver.screenshot (screensDir / (toId ++ ".png"))
                catch err =>
                  errors := errors.push { url := nextSnap.url, message := s!"screenshot {toId}: {err}" }
              sess := recordOutcome sess work toId displayTitle nextSnap.location actions
              -- A known state can show links it did not show before ("Load more"): follow those too
              if web && !isNew then
                let fresh := actions.filter fun a => a.kind == "navigate" && !seenLinks.contains a.target
                let more := enqueueActionsFor sess.config toId (work.depth + 1)
                  (work.replayPath ++ [work.action]) fresh
                sess := { sess with queue := sess.queue ++ more }
              for a in actions do
                if a.kind == "navigate" then seenLinks := seenLinks.insert a.target
  finally
    driver.close

  let durationMs := (← IO.monoMsNow) - startMonoMs
  -- What is left of the last pass only leads to pages that were explored from elsewhere
  let budgetExhausted := sess.budgetExhausted || (!sess.queue.isEmpty && !lastPass)
  let unchecked := later.length + (if lastPass then sess.queue.length else 0)
  if unchecked > 0 then
    warnings := warnings ++ [s!"{unchecked} link(s) to pages that were already explored were not opened again from a state behind a control"]
  if budgetExhausted && !sess.queue.isEmpty then
    warnings := warnings ++ [s!"the step budget ended with {sess.queue.length} action(s) not tried"]
  warnings := warnings ++ gaps.warnings ++ (← driver.warnings)
  let gone := errors.toList.countP fun e => (e.message.splitOn "not_found:").length > 1
  if web && gone > 0 && !opts.hasResetCmd then
    warnings := warnings ++ [s!"{gone} step(s) failed because a control seen earlier was gone. If presses save data on a server, put it back before every replay with --reset-cmd (resetCmd)"]
  let coverage ← write sess maps errors.toList warnings failedSteps quiet refused budgetExhausted false

  -- Passive Causal Trace persisted on every explore_app run (`outDir/trace/`)
  let passiveId := (fnv1a64Hex (driver.startTarget ++ ":" ++ createdAt) |>.take 10).toString
  let passiveBase : TraceBundle := {
    id := passiveId, platform := driver.platform, target := driver.startTarget,
    createdAt, durationMs, fps := 0,
    steps := traceSteps.toList,
    console := attributeConsole traceSteps.toList traceConsole.toList,
    network := attributeNetwork traceSteps.toList traceNetwork.toList,
    motion := attributeMotion traceSteps.toList traceMotion.toList
  }
  let passiveAnoms := detectTraceAnomalies passiveBase 1500 []
  let passiveBundle := { passiveBase with anomalies := passiveAnoms }
  let passiveAudit := auditMotion passiveBundle.motion none
  let passiveBugs := buildBugBundles passiveBundle (traceSteps.toList.map (·.action)) []
  saveTraceBundle (opts.outDir / "trace") passiveBundle passiveAudit passiveBugs none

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
    complete := coverage.complete && failedSteps == 0
    budgetExhausted
    mappedScreens
    orphanComponents
    codeDigest
    warnings
    failedSteps
  }

/-- Explore a source repository statically (`--platform code`) using `Flowshot.Codeflow.FlowDiscovery`:
    automatically discovers the stitched inter-procedural algorithm graph, finite state machines,
    execution paths, error paths, and dead blocks, and persists standard `manifest.json`,
    `qa-report.json`, `code-graph.json`, `algorithm-graph.json`, `algorithm.mmd`, and
    per-node `screens/<id>.png.txt` cards so `flowshot path`, `flowshot topology`, `flowshot tui`,
    `flowshot view`, and MCP work seamlessly on static code graphs! -/
def exploreCodeRepository (sourceDir outDir : System.FilePath) (opts : FlowDiscoveryOptions := {})
    (quiet : Bool := false) : IO (ExploreSummary × CodeflowIR × CodeFlowDiscoveryReport) := do
  let screensDir := outDir / "screens"
  IO.FS.createDirAll screensDir
  let createdAt ← nowIsoUtc
  let startMonoMs ← IO.monoMsNow
  let ir ← analyzeDirectory sourceDir [outDir.toString]
  let (report, states, transitions) := discoverCodeStateGraph ir opts
  let durationMs := (← IO.monoMsNow) - startMonoMs

  let mut maps : StateMaps := {}
  let nodeById : Std.HashMap String AlgorithmNode :=
    report.graph.nodes.foldl (fun m n => m.insert n.id n) {}

  for st in states do
    let nd? := nodeById.get? st.id
    let ndKind := (nd?.map (·.kind)).getD "state"
    maps := (maps.addExample st.id st.location true).addState st.id
      (if ndKind == "entry" then "page" else "state") st.location
      (fnv1a64Hex (st.id ++ "|" ++ st.location))
    if let some nd := nd? then
      let card :=
        s!"# {nd.qualifiedName} ({nd.kind})\n" ++
        s!"File: {nd.file}:{nd.line}\n" ++
        s!"Label: {nd.label}\n" ++
        (match nd.detail with | some d => s!"Code: {d}\n" | none => "") ++
        (match nd.calleeSymbolId with | some cid => s!"Callee: {cid}\n" | none => "")
      IO.FS.writeFile (screensDir / (st.id ++ ".png.txt")) card

  let coverage := auditCoverage [] states transitions (report.graph.nodes.length >= opts.maxNodes)
  let manifestJson := buildManifestJson sourceDir.toString 1280 800
    states.length 0 transitions.length createdAt durationMs states transitions
    maps []
  let deadErrors := report.deadBlocks.map fun d =>
    s!"dead-block {d.file}:{d.line} ({d.qualifiedName}): unreachable `{d.label}`"
  let qaJson := buildQaReportJson "code" sourceDir.toString transitions.length
    states transitions deadErrors coverage
  IO.FS.writeFile (outDir / "manifest.json") manifestJson.pretty
  IO.FS.writeFile (outDir / "qa-report.json") qaJson.pretty
  let algSerialized := if report.graph.nodes.length > 200 then (toJson report).compress else (toJson report).pretty
  IO.FS.writeFile (outDir / "algorithm-graph.json") algSerialized
  IO.FS.writeFile (outDir / "algorithm.mmd") (emitAlgorithmMermaid report)

  -- Fast O(V+E) code-graph.json serialization reusing the already-analyzed `ir` and direct
  -- `AlgorithmNode -> (moduleId, symbolId)` links (avoids duplicate analysis & O(V*E^2) closure).
  let mut compByMod : Std.HashMap String (List String) := {}
  for c in ir.components do
    compByMod := compByMod.insert c.moduleId ((compByMod.getD c.moduleId []) ++ [c.id])
  let mut linksJson : Array Json := #[]
  let mut mappedIds : Array String := #[]
  let mut unmappedIds : Array String := #[]
  let mut reachedComps : Std.HashSet String := {}
  for st in states do
    match nodeById.get? st.id with
    | some nd =>
        if nd.moduleId == "mod:root" then
          unmappedIds := unmappedIds.push st.id
        else
          mappedIds := mappedIds.push st.id
          let cids := compByMod.getD nd.moduleId []
          for cid in cids do reachedComps := reachedComps.insert cid
          linksJson := linksJson.push (Json.mkObj [
            ("stateId", toJson st.id), ("title", toJson st.title), ("location", toJson st.location),
            ("depth", toJson st.depth), ("matchedTargetIds", toJson ([] : List String)),
            ("entryModules", toJson [nd.moduleId]), ("reachableModules", toJson [nd.moduleId]),
            ("entryComponents", toJson cids), ("reachableComponents", toJson cids),
            ("handlerSymbols", toJson [nd.symbolId]), ("reachableSymbols", toJson [nd.symbolId])
          ])
    | none =>
        unmappedIds := unmappedIds.push st.id
  let orphanComps := ir.components.filter (fun c => !reachedComps.contains c.id) |>.map (·.id)
  let codeGraphBundle := Json.mkObj [
    ("version", toJson (1 : Nat)),
    ("sourceDir", toJson sourceDir.toString),
    ("ir", Json.mkObj [
      ("projectName", toJson ir.projectName),
      ("languages", toJson ir.languages),
      ("digest", toJson ir.digest),
      ("moduleCount", toJson ir.modules.length),
      ("symbolCount", toJson ir.symbols.length),
      ("componentCount", toJson ir.components.length),
      ("callEdgeCount", toJson ir.callEdges.length)
    ]),
    ("linkReport", Json.mkObj [
      ("links", Json.arr linksJson),
      ("mappedStateIds", toJson mappedIds.toList),
      ("unmappedStateIds", toJson unmappedIds.toList),
      ("orphanComponentIds", toJson orphanComps),
      ("orphanModuleIds", toJson ([] : List String)),
      ("digest", toJson report.digest)
    ])
  ]
  let cgSerialized := if states.length > 100 then codeGraphBundle.compress else codeGraphBundle.pretty
  IO.FS.writeFile (outDir / "code-graph.json") cgSerialized

  if !quiet then
    IO.println s!"codeflow {sourceDir}: {states.length} algorithm nodes, {transitions.length} edges, {report.stateMachines.length} state machines, {report.deadBlocks.length} dead blocks"

  pure ({
    outDir
    platform := "code"
    startTarget := sourceDir.toString
    discoveredCount := states.length
    transitionCount := transitions.length
    stepsExecuted := transitions.length
    errorCount := report.deadBlocks.length
    complete := report.deadBlocks.isEmpty && report.graph.nodes.length < opts.maxNodes
    budgetExhausted := report.graph.nodes.length >= opts.maxNodes
    mappedScreens := mappedIds.size
    orphanComponents := orphanComps.length
    codeDigest := some report.digest
  }, ir, report)

end Flowshot.Runtime.Explore
