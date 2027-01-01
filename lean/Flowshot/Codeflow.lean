import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Coverage

namespace Flowshot.Codeflow

open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Coverage

-- ============================================================================
-- Deterministic 64-bit FNV-1a Hashing
-- ============================================================================

private def hexDigit (n : Nat) : Char :=
  match n % 16 with
  | 0 => '0' | 1 => '1' | 2 => '2' | 3 => '3'
  | 4 => '4' | 5 => '5' | 6 => '6' | 7 => '7'
  | 8 => '8' | 9 => '9' | 10 => 'a' | 11 => 'b'
  | 12 => 'c' | 13 => 'd' | 14 => 'e' | _ => 'f'

private def u64ToHexLoop (v : UInt64) : Nat → List Char → List Char
  | 0, acc => acc
  | n + 1, acc =>
      let nib := (v &&& 0xf).toNat
      u64ToHexLoop (v >>> 4) n (hexDigit nib :: acc)

/-- 64-bit FNV-1a hash over UTF-8 bytes of a string. -/
def fnv1a64 (input : String) : UInt64 :=
  let offsetBasis : UInt64 := 0xcbf29ce484222325
  let prime : UInt64 := 0x100000001b3
  input.toUTF8.foldl (fun h b => (h ^^^ b.toUInt64) * prime) offsetBasis

/-- 16-character lowercase hexadecimal FNV-1a digest. -/
def fnv1a64Hex (input : String) : String :=
  String.ofList (u64ToHexLoop (fnv1a64 input) 16 [])

theorem fnv1a64Hex_deterministic {a b : String} (h : a = b) :
    fnv1a64Hex a = fnv1a64Hex b :=
  congrArg fnv1a64Hex h

-- ============================================================================
-- Code Graph IR Types
-- ============================================================================

structure CodeModule where
  id : String
  path : String
  language : String
  symbolIds : List String
  deriving Repr, BEq, Inhabited

structure CodeEdge where
  fromId : String
  toId : String
  kind : String
  deriving Repr, BEq, Inhabited

structure CodeSymbol where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  startLine : Nat
  endLine : Nat
  deriving Repr, BEq, Inhabited

structure CodeComponent where
  id : String
  moduleId : String
  name : String
  framework : String
  symbolId : Option String := none
  startLine : Nat
  endLine : Nat
  deriving Repr, BEq, Inhabited

structure CodeGraph where
  modules : List CodeModule
  moduleEdges : List CodeEdge
  symbols : List CodeSymbol
  callEdges : List CodeEdge
  components : List CodeComponent
  componentEdges : List CodeEdge
  deriving Repr, BEq, Inhabited

-- ============================================================================
-- Deterministic Path & Identifier Matching
-- ============================================================================

/-- Normalize path separators, leading `./`, and leading `/`. -/
def normalizeRelPath (raw : String) : String :=
  let slashed := raw.replace "\\" "/"
  let noDot := if slashed.startsWith "./" then (slashed.drop 2).toString else slashed
  if noDot.startsWith "/" then (noDot.drop 1).toString else noDot

/-- True when a module path corresponds to a static target `sourceFile` or changed path.
    Requires exact equality when either path is a bare filename without a directory slash
    (preventing root `utils.ts` from colliding with `src/lib/utils.ts`), while supporting
    monorepo path prefixes (`apps/web/src/routes/index.tsx` vs `src/routes/index.tsx`). -/
def pathMatchesSourceFile (modPath sourceFile : String) : Bool :=
  let m := normalizeRelPath modPath
  let s := normalizeRelPath sourceFile
  if m.isEmpty || s.isEmpty then false
  else if m == s then true
  else if m.contains '/' && s.contains '/' then
    m.endsWith ("/" ++ s) || s.endsWith ("/" ++ m)
  else
    false

/-- Case-insensitive substring check (`containsSubstr` helper). -/
def containsIgnoreCase (haystack needle : String) : Bool :=
  let h := haystack.toLower
  let n := needle.toLower
  if n.isEmpty then false else (h.splitOn n).length > 1

/-- Convert an action name (e.g. `"Open settings"`, `"Sign in"`) into a compact lowercase
    alphanumeric stem (e.g. `"opensettings"`, `"signin"`) for matching handler/component names. -/
def compactAlphaNum (raw : String) : String :=
  String.ofList (raw.toLower.toList.filter fun c => c.isAlpha || c.isDigit)

/-- Match a code symbol name against a UI trigger label without false-positive short substring collisions
    (e.g., `act` inside `"Activity Workflows..."` or `ranOut` inside long prose). -/
def symbolMatchesTrigger (symName triggerName : String) : Bool :=
  let s := compactAlphaNum symName
  let words := (triggerName.splitOn " ").filter (fun w => !w.trimAscii.toString.isEmpty)
  let tFull := compactAlphaNum triggerName
  let tShort := compactAlphaNum (String.intercalate " " (words.take 3))
  if s.length < 5 || tShort.length < 4 then false
  else
    let matchStem (t : String) : Bool :=
      t.length >= 4 &&
        (s == t || s.endsWith t || s.startsWith t ||
         (s.length >= 6 && (t == s || t.startsWith s)))
    matchStem tFull || matchStem tShort

-- ============================================================================
-- Bounded BFS Graph Reachability (Forward & Reverse)
-- ============================================================================

def expandStep (edges : List CodeEdge) (current : List String) : List String :=
  let next := edges.foldl (fun acc e =>
    if current.contains e.fromId then e.toId :: acc else acc) current
  dedupSorted next

def expandReverseStep (edges : List CodeEdge) (current : List String) : List String :=
  let next := edges.foldl (fun acc e =>
    if current.contains e.toId then e.fromId :: acc else acc) current
  dedupSorted next

def reachableLoop (edges : List CodeEdge) : Nat → List String → List String
  | 0, acc => dedupSorted acc
  | n + 1, acc =>
      let next := expandStep edges acc
      if next.length == acc.length then next
      else reachableLoop edges n next

def reverseReachableLoop (edges : List CodeEdge) : Nat → List String → List String
  | 0, acc => dedupSorted acc
  | n + 1, acc =>
      let next := expandReverseStep edges acc
      if next.length == acc.length then next
      else reverseReachableLoop edges n next

/-- Transitive forward reachability from `seeds` along directed `edges` (bounded by `edges.length + 1` steps). -/
def reachableNodes (edges : List CodeEdge) (seeds : List String) : List String :=
  reachableLoop edges (edges.length + 1) (dedupSorted seeds)

/-- Transitive reverse reachability from `seeds` along directed `edges` (all transitive dependents/importers). -/
def reverseReachableNodes (edges : List CodeEdge) (seeds : List String) : List String :=
  reverseReachableLoop edges (edges.length + 1) (dedupSorted seeds)

private theorem foldl_mem_of_init {α : Type} (f : List String → α → List String)
    (hf : ∀ acc a x, x ∈ acc → x ∈ f acc a) (xs : List α) (init : List String) (x : String)
    (hx : x ∈ init) : x ∈ xs.foldl f init := by
  induction xs generalizing init with
  | nil => exact hx
  | cons a rest ih =>
      exact ih (f init a) (hf init a x hx)

theorem expandStep_mem_of_mem (edges : List CodeEdge) (current : List String) (x : String)
    (hx : x ∈ current) : x ∈ expandStep edges current := by
  unfold expandStep
  rw [dedupSorted_mem_iff]
  refine foldl_mem_of_init _ ?_ edges current x hx
  intro acc e y hy
  split <;> simp [hy]

theorem expandReverseStep_mem_of_mem (edges : List CodeEdge) (current : List String) (x : String)
    (hx : x ∈ current) : x ∈ expandReverseStep edges current := by
  unfold expandReverseStep
  rw [dedupSorted_mem_iff]
  refine foldl_mem_of_init _ ?_ edges current x hx
  intro acc e y hy
  split <;> simp [hy]

/-- Every edge leaving a currently reached node adds its target in one `expandStep`. -/
theorem expandStep_complete (edges : List CodeEdge) (current : List String) (e : CodeEdge)
    (he : e ∈ edges) (hfrom : e.fromId ∈ current) :
    e.toId ∈ expandStep edges current := by
  unfold expandStep
  rw [dedupSorted_mem_iff]
  have hFold : ∀ (es : List CodeEdge) (init : List String),
      (e ∈ es ∨ e.toId ∈ init) →
      e.toId ∈ es.foldl (fun acc ed => if current.contains ed.fromId then ed.toId :: acc else acc) init := by
    intro es
    induction es with
    | nil =>
        intro init h
        cases h with
        | inl h1 => cases h1
        | inr h2 => exact h2
    | cons hd tl ih =>
        intro init h
        apply ih
        cases h with
        | inl h1 =>
            rcases List.mem_cons.mp h1 with rfl | htl
            · exact Or.inr (by simp [hfrom])
            · exact Or.inl htl
        | inr h2 =>
            apply Or.inr
            dsimp
            split <;> simp [h2]
  exact hFold edges current (Or.inl he)

/-- Every edge entering a currently impacted node adds its source in one `expandReverseStep`. -/
theorem expandReverseStep_complete (edges : List CodeEdge) (current : List String) (e : CodeEdge)
    (he : e ∈ edges) (hto : e.toId ∈ current) :
    e.fromId ∈ expandReverseStep edges current := by
  unfold expandReverseStep
  rw [dedupSorted_mem_iff]
  have hFold : ∀ (es : List CodeEdge) (init : List String),
      (e ∈ es ∨ e.fromId ∈ init) →
      e.fromId ∈ es.foldl (fun acc ed => if current.contains ed.toId then ed.fromId :: acc else acc) init := by
    intro es
    induction es with
    | nil =>
        intro init h
        cases h with
        | inl h1 => cases h1
        | inr h2 => exact h2
    | cons hd tl ih =>
        intro init h
        apply ih
        cases h with
        | inl h1 =>
            rcases List.mem_cons.mp h1 with rfl | htl
            · exact Or.inr (by simp [hto])
            · exact Or.inl htl
        | inr h2 =>
            apply Or.inr
            dsimp
            split <;> simp [h2]
  exact hFold edges current (Or.inl he)

theorem reachableLoop_mem_of_mem (edges : List CodeEdge) (fuel : Nat) (acc : List String)
    (x : String) (hx : x ∈ acc) : x ∈ reachableLoop edges fuel acc := by
  induction fuel generalizing acc with
  | zero =>
      simpa [reachableLoop, dedupSorted_mem_iff] using hx
  | succ n ih =>
      simp only [reachableLoop]
      have hstep : x ∈ expandStep edges acc := expandStep_mem_of_mem edges acc x hx
      by_cases hlen : (expandStep edges acc).length == acc.length
      · simp [hlen, hstep]
      · simp [hlen]
        exact ih (expandStep edges acc) hstep

theorem reverseReachableLoop_mem_of_mem (edges : List CodeEdge) (fuel : Nat) (acc : List String)
    (x : String) (hx : x ∈ acc) : x ∈ reverseReachableLoop edges fuel acc := by
  induction fuel generalizing acc with
  | zero =>
      simpa [reverseReachableLoop, dedupSorted_mem_iff] using hx
  | succ n ih =>
      simp only [reverseReachableLoop]
      have hstep : x ∈ expandReverseStep edges acc := expandReverseStep_mem_of_mem edges acc x hx
      by_cases hlen : (expandReverseStep edges acc).length == acc.length
      · simp [hlen, hstep]
      · simp [hlen]
        exact ih (expandReverseStep edges acc) hstep

/-- Every seed node is guaranteed to belong to its forward reachable set. -/
theorem reachableNodes_seed_mem (edges : List CodeEdge) (seeds : List String) (x : String)
    (hx : x ∈ seeds) : x ∈ reachableNodes edges seeds := by
  unfold reachableNodes
  exact reachableLoop_mem_of_mem edges (edges.length + 1) (dedupSorted seeds) x
    ((dedupSorted_mem_iff x seeds).mpr hx)

/-- Every seed node is guaranteed to belong to its reverse reachable (impacted) set. -/
theorem reverseReachableNodes_seed_mem (edges : List CodeEdge) (seeds : List String) (x : String)
    (hx : x ∈ seeds) : x ∈ reverseReachableNodes edges seeds := by
  unfold reverseReachableNodes
  exact reverseReachableLoop_mem_of_mem edges (edges.length + 1) (dedupSorted seeds) x
    ((dedupSorted_mem_iff x seeds).mpr hx)

theorem reachableNodes_deterministic {e₁ e₂ : List CodeEdge} {s₁ s₂ : List String}
    (he : e₁ = e₂) (hs : s₁ = s₂) :
    reachableNodes e₁ s₁ = reachableNodes e₂ s₂ := by
  subst he; subst hs; rfl

-- ============================================================================
-- Verified Screen/State ↔ Code Linker
-- ============================================================================

structure ScreenCodeLink where
  stateId : String
  title : String
  location : String
  depth : Nat
  replayPath : List Action
  matchedTargetIds : List String
  entryModules : List String
  reachableModules : List String
  entryComponents : List String
  reachableComponents : List String
  handlerSymbols : List String
  reachableSymbols : List String
  deriving Repr, BEq, Inhabited

structure CodeLinkReport where
  links : List ScreenCodeLink
  mappedStateIds : List String
  unmappedStateIds : List String
  orphanComponentIds : List String
  orphanModuleIds : List String
  digest : String
  deriving Repr, BEq, Inhabited

/-- True when `normPath` is a standard frontend SPA entry file (`src/main.*`, `src/App.*`, etc.),
    excluding backend entrypoints under `server/`, `api/`, or `backend/`. -/
def isSpaEntryPath (normPath : String) : Bool :=
  let lower := normPath.toLower
  if lower.startsWith "server/" || lower.startsWith "api/" || lower.startsWith "backend/" ||
     (lower.splitOn "/server/").length > 1 || (lower.splitOn "/api/").length > 1 ||
     (lower.splitOn "/backend/").length > 1 then
    false
  else
    lower == "src/main.ts" || lower == "src/main.tsx" || lower == "src/main.js" || lower == "src/main.jsx" ||
    lower == "src/app.ts" || lower == "src/app.js" ||
    lower == "src/app.svelte" || lower == "src/app.tsx" || lower == "src/app.jsx" || lower == "src/app.vue" ||
    lower == "main.ts" || lower == "main.tsx" || lower == "main.js" || lower == "main.jsx" ||
    lower == "app.ts" || lower == "app.js" ||
    lower == "app.svelte" || lower == "app.tsx" || lower == "app.jsx" || lower == "app.vue" ||
    lower.endsWith "/src/main.ts" || lower.endsWith "/src/main.tsx" || lower.endsWith "/src/main.js" || lower.endsWith "/src/main.jsx" ||
    lower.endsWith "/src/app.ts" || lower.endsWith "/src/app.js" ||
    lower.endsWith "/src/app.svelte" || lower.endsWith "/src/app.tsx" || lower.endsWith "/src/app.jsx" || lower.endsWith "/src/app.vue"

/-- Fallback matcher connecting a discovered location (e.g. `/about` or `board`) directly
    to a module path when no static route target matched. -/
def locationMatchesModulePath (location modPath : String) : Bool :=
  let base := stripQuery location
  let normPath := normalizeRelPath modPath
  let lowerMod := normPath.toLower
  -- Direct `<file>:<line>#<kind>` match for static Codeflow (`--platform code`) algorithm states
  if (location.splitOn "#").length >= 2 && (location.splitOn ":").length >= 2 then
    let filePart := (location.splitOn ":").headD ""
    let normFile := normalizeRelPath filePart
    !normFile.isEmpty && (normFile.toLower == lowerMod || lowerMod.endsWith ("/" ++ normFile.toLower))
  else if base == "/" then
    isSpaEntryPath normPath ||
    lowerMod.endsWith "/routes/index.tsx" || lowerMod.endsWith "/routes/index.ts" ||
    lowerMod.endsWith "/routes/index.jsx" || lowerMod.endsWith "/routes/index.js" ||
    lowerMod.endsWith "/pages/index.tsx" || lowerMod.endsWith "/pages/index.ts" ||
    lowerMod.endsWith "/pages/index.jsx" || lowerMod.endsWith "/pages/index.js" ||
    lowerMod.endsWith "/pages/index.astro" || lowerMod.endsWith "/pages/index.vue" ||
    lowerMod.endsWith "/pages/index.svelte" ||
    lowerMod.endsWith "/app/page.tsx" || lowerMod.endsWith "/app/page.ts" ||
    lowerMod.endsWith "/app/page.jsx" || lowerMod.endsWith "/app/page.js" ||
    lowerMod.endsWith "/routes/+page.svelte" ||
    lowerMod == "index.tsx" || lowerMod == "page.tsx" || lowerMod == "+page.svelte"
  else
    let segments := (base.splitOn "/").filter fun seg => !seg.isEmpty && !seg.startsWith ":"
    match segments.reverse with
    | [] => false
    | last :: _ =>
        let stem := last.toLower
        stem.length >= 2 &&
          (lowerMod.endsWith ("/" ++ stem ++ ".tsx") ||
           lowerMod.endsWith ("/" ++ stem ++ ".ts") ||
           lowerMod.endsWith ("/" ++ stem ++ ".jsx") ||
           lowerMod.endsWith ("/" ++ stem ++ ".vue") ||
           lowerMod.endsWith ("/" ++ stem ++ ".svelte") ||
           lowerMod.endsWith ("/" ++ stem ++ ".astro") ||
           lowerMod.endsWith ("/" ++ stem ++ ".kt") ||
           lowerMod.endsWith ("/" ++ stem ++ ".swift") ||
           lowerMod.endsWith ("/" ++ stem ++ "/page.tsx") ||
           lowerMod.endsWith ("/" ++ stem ++ "/index.tsx") ||
           lowerMod.endsWith ("/" ++ stem ++ "/+page.svelte") ||
           lowerMod.endsWith ("." ++ stem ++ ".tsx"))

def triggerNamesOf (st : DiscoveredState) : List String :=
  match st.replayPath.reverse with
  | [] => []
  | last :: _ => [last.name]

/-- True when `layoutPath` is a framework layout module wrapping `childPath`
    (TanStack `__root.tsx` / flat `_prefix.tsx`, Next.js App Router `layout.tsx`,
    or SvelteKit `+layout.svelte`). -/
def isLayoutWrappingRoute (layoutPath childPath : String) : Bool :=
  let lp := normalizeRelPath layoutPath
  let cp := normalizeRelPath childPath
  if lp == cp then false
  else
    -- 1. TanStack root layout (`.../routes/__root.tsx` wraps every `.../routes/*`)
    let tanstackRoot :=
      match lp.splitOn "/routes/__root." with
      | [prefixDir, _] => cp.startsWith (prefixDir ++ "/routes/")
      | _ =>
          if lp.startsWith "routes/__root." then cp.startsWith "routes/"
          else false
    -- 2. TanStack flat pathless layout (`.../routes/_app.tsx` wraps `.../routes/_app.*.tsx`,
    --    and nested `.../routes/_app._settings.tsx` wraps `.../routes/_app._settings.*.tsx`)
    let tanstackFlat :=
      let lpParts := lp.splitOn "/"
      let cpParts := cp.splitOn "/"
      match lpParts.reverse, cpParts.reverse with
      | lFile :: lDirRev, cFile :: cDirRev =>
          if lDirRev == cDirRev && !lFile.startsWith "__" then
            let baseOpt :=
              if lFile.endsWith ".tsx" then some (lFile.dropEnd 4).toString
              else if lFile.endsWith ".ts" then some (lFile.dropEnd 3).toString
              else none
            match baseOpt with
            | none => false
            | some base =>
                let segs := base.splitOn "."
                !segs.isEmpty && segs.all (fun s => s.startsWith "_" && !s.startsWith "__") &&
                  cFile.startsWith (base ++ ".")
          else false
      | _, _ => false
    -- 3. Next.js App Router (`<dir>/layout.tsx` wraps `<dir>/**/page.tsx`)
    let nextLayout :=
      let lpParts := lp.splitOn "/"
      match lpParts.reverse with
      | lFile :: lDirRev =>
          if lFile == "layout.tsx" || lFile == "layout.ts" || lFile == "layout.jsx" || lFile == "layout.js" then
            let dirPrefix := String.intercalate "/" lDirRev.reverse
            let inDir := if dirPrefix.isEmpty then true else cp.startsWith (dirPrefix ++ "/")
            inDir &&
              (cp.endsWith "/page.tsx" || cp.endsWith "/page.ts" || cp.endsWith "/page.jsx" || cp.endsWith "/page.js" ||
               cp == "page.tsx" || cp == "page.ts" || cp == "page.jsx" || cp == "page.js")
          else false
      | [] => false
    -- 4. SvelteKit (`<dir>/+layout.svelte` wraps `<dir>/**/+page.svelte`)
    let svelteLayout :=
      let lpParts := lp.splitOn "/"
      match lpParts.reverse with
      | lFile :: lDirRev =>
          if lFile == "+layout.svelte" then
            let dirPrefix := String.intercalate "/" lDirRev.reverse
            let inDir := if dirPrefix.isEmpty then true else cp.startsWith (dirPrefix ++ "/")
            inDir && (cp.endsWith "/+page.svelte" || cp == "+page.svelte")
          else false
      | [] => false
    tanstackRoot || tanstackFlat || nextLayout || svelteLayout

/-- The file name is one that `isLayoutWrappingRoute` accepts as a layout. -/
def canBeLayout (path : String) : Bool :=
  let file := ((normalizeRelPath path).splitOn "/").getLast?.getD ""
  file.startsWith "_" || file.startsWith "layout." || file == "+layout.svelte"

/-- Synthesize framework layout-inheritance edges (`childRoute -> layout`) so screens and
    change-impact analysis automatically include enclosing shell/layout modules. -/
def layoutModuleEdges (modules : List CodeModule) : List CodeEdge :=
  -- Every pair of modules is too many to compare, and only these few can be a layout
  let layouts := modules.filter (fun m => canBeLayout m.path)
  modules.flatMap (fun child =>
    (layouts.filter (fun layout => isLayoutWrappingRoute layout.path child.path)).map (fun layout =>
      { fromId := child.id, toId := layout.id, kind := "layout" }))

def effectiveModuleEdges (graph : CodeGraph) : List CodeEdge :=
  graph.moduleEdges ++ layoutModuleEdges graph.modules

theorem isLayoutWrappingRoute_irrefl (p : String) :
    isLayoutWrappingRoute p p = false := by
  simp [isLayoutWrappingRoute]

theorem layoutModuleEdges_deterministic {m₁ m₂ : List CodeModule} (h : m₁ = m₂) :
    layoutModuleEdges m₁ = layoutModuleEdges m₂ :=
  congrArg layoutModuleEdges h

theorem effectiveModuleEdges_preserves_explicit (graph : CodeGraph) (e : CodeEdge)
    (he : e ∈ graph.moduleEdges) : e ∈ effectiveModuleEdges graph :=
  List.mem_append.mpr (Or.inl he)

/-- Link a single discovered UI state/screen to its entry modules, transitive module graph,
    UI component subtree, trigger-matched handlers, and transitive call graph. -/
def linkSingleState (targets : List StaticTarget) (graph : CodeGraph) (st : DiscoveredState) :
    ScreenCodeLink :=
  let matchedTargets := targets.filter (fun t => stateMatchesTarget st t)
  let matchedTargetIds := dedupSorted (matchedTargets.map (·.id))
  let exactTargetModules :=
    graph.modules.filter (fun m =>
      matchedTargets.any (fun t => normalizeRelPath m.path == normalizeRelPath t.sourceFile))
  let targetModules :=
    if !exactTargetModules.isEmpty then exactTargetModules
    else
      graph.modules.filter (fun m =>
        matchedTargets.any (fun t => pathMatchesSourceFile m.path t.sourceFile))
  let fallbackModObjs :=
    graph.modules.filter (fun m => locationMatchesModulePath st.location m.path)
  let spaFallbackObjs :=
    if targets.any (fun t => t.kind == "page" && t.pattern == "/") then
      graph.modules.filter (fun m => isSpaEntryPath (normalizeRelPath m.path))
    else
      []
  let entryModObjs :=
    if !targetModules.isEmpty then targetModules
    else if !fallbackModObjs.isEmpty then fallbackModObjs ++ spaFallbackObjs
    else spaFallbackObjs
  let entryModules := dedupSorted (entryModObjs.map (·.id))
  let reachableModules := reachableNodes (effectiveModuleEdges graph) entryModules
  let entryComps :=
    dedupSorted ((graph.components.filter (fun c => entryModules.contains c.moduleId)).map (·.id))
  let reachableCompsFromEdges := reachableNodes graph.componentEdges entryComps
  let reachableCompsInMods :=
    (graph.components.filter (fun c => reachableModules.contains c.moduleId)).map (·.id)
  let reachableComponents := dedupSorted (reachableCompsFromEdges ++ reachableCompsInMods)
  let triggers := triggerNamesOf st
  let entrySymIds :=
    (graph.symbols.filter (fun s => entryModules.contains s.moduleId)).map (·.id)
  let triggerMatchedSymIds :=
    if triggers.isEmpty then []
    else
      (graph.symbols.filter (fun s =>
        reachableModules.contains s.moduleId &&
        triggers.any (fun trig => symbolMatchesTrigger s.name trig))).map (·.id)
  let exportedEntrySymIds :=
    (graph.symbols.filter (fun s => entryModules.contains s.moduleId && s.exported)).map (·.id)
  let handlerSymbols :=
    dedupSorted (if triggerMatchedSymIds.isEmpty then exportedEntrySymIds else triggerMatchedSymIds)
  let seedSyms := dedupSorted (entrySymIds ++ handlerSymbols)
  let reachableSymbols := reachableNodes graph.callEdges seedSyms
  { stateId := st.id
  , title := st.title
  , location := st.location
  , depth := st.depth
  , replayPath := st.replayPath
  , matchedTargetIds
  , entryModules
  , reachableModules
  , entryComponents := entryComps
  , reachableComponents
  , handlerSymbols
  , reachableSymbols
  }

def isStateMapped (lnk : ScreenCodeLink) : Bool :=
  !lnk.entryModules.isEmpty || !lnk.entryComponents.isEmpty

def linkDigestInput (links : List ScreenCodeLink) (orphanComps orphanMods : List String) : String :=
  let linkSig := links.map (fun l =>
    l.stateId ++ ":" ++ joinComma l.entryModules ++ "|" ++
    joinComma l.reachableModules ++ "|" ++ joinComma l.reachableComponents ++ "|" ++
    joinComma l.handlerSymbols ++ "|" ++ joinComma l.reachableSymbols)
  joinComma linkSig ++ "||" ++ joinComma orphanComps ++ "||" ++ joinComma orphanMods

/-- Deterministically link all discovered UI states/screens to the codebase graph. -/
def linkScreensToCode (targets : List StaticTarget) (graph : CodeGraph)
    (discovered : List DiscoveredState) : CodeLinkReport :=
  let links := discovered.map (linkSingleState targets graph)
  let mappedStateIds := (links.filter isStateMapped).map (·.stateId)
  let unmappedStateIds := (links.filter (fun l => !isStateMapped l)).map (·.stateId)
  let allReachedComponents :=
    dedupSorted (links.foldl (fun acc l => l.reachableComponents ++ acc) [])
  let allReachedModules :=
    dedupSorted (links.foldl (fun acc l => l.reachableModules ++ acc) [])
  let orphanComponentIds :=
    dedupSorted ((graph.components.filter (fun c => !allReachedComponents.contains c.id)).map (·.id))
  let componentModuleIds := dedupSorted (graph.components.map (·.moduleId))
  let orphanModuleIds :=
    dedupSorted (componentModuleIds.filter (fun mid => !allReachedModules.contains mid))
  let digest := fnv1a64Hex (linkDigestInput links orphanComponentIds orphanModuleIds)
  { links
  , mappedStateIds
  , unmappedStateIds
  , orphanComponentIds
  , orphanModuleIds
  , digest
  }

private theorem filter_split_length {α : Type} (p : α → Bool) (xs : List α) :
    (xs.filter p).length + (xs.filter (fun x => !p x)).length = xs.length := by
  induction xs with
  | nil => simp
  | cons x rest ih =>
      cases h : p x <;> simp [h] <;> omega

/-- Linking is purely deterministic. -/
theorem linkScreensToCode_deterministic {t₁ t₂ : List StaticTarget} {g₁ g₂ : CodeGraph}
    {d₁ d₂ : List DiscoveredState} (ht : t₁ = t₂) (hg : g₁ = g₂) (hd : d₁ = d₂) :
    linkScreensToCode t₁ g₁ d₁ = linkScreensToCode t₂ g₂ d₂ := by
  subst ht; subst hg; subst hd; rfl

/-- Every discovered UI state gets an explicit code-link entry (zero silent drops). -/
theorem linkScreensToCode_length (targets : List StaticTarget) (graph : CodeGraph)
    (discovered : List DiscoveredState) :
    (linkScreensToCode targets graph discovered).links.length = discovered.length := by
  simp [linkScreensToCode]

/-- Mapped and unmapped states partition all discovered states with exact count. -/
theorem mapped_unmapped_exact_count (targets : List StaticTarget) (graph : CodeGraph)
    (discovered : List DiscoveredState) :
    (linkScreensToCode targets graph discovered).mappedStateIds.length +
    (linkScreensToCode targets graph discovered).unmappedStateIds.length =
    discovered.length := by
  simp only [linkScreensToCode, List.length_map]
  simpa [List.length_map] using
    filter_split_length isStateMapped (discovered.map (linkSingleState targets graph))

/-- No component listed as an orphan appears in any linked screen's reachable components. -/
theorem orphanComponents_disjoint_reached (targets : List StaticTarget) (graph : CodeGraph)
    (discovered : List DiscoveredState) (cid : String)
    (horph : cid ∈ (linkScreensToCode targets graph discovered).orphanComponentIds) :
    ∀ lnk ∈ (linkScreensToCode targets graph discovered).links,
      cid ∉ lnk.reachableComponents := by
  simp only [linkScreensToCode] at horph ⊢
  rw [dedupSorted_mem_iff] at horph
  rw [List.mem_map] at horph
  obtain ⟨c, hcFilt, hcEq⟩ := horph
  rw [List.mem_filter] at hcFilt
  have hNotAll :
      ((discovered.map (linkSingleState targets graph)).foldl
        (fun acc l => l.reachableComponents ++ acc) [] |> dedupSorted).contains c.id = false := by
    simpa using hcFilt.2
  intro lnk hLnk hInLnk
  have hInFold : ∀ (ls : List ScreenCodeLink) (init : List String),
      (lnk ∈ ls ∧ cid ∈ lnk.reachableComponents) ∨ cid ∈ init →
      cid ∈ ls.foldl (fun acc l => l.reachableComponents ++ acc) init := by
    intro ls
    induction ls with
    | nil =>
        intro init h
        cases h with
        | inl h1 => cases h1.1
        | inr h2 => exact h2
    | cons hd tl ih =>
        intro init h
        apply ih
        cases h with
        | inl h1 =>
            rcases List.mem_cons.mp h1.1 with rfl | htl
            · exact Or.inr (List.mem_append.mpr (Or.inl h1.2))
            · exact Or.inl ⟨htl, h1.2⟩
        | inr h2 =>
            exact Or.inr (List.mem_append.mpr (Or.inr h2))
  have hMem : cid ∈ (discovered.map (linkSingleState targets graph)).foldl
      (fun acc l => l.reachableComponents ++ acc) [] :=
    hInFold _ [] (Or.inl ⟨hLnk, hInLnk⟩)
  have hMemDedup : c.id ∈ dedupSorted ((discovered.map (linkSingleState targets graph)).foldl
      (fun acc l => l.reachableComponents ++ acc) []) := by
    rw [dedupSorted_mem_iff, hcEq]
    exact hMem
  have hContainsTrue :
      (dedupSorted ((discovered.map (linkSingleState targets graph)).foldl
        (fun acc l => l.reachableComponents ++ acc) [])).contains c.id = true :=
    List.contains_iff_mem.mpr hMemDedup
  rw [hNotAll] at hContainsTrue
  cases hContainsTrue

-- ============================================================================
-- Verified Change-Impact Analyzer (Code Diff → UI States & Replay Paths)
-- ============================================================================

structure ImpactedState where
  stateId : String
  title : String
  location : String
  depth : Nat
  replayPath : List Action
  reasons : List String
  /-- The state's title or location names the changed file, like "Share" for `SharePopover`: of all
      the states that import the change, these are the ones to look at first. -/
  namesChange : Bool := false
  deriving Repr, BEq, Inhabited

structure ImpactReport where
  changedModules : List String
  impactedModules : List String
  impactedStates : List ImpactedState
  /-- States whose modules are known and do not depend on the change. -/
  unaffectedStateCount : Nat
  /-- States that could not be cleared: no module is linked to them, or a changed path is not part
      of the analyzed source. -/
  unknownStateCount : Nat := 0
  /-- Changed paths that match no analyzed module (a typo, or a file outside the source directory). -/
  unmatchedPaths : List String := []
  digest : String
  deriving Repr, BEq, Inhabited

def hitModulesForLink (impactedModules : List String) (lnk : ScreenCodeLink) : List String :=
  dedupSorted ((lnk.entryModules ++ lnk.reachableModules).filter (fun m => impactedModules.contains m))

def linkHitsModules (impactedModules : List String) (lnk : ScreenCodeLink) : Bool :=
  !(hitModulesForLink impactedModules lnk).isEmpty

/-- Words of a file name that say what it shows: `SharePopover.svelte` gives `share`. -/
private def subjectWords (path : String) : List String :=
  let base := ((path.splitOn "/").getLast?.getD "").splitOn "." |>.headD ""
  let spaced := String.ofList (base.toList.flatMap fun c =>
    if c.isUpper then [' ', c.toLower] else if c.isAlphanum then [c] else [' '])
  let generic := ["popover", "dialog", "modal", "screen", "page", "view", "component", "index", "menu",
    "button", "panel", "route", "layout", "list", "item", "form", "card", "main", "test", "utils", "store"]
  (spaced.splitOn " ").filter fun w => w.length >= 4 && !generic.contains w

/-- Given changed source paths, compute the exact set of transitively impacted modules
    and every UI screen/state + deterministic replay path that depends on them. -/
def computeCodeImpact (changedPaths : List String) (graph : CodeGraph)
    (links : List ScreenCodeLink) : ImpactReport :=
  let changedModules :=
    dedupSorted ((graph.modules.filter (fun m =>
      changedPaths.any (fun p => pathMatchesSourceFile m.path p))).map (·.id))
  let impactedModules := reverseReachableNodes (effectiveModuleEdges graph) changedModules
  let hitLinks := links.filter (linkHitsModules impactedModules)
  let missLinks := links.filter (fun l => !linkHitsModules impactedModules l)
  let unmatchedPaths := changedPaths.filter fun p =>
    !graph.modules.any (fun m => pathMatchesSourceFile m.path p)
  let cleared (l : ScreenCodeLink) : Bool := unmatchedPaths.isEmpty && isStateMapped l
  let words := changedPaths.flatMap subjectWords
  let impactedStates := hitLinks.map (fun l =>
    { stateId := l.stateId
    , title := l.title
    , location := l.location
    , depth := l.depth
    , replayPath := l.replayPath
    , reasons := hitModulesForLink impactedModules l
    , namesChange := words.any fun w => (l.title.toLower ++ " " ++ l.location.toLower).contains w
    })
  let digest := fnv1a64Hex (joinComma impactedModules ++ "||" ++ joinComma (impactedStates.map (·.stateId)))
  { changedModules
  , impactedModules
  , impactedStates
  , unaffectedStateCount := (missLinks.filter cleared).length
  , unknownStateCount := (missLinks.filter (fun l => !cleared l)).length
  , unmatchedPaths
  , digest
  }

/-- Change-impact analysis is purely deterministic. -/
theorem computeCodeImpact_deterministic {p₁ p₂ : List String} {g₁ g₂ : CodeGraph}
    {l₁ l₂ : List ScreenCodeLink} (hp : p₁ = p₂) (hg : g₁ = g₂) (hl : l₁ = l₂) :
    computeCodeImpact p₁ g₁ l₁ = computeCodeImpact p₂ g₂ l₂ := by
  subst hp; subst hg; subst hl; rfl

/-- Soundness & completeness of change-impact analysis:
    a state ID is reported in `impactedStates` if and only if some linked screen with that ID
    intersects the reverse-reachable impacted module set. -/
theorem computeCodeImpact_sound_and_complete (changedPaths : List String) (graph : CodeGraph)
    (links : List ScreenCodeLink) (sid : String) :
    sid ∈ (computeCodeImpact changedPaths graph links).impactedStates.map (·.stateId) ↔
      ∃ lnk' ∈ links, lnk'.stateId = sid ∧
        linkHitsModules (computeCodeImpact changedPaths graph links).impactedModules lnk' = true := by
  simp only [computeCodeImpact, List.map_map, List.mem_map, List.mem_filter, Function.comp]
  constructor
  · rintro ⟨l, ⟨hIn, hHit⟩, hId⟩
    exact ⟨l, hIn, hId, hHit⟩
  · rintro ⟨l, hIn, hId, hHit⟩
    exact ⟨l, ⟨hIn, hHit⟩, hId⟩

/-- Impacted, unaffected, and unknown states partition all linked screens with exact count. -/
theorem computeCodeImpact_partition (changedPaths : List String) (graph : CodeGraph)
    (links : List ScreenCodeLink) :
    (computeCodeImpact changedPaths graph links).impactedStates.length +
    (computeCodeImpact changedPaths graph links).unaffectedStateCount +
    (computeCodeImpact changedPaths graph links).unknownStateCount =
    links.length := by
  simp only [computeCodeImpact, List.length_map]
  rw [Nat.add_assoc, filter_split_length]
  exact filter_split_length (linkHitsModules _) links

-- ============================================================================
-- Verified Semantic Zoom Projection (L0 Architecture / L1 Call Graph / L2 Component Focus)
-- ============================================================================

structure ZoomProjectionNode where
  id : String
  label : String
  kind : String
  moduleId : String
  deriving Repr, BEq, Inhabited

structure ZoomProjection where
  level : Nat
  focusId : Option String
  nodes : List ZoomProjectionNode
  edges : List CodeEdge
  digest : String
  deriving Repr, BEq, Inhabited

def edgeDigestList (edges : List CodeEdge) : String :=
  joinComma (edges.map (fun e => e.fromId ++ "->" ++ e.toId ++ ":" ++ e.kind))

/-- Deterministically project `CodeGraph` to semantic zoom level 0 (module architecture),
    level 1 (module-scoped or global call graph), or level 2 (component hierarchy focus). -/
def projectCodeZoom (graph : CodeGraph) (level : Nat) (focusId : Option String) : ZoomProjection :=
  match level with
  | 0 =>
      let nodes := graph.modules.map (fun m =>
        { id := m.id, label := m.path, kind := "module", moduleId := m.id })
      let edges := effectiveModuleEdges graph
      let digest := fnv1a64Hex ("L0:" ++ joinComma (nodes.map (·.id)) ++ "|" ++ edgeDigestList edges)
      { level := 0, focusId := none, nodes, edges, digest }
  | 1 =>
      let primaryIds :=
        match focusId with
        | none => graph.symbols.map (·.id)
        | some fid =>
            (graph.symbols.filter (fun s => s.moduleId == fid || s.id == fid || s.qualifiedName == fid)).map (·.id)
      let relevantEdges :=
        match focusId with
        | none => graph.callEdges
        | some _ =>
            graph.callEdges.filter (fun e => primaryIds.contains e.fromId || primaryIds.contains e.toId)
      let visibleIds := dedupSorted (primaryIds ++ relevantEdges.map (·.fromId) ++ relevantEdges.map (·.toId))
      let nodes := (graph.symbols.filter (fun s => visibleIds.contains s.id)).map (fun s =>
        { id := s.id, label := s.qualifiedName, kind := s.kind, moduleId := s.moduleId })
      let digest := fnv1a64Hex ("L1:" ++ (focusId.getD "all") ++ ":" ++ joinComma (nodes.map (·.id)) ++ "|" ++ edgeDigestList relevantEdges)
      { level := 1, focusId, nodes, edges := relevantEdges, digest }
  | _ =>
      let primaryCompIds :=
        match focusId with
        | none => graph.components.map (·.id)
        | some fid =>
            (graph.components.filter (fun c => c.id == fid || c.moduleId == fid || c.name == fid)).map (·.id)
      let relevantEdges :=
        match focusId with
        | none => graph.componentEdges
        | some _ =>
            graph.componentEdges.filter (fun e =>
              primaryCompIds.contains e.fromId || primaryCompIds.contains e.toId)
      let visibleIds := dedupSorted (primaryCompIds ++ relevantEdges.map (·.fromId) ++ relevantEdges.map (·.toId))
      let nodes := (graph.components.filter (fun c => visibleIds.contains c.id)).map (fun c =>
        { id := c.id, label := c.name, kind := c.framework, moduleId := c.moduleId })
      let digest := fnv1a64Hex ("L2:" ++ (focusId.getD "all") ++ ":" ++ joinComma (nodes.map (·.id)) ++ "|" ++ edgeDigestList relevantEdges)
      { level := 2, focusId, nodes, edges := relevantEdges, digest }

theorem projectCodeZoom_deterministic {g₁ g₂ : CodeGraph} {l₁ l₂ : Nat} {f₁ f₂ : Option String}
    (hg : g₁ = g₂) (hl : l₁ = l₂) (hf : f₁ = f₂) :
    projectCodeZoom g₁ l₁ f₁ = projectCodeZoom g₂ l₂ f₂ := by
  subst hg; subst hl; subst hf; rfl

theorem projectCodeZoom_L0_preserves_module_count (graph : CodeGraph) (focusId : Option String) :
    (projectCodeZoom graph 0 focusId).nodes.length = graph.modules.length := by
  simp [projectCodeZoom]

end Flowshot.Codeflow
