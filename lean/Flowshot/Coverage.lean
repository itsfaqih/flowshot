import Flowshot.Graph

namespace Flowshot.Coverage

open Flowshot.Graph

/-- A screen, route, or state extracted statically from source code or a declarative seed file. -/
structure StaticTarget where
  id : String
  kind : String
  pattern : String
  sourceFile : String
  deriving Repr, BEq, DecidableEq, Inhabited

/-- A verified QA checklist item with the exact deterministic replay path to reach it. -/
structure ChecklistItem where
  stateId : StateId
  title : String
  location : String
  depth : Nat
  replayPath : List Action
  outgoingTransitions : Nat
  matchedTargetIds : List String
  deriving Repr, BEq, Inhabited

/-- Certified static-vs-dynamic coverage report emitted by the Lean 4 engine. -/
structure CoverageReport where
  complete : Bool
  budgetExhausted : Bool
  discoveredCount : Nat
  transitionCount : Nat
  coveredTargets : List StaticTarget
  uncoveredTargets : List StaticTarget
  checklist : List ChecklistItem
  deriving Repr, BEq, Inhabited

/-- Strip query parameters (`?...`) and hash fragments (`#...`) for path matching. -/
def stripQuery (p : String) : String :=
  let noHash := match p.splitOn "#" with | head :: _ => head | [] => p
  match noHash.splitOn "?" with
  | head :: _ => head
  | [] => noHash

/-- Normalize a route/location pattern for static-vs-dynamic matching. -/
def normalizePattern (p : String) : String :=
  let trimmed := p.trimAscii.toString
  if trimmed.length > 1 && trimmed.endsWith "/" then
    (trimmed.dropEnd 1).toString.toLower
  else
    trimmed.toLower

/-- Split `GET /path` into its method and path; the method is empty for a plain path. -/
def splitMethod (p : String) : String × String :=
  match p.splitOn " " with
  | [m, r] => if r.startsWith "/" then (m, r) else ("", p)
  | _ => ("", p)

private def isParamSegment (s : String) : Bool :=
  s.startsWith ":" || (s.startsWith "{" && s.endsWith "}")

/-- Match the segments of a declared route against the segments of a visited path. A parameter takes
    another parameter, and a literal too when `literals` allows it; the catch-all `:param` takes the
    rest. With `subtree`, the path may go on below the route. -/
def segmentsMatch (literals subtree : Bool) : List String → List String → Bool
  | [], [] => true
  | [], _ :: _ => subtree
  | _ :: _, [] => false
  | r :: rs, p :: ps =>
      if isParamSegment r then
        (literals || p.startsWith ":") &&
          ((r == ":param" && rs.isEmpty) || segmentsMatch literals subtree rs ps)
      else r == p && segmentsMatch literals subtree rs ps

/-- Whether a visited location lies on a declared route: `GET /courses/{courseId}` is covered by
    `GET /courses/:id` and by `GET /courses/intro`, but not by `GET /courses`. A route made only of
    parameters (`/:id`) needs a parameter, or any page at that depth would cover it. A Go subtree
    handler (`/auth/`) is covered by a path below it; the root handler only by the root. -/
def routeMatchesLocation (route location : String) : Bool :=
  let (rm, rp) := splitMethod route.trimAscii.toString.toLower
  let (lm, lp) := splitMethod (stripQuery location).trimAscii.toString.toLower
  let segs (p : String) := (p.splitOn "/").filter (!·.isEmpty)
  let rs := segs rp
  rm == lm && rp.startsWith "/" && lp.startsWith "/" &&
    segmentsMatch (rs.any (!isParamSegment ·)) (!rm.isEmpty && rp.endsWith "/" && !rs.isEmpty) rs (segs lp)

/-- Check whether a discovered state matches a static route/screen/state target.
    Prefix matching (`tPat ++ "/"`) applies only to non-URL scene/screen identifiers
    (e.g. Rune scene `board` matching `board/hq-board-tab-All`), never to web routes
    starting with `/` so `/courses/:id` cannot falsely mark `/courses` as covered. -/
def stateMatchesTarget (st : DiscoveredState) (target : StaticTarget) : Bool :=
  let tPat := normalizePattern target.pattern
  let sLoc := normalizePattern st.location
  let sBase := normalizePattern (stripQuery st.location)
  let sTitle := st.title.trimAscii.toString.toLower
  if tPat.isEmpty then false
  else
    sLoc == tPat || sBase == tPat ||
      routeMatchesLocation target.pattern st.location ||
      (!(splitMethod target.pattern).2.startsWith "/" && sBase.startsWith (tPat ++ "/")) ||
      st.id == target.id || sTitle == tPat

def matchesAnyState (states : List DiscoveredState) (target : StaticTarget) : Bool :=
  states.any (fun st => stateMatchesTarget st target)

def countOutgoing (transitions : List Transition) (stateId : StateId) : Nat :=
  (transitions.filter (fun tr => tr.fromState == stateId)).length

def matchedTargetsForState (targets : List StaticTarget) (st : DiscoveredState) : List String :=
  (targets.filter (fun t => stateMatchesTarget st t)).map (·.id)

/-- Audit a crawled state graph against a static inventory from source code. -/
def auditCoverage (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) : CoverageReport :=
  let covered := targets.filter (fun t => matchesAnyState states t)
  let uncovered := targets.filter (fun t => !matchesAnyState states t)
  let checklist := states.map fun st =>
    { stateId := st.id
    , title := st.title
    , location := st.location
    , depth := st.depth
    , replayPath := st.replayPath
    , outgoingTransitions := countOutgoing transitions st.id
    , matchedTargetIds := matchedTargetsForState targets st
    }
  { complete := !budgetExhausted && uncovered.isEmpty
  , budgetExhausted
  , discoveredCount := states.length
  , transitionCount := transitions.length
  , coveredTargets := covered
  , uncoveredTargets := uncovered
  , checklist
  }

/-- Theorem 5: Covered targets are exactly those in `targets` matched by at least one discovered state. -/
theorem covered_mem_iff (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) (t : StaticTarget) :
    t ∈ (auditCoverage targets states transitions budgetExhausted).coveredTargets ↔
      t ∈ targets ∧ matchesAnyState states t = true := by
  simp [auditCoverage]

/-- Theorem 6: Uncovered targets are exactly those in `targets` matched by no discovered state. -/
theorem uncovered_mem_iff (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) (t : StaticTarget) :
    t ∈ (auditCoverage targets states transitions budgetExhausted).uncoveredTargets ↔
      t ∈ targets ∧ matchesAnyState states t = false := by
  simp [auditCoverage]

/-- Theorem 7: No static target can be simultaneously covered and uncovered. -/
theorem coverage_disjoint (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) (t : StaticTarget) :
    ¬ (t ∈ (auditCoverage targets states transitions budgetExhausted).coveredTargets ∧
       t ∈ (auditCoverage targets states transitions budgetExhausted).uncoveredTargets) := by
  intro ⟨hc, hu⟩
  have h1 := ((covered_mem_iff targets states transitions budgetExhausted t).mp hc).2
  have h2 := ((uncovered_mem_iff targets states transitions budgetExhausted t).mp hu).2
  rw [h1] at h2
  cases h2

/-- Theorem 8: Every static target is accounted for exactly once across covered + uncovered. -/
theorem coverage_exact_count (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) :
    (auditCoverage targets states transitions budgetExhausted).coveredTargets.length +
    (auditCoverage targets states transitions budgetExhausted).uncoveredTargets.length =
      targets.length := by
  unfold auditCoverage
  simp only
  induction targets with
  | nil => simp
  | cons x xs ih =>
      cases h : matchesAnyState states x <;> simp [h] <;> omega

/-- Theorem 9 (Zero Missed Static Targets): `uncoveredTargets = []` iff every target in
    the static inventory is covered by a discovered state in the graph. -/
theorem zero_missed_iff (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) :
    (auditCoverage targets states transitions budgetExhausted).uncoveredTargets = [] ↔
      ∀ t ∈ targets, matchesAnyState states t = true := by
  constructor
  · intro hnil t ht
    by_cases hm : matchesAnyState states t = true
    · exact hm
    · have hfalse : matchesAnyState states t = false := by
        cases h : matchesAnyState states t
        · rfl
        · exact absurd h hm
      have hu : t ∈ (auditCoverage targets states transitions budgetExhausted).uncoveredTargets :=
        (uncovered_mem_iff targets states transitions budgetExhausted t).mpr ⟨ht, hfalse⟩
      rw [hnil] at hu
      cases hu
  · intro hall
    unfold auditCoverage
    simp only
    rw [List.filter_eq_nil_iff]
    intro t ht
    simp [hall t ht]

/-- Theorem 10 (Checklist Completeness): Every discovered state appears in the QA checklist
    with its exact verified replay path. -/
theorem checklist_covers_all_states (targets : List StaticTarget) (states : List DiscoveredState)
    (transitions : List Transition) (budgetExhausted : Bool) :
    ∀ s ∈ states, ∃ item ∈ (auditCoverage targets states transitions budgetExhausted).checklist,
      item.stateId = s.id ∧ item.replayPath = s.replayPath := by
  intro s hs
  refine ⟨{ stateId := s.id
          , title := s.title
          , location := s.location
          , depth := s.depth
          , replayPath := s.replayPath
          , outgoingTransitions := countOutgoing transitions s.id
          , matchedTargetIds := matchedTargetsForState targets s
          }, ?_, rfl, rfl⟩
  unfold auditCoverage
  simp only [List.mem_map]
  exact ⟨s, hs, rfl⟩

/-- Universal query-stripping soundness: whenever a state's query-stripped normalized location
    matches a non-empty static target's normalized pattern, `stateMatchesTarget` returns `true`. -/
theorem stateMatchesTarget_of_base_eq (st : DiscoveredState) (target : StaticTarget)
    (hne : (normalizePattern target.pattern).isEmpty = false)
    (h : normalizePattern (stripQuery st.location) = normalizePattern target.pattern) :
    stateMatchesTarget st target = true := by
  unfold stateMatchesTarget
  simp [hne, h]

end Flowshot.Coverage
