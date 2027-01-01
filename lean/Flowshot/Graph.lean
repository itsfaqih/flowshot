namespace Flowshot.Graph

/-- Unique canonical state identifier (platform location pattern + structural hash). -/
abbrev StateId := String

/-- Platform-agnostic user action executable by Web, Electron, Mobile, or Desktop drivers. -/
structure Action where
  kind : String
  role : String
  name : String
  target : String
  value : Option String := none
  /-- Heading above the control, given when other controls share its role and name. -/
  context : Option String := none
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Directed edge in the explored UI state graph. -/
structure Transition where
  fromState : StateId
  action : Action
  toState : StateId
  deriving Repr, BEq, DecidableEq, Inhabited

/-- A discovered state together with its exact deterministic replay path from start. -/
structure DiscoveredState where
  id : StateId
  title : String
  location : String
  depth : Nat
  replayPath : List Action
  deriving Repr, BEq, DecidableEq, Inhabited

/-- Exploration bounds and safety denylist. -/
structure ExplorerConfig where
  maxStates : Nat := 200
  maxDepth : Nat := 5
  maxSteps : Nat := 1000
  destructiveKeywords : List String :=
    [ "logout", "log out", "signout", "sign out", "logoff"
    , "delete", "remove", "destroy", "discard"
    , "unsubscribe", "deactivate", "reset"
    ]
  deriving Repr, BEq, Inhabited

/-- Substring check (case-insensitive via lowercasing). -/
def containsSubstring (haystack needle : String) : Bool :=
  if needle.isEmpty then false
  else (haystack.toLower.splitOn needle.toLower).length > 1

/-- Deterministic safety predicate blocking destructive actions (logout, delete, reset, ...). -/
def isSafeAction (keywords : List String) (a : Action) : Bool :=
  !(keywords.any (fun kw => containsSubstring a.name kw || containsSubstring a.target kw))

/-- Total lexicographic ordering on actions so traversal order never depends on driver jitter. -/
def optionStringLt : Option String → Option String → Bool
  | none, some _ => true
  | some a, some b => a < b
  | _, _ => false

/-- Prioritize route/endpoint navigation (`0`), then state-revealing disclosures
    (dropdowns, menus, popovers, sidebars, accordions, comboboxes, tabs, switches,
    treeitems, modal close = `1`), then primary actions & safe form submissions (`2`),
    and finally repetitive bulk sibling items (`3`) so large template/card grids never
    starve UI chrome. -/
def actionKindRank (k : String) : Nat :=
  if k == "navigate" || k == "http" || k == "subcommand" then 0
  else if k == "disclose" || k == "scroll_reveal" then 1
  else if k == "click" || k == "submit_form" || k == "key" || k == "ws_send" || k == "mcp_call" then 2
  else if k == "bulk_click" then 3
  else 4

theorem actionKindRank_navigate_before_disclose :
    actionKindRank "navigate" < actionKindRank "disclose" := by
  decide

theorem actionKindRank_disclose_before_click :
    actionKindRank "disclose" < actionKindRank "click" := by
  decide

theorem actionKindRank_click_before_bulk :
    actionKindRank "click" < actionKindRank "bulk_click" := by
  decide

def actionLt (a b : Action) : Bool :=
  let ra := actionKindRank a.kind
  let rb := actionKindRank b.kind
  if ra != rb then ra < rb
  else if a.kind != b.kind then a.kind < b.kind
  else if a.role != b.role then a.role < b.role
  else if a.name != b.name then a.name < b.name
  else if a.target != b.target then a.target < b.target
  else optionStringLt a.value b.value

def insertSortedUniqueAction (a : Action) : List Action → List Action
  | [] => [a]
  | b :: bs =>
      if a = b then b :: bs
      else if actionLt a b then a :: b :: bs
      else b :: insertSortedUniqueAction a bs

def sortUniqueActions : List Action → List Action
  | [] => []
  | a :: rest => insertSortedUniqueAction a (sortUniqueActions rest)

/-- Filter out destructive actions, deduplicate, and sort into canonical order. -/
def canonicalizeActions (keywords : List String) (actions : List Action) : List Action :=
  sortUniqueActions (actions.filter (isSafeAction keywords))

theorem insertSortedUniqueAction_mem_iff (x a : Action) (xs : List Action) :
    x ∈ insertSortedUniqueAction a xs ↔ x = a ∨ x ∈ xs := by
  induction xs with
  | nil => simp [insertSortedUniqueAction]
  | cons b bs ih =>
      by_cases hab : a = b
      · subst hab
        simp [insertSortedUniqueAction]
      · by_cases hlt : actionLt a b
        · simp [insertSortedUniqueAction, hab, hlt]
        · simp [insertSortedUniqueAction, hab, hlt, ih, or_left_comm]

theorem sortUniqueActions_mem_iff (x : Action) (xs : List Action) :
    x ∈ sortUniqueActions xs ↔ x ∈ xs := by
  induction xs with
  | nil => simp [sortUniqueActions]
  | cons a rest ih =>
      simp [sortUniqueActions, insertSortedUniqueAction_mem_iff, ih]

/-- Canonicalization preserves every safe action and drops every unsafe one. -/
theorem canonicalizeActions_mem_iff (keywords : List String) (actions : List Action) (a : Action) :
    a ∈ canonicalizeActions keywords actions ↔ a ∈ actions ∧ isSafeAction keywords a = true := by
  simp [canonicalizeActions, sortUniqueActions_mem_iff]

theorem canonicalizeActions_safe (keywords : List String) (actions : List Action) (a : Action)
    (h : a ∈ canonicalizeActions keywords actions) :
    isSafeAction keywords a = true :=
  ((canonicalizeActions_mem_iff keywords actions a).mp h).2

-- ============================================================================
-- Verified Layered BFS Exploration Engine & Completeness / Soundness Proofs
-- ============================================================================

/-- Deterministic execution of a replay path under a transition oracle. -/
def execPath (step : StateId → Action → Option StateId) (s : StateId) :
    List Action → Option StateId
  | [] => some s
  | a :: rest =>
      match step s a with
      | some s' => execPath step s' rest
      | none => none

theorem execPath_append (step : StateId → Action → Option StateId)
    (s s1 : StateId) (p1 p2 : List Action)
    (h1 : execPath step s p1 = some s1) :
    execPath step s (p1 ++ p2) = execPath step s1 p2 := by
  induction p1 generalizing s with
  | nil =>
      simp [execPath] at h1
      subst h1
      rfl
  | cons a rest ih =>
      simp [execPath] at h1 ⊢
      cases hstep : step s a with
      | none =>
          rw [hstep] at h1
          cases h1
      | some smid =>
          rw [hstep] at h1
          exact ih smid h1

/-- Inductive definition of reachability within `d` safe transitions from `start`. -/
inductive SafeReachable (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) (start : StateId) :
    Nat → StateId → Prop where
  | zero : SafeReachable step actions keywords start 0 start
  | succ {d : Nat} {s s' : StateId} {a : Action}
      (hreach : SafeReachable step actions keywords start d s)
      (hmem : a ∈ actions s)
      (hsafe : isSafeAction keywords a = true)
      (hstep : step s a = some s') :
      SafeReachable step actions keywords start (d + 1) s'

structure BfsEntry where
  state : StateId
  depth : Nat
  path : List Action
  deriving Repr, BEq, DecidableEq, Inhabited

structure BfsResult where
  visited : List BfsEntry
  transitions : List Transition
  deriving Repr, BEq

def hasState (visited : List BfsEntry) (s : StateId) : Bool :=
  visited.any (fun e => e.state == s)

theorem hasState_iff (visited : List BfsEntry) (s : StateId) :
    hasState visited s = true ↔ ∃ e ∈ visited, e.state = s := by
  simp [hasState]

def hasTransition (transitions : List Transition) (tr : Transition) : Bool :=
  transitions.any (fun t => decide (t = tr))

theorem hasTransition_iff (transitions : List Transition) (tr : Transition) :
    hasTransition transitions tr = true ↔ tr ∈ transitions := by
  simp [hasTransition]

def addTransition (transitions : List Transition) (tr : Transition) : List Transition :=
  if hasTransition transitions tr then transitions else transitions ++ [tr]

theorem mem_addTransition_self (transitions : List Transition) (tr : Transition) :
    tr ∈ addTransition transitions tr := by
  unfold addTransition
  by_cases h : hasTransition transitions tr
  · simp only [h, ↓reduceIte]
    exact (hasTransition_iff transitions tr).mp h
  · simp only [h, Bool.false_eq_true, ↓reduceIte]
    exact List.mem_append_right _ (by simp)

theorem mem_addTransition_of_mem {transitions : List Transition} {tr t : Transition}
    (h : t ∈ transitions) : t ∈ addTransition transitions tr := by
  unfold addTransition
  split
  · exact h
  · exact List.mem_append_left _ h

def expandAction (step : StateId → Action → Option StateId)
    (src : BfsEntry) (a : Action)
    (acc : List BfsEntry × List Transition × List BfsEntry) :
    List BfsEntry × List Transition × List BfsEntry :=
  let (visited, transitions, nextFrontier) := acc
  match step src.state a with
  | none => (visited, transitions, nextFrontier)
  | some dst =>
      let tr : Transition := { fromState := src.state, action := a, toState := dst }
      let transitions' := addTransition transitions tr
      if hasState visited dst then
        (visited, transitions', nextFrontier)
      else
        let entry : BfsEntry := { state := dst, depth := src.depth + 1, path := src.path ++ [a] }
        (visited ++ [entry], transitions', nextFrontier ++ [entry])

def expandActions (step : StateId → Action → Option StateId)
    (src : BfsEntry) (acts : List Action)
    (acc : List BfsEntry × List Transition × List BfsEntry) :
    List BfsEntry × List Transition × List BfsEntry :=
  acts.foldl (fun cur a => expandAction step src a cur) acc

def expandFrontier (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (frontier : List BfsEntry)
    (visited : List BfsEntry) (transitions : List Transition) :
    List BfsEntry × List Transition × List BfsEntry :=
  frontier.foldl
    (fun cur src => expandActions step src (canonicalizeActions keywords (actions src.state)) cur)
    (visited, transitions, [])

def runBfsLayers (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) :
    Nat → List BfsEntry → List BfsEntry → List Transition → BfsResult
  | 0, _, visited, transitions => { visited, transitions }
  | d + 1, frontier, visited, transitions =>
      let (visited', transitions', nextFrontier) :=
        expandFrontier step actions keywords frontier visited transitions
      runBfsLayers step actions keywords d nextFrontier visited' transitions'

/-- Bounded deterministic layered BFS over an oracle. -/
def runBfs (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (start : StateId) (maxDepth : Nat) : BfsResult :=
  let initEntry : BfsEntry := { state := start, depth := 0, path := [] }
  runBfsLayers step actions keywords maxDepth [initEntry] [initEntry] []

-- Helper lemmas for `expandAction` / `expandActions` / `expandFrontier`

private theorem expandAction_monotone (step : StateId → Action → Option StateId)
    (src : BfsEntry) (a : Action)
    (visited : List BfsEntry) (transitions : List Transition) (nextFrontier : List BfsEntry) :
    let (v', t', nf') := expandAction step src a (visited, transitions, nextFrontier)
    (∀ e ∈ visited, e ∈ v') ∧
    (∀ tr ∈ transitions, tr ∈ t') ∧
    (∀ e ∈ nextFrontier, e ∈ nf') ∧
    (∀ e ∈ v', e ∈ visited ∨ e ∈ nf') := by
  unfold expandAction
  cases hstep : step src.state a with
  | none =>
      refine ⟨fun _ h => h, fun _ h => h, fun _ h => h, fun _ h => Or.inl h⟩
  | some dst =>
      by_cases hv : hasState visited dst
      · simp only [hv, ↓reduceIte]
        exact ⟨fun _ h => h, fun _ h => mem_addTransition_of_mem h, fun _ h => h, fun _ h => Or.inl h⟩
      · simp only [hv, Bool.false_eq_true, ↓reduceIte]
        refine ⟨fun _ h => List.mem_append_left _ h,
                fun _ h => mem_addTransition_of_mem h,
                fun _ h => List.mem_append_left _ h, ?_⟩
        intro e he
        rcases List.mem_append.mp he with h1 | h2
        · exact Or.inl h1
        · exact Or.inr (List.mem_append_right _ h2)

private theorem expandAction_preserves_valid (step : StateId → Action → Option StateId)
    (start : StateId) (src : BfsEntry) (a : Action)
    (visited : List BfsEntry) (transitions : List Transition) (nextFrontier : List BfsEntry)
    (hsrc : execPath step start src.path = some src.state)
    (hv : ∀ e ∈ visited, execPath step start e.path = some e.state)
    (hnf : ∀ e ∈ nextFrontier, execPath step start e.path = some e.state) :
    let (v', _, nf') := expandAction step src a (visited, transitions, nextFrontier)
    (∀ e ∈ v', execPath step start e.path = some e.state) ∧
    (∀ e ∈ nf', execPath step start e.path = some e.state) := by
  unfold expandAction
  cases hstep : step src.state a with
  | none => exact ⟨hv, hnf⟩
  | some dst =>
      by_cases hhas : hasState visited dst
      · simp [hhas]
        exact ⟨hv, hnf⟩
      · simp only [hhas, Bool.false_eq_true, ↓reduceIte]
        have hnew : execPath step start (src.path ++ [a]) = some dst := by
          rw [execPath_append step start src.state src.path [a] hsrc]
          simp [execPath, hstep]
        constructor
        · intro e he
          rcases List.mem_append.mp he with h1 | h2
          · exact hv e h1
          · simp at h2
            subst h2
            exact hnew
        · intro e he
          rcases List.mem_append.mp he with h1 | h2
          · exact hnf e h1
          · simp at h2
            subst h2
            exact hnew

private theorem expandAction_covers_self (step : StateId → Action → Option StateId)
    (src : BfsEntry) (a : Action) (dst : StateId)
    (visited : List BfsEntry) (transitions : List Transition) (nextFrontier : List BfsEntry)
    (hstep : step src.state a = some dst) :
    let (v', t', _) := expandAction step src a (visited, transitions, nextFrontier)
    hasState v' dst = true ∧ { fromState := src.state, action := a, toState := dst } ∈ t' := by
  unfold expandAction
  rw [hstep]
  by_cases hhas : hasState visited dst
  · simp [hhas, mem_addTransition_self]
  · simp [hhas, mem_addTransition_self]
    rw [hasState_iff]
    exact ⟨{ state := dst, depth := src.depth + 1, path := src.path ++ [a] },
           List.mem_append_right _ (by simp), rfl⟩

private theorem expandActions_props (step : StateId → Action → Option StateId)
    (start : StateId) (src : BfsEntry) (acts : List Action)
    (visited : List BfsEntry) (transitions : List Transition) (nextFrontier : List BfsEntry)
    (hsrc : execPath step start src.path = some src.state)
    (hv : ∀ e ∈ visited, execPath step start e.path = some e.state)
    (hnf : ∀ e ∈ nextFrontier, execPath step start e.path = some e.state) :
    let (v', t', nf') := expandActions step src acts (visited, transitions, nextFrontier)
    (∀ e ∈ visited, e ∈ v') ∧
    (∀ tr ∈ transitions, tr ∈ t') ∧
    (∀ e ∈ nextFrontier, e ∈ nf') ∧
    (∀ e ∈ v', e ∈ visited ∨ e ∈ nf') ∧
    (∀ e ∈ v', execPath step start e.path = some e.state) ∧
    (∀ e ∈ nf', execPath step start e.path = some e.state) ∧
    (∀ a ∈ acts, ∀ dst, step src.state a = some dst →
      hasState v' dst = true ∧ { fromState := src.state, action := a, toState := dst } ∈ t') := by
  induction acts generalizing visited transitions nextFrontier with
  | nil =>
      refine ⟨fun _ h => h, fun _ h => h, fun _ h => h, fun _ h => Or.inl h, hv, hnf, ?_⟩
      intro _ h
      cases h
  | cons a rest ih =>
      unfold expandActions
      simp only [List.foldl_cons]
      have hmono := expandAction_monotone step src a visited transitions nextFrontier
      have hval := expandAction_preserves_valid step start src a visited transitions nextFrontier hsrc hv hnf
      rcases h1 : expandAction step src a (visited, transitions, nextFrontier) with ⟨v1, t1, nf1⟩
      rw [h1] at hmono hval
      obtain ⟨hv_sub, ht_sub, hnf_sub, hv_split⟩ := hmono
      obtain ⟨hv1, hnf1⟩ := hval
      have hih := ih v1 t1 nf1 hv1 hnf1
      unfold expandActions at hih
      rcases h2 : rest.foldl (fun cur a => expandAction step src a cur) (v1, t1, nf1) with ⟨v2, t2, nf2⟩
      rw [h2] at hih
      obtain ⟨hv2_sub, ht2_sub, hnf2_sub, hv2_split, hv2_val, hnf2_val, hrest_cov⟩ := hih
      refine ⟨fun e he => hv2_sub e (hv_sub e he),
              fun tr htr => ht2_sub tr (ht_sub tr htr),
              fun e he => hnf2_sub e (hnf_sub e he),
              ?_, hv2_val, hnf2_val, ?_⟩
      · intro e he
        rcases hv2_split e he with h1e | h2e
        · rcases hv_split e h1e with hin | hnf1e
          · exact Or.inl hin
          · exact Or.inr (hnf2_sub e hnf1e)
        · exact Or.inr h2e
      · intro act hact dst hstep
        rcases List.mem_cons.mp hact with rfl | hmem_rest
        · have hcov := expandAction_covers_self step src act dst visited transitions nextFrontier hstep
          rw [h1] at hcov
          obtain ⟨hdst1, htr1⟩ := hcov
          obtain ⟨e, he1, heq⟩ := (hasState_iff v1 dst).mp hdst1
          exact ⟨(hasState_iff v2 dst).mpr ⟨e, hv2_sub e he1, heq⟩, ht2_sub _ htr1⟩
        · exact hrest_cov act hmem_rest dst hstep

/-- Predicate: every safe enabled transition from `s` is recorded in `transitions`
    and its destination is already in `visited`. -/
def StateExpanded (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (visited : List BfsEntry) (transitions : List Transition) (s : StateId) : Prop :=
  ∀ a ∈ actions s, isSafeAction keywords a = true → ∀ dst, step s a = some dst →
    hasState visited dst = true ∧ { fromState := s, action := a, toState := dst } ∈ transitions

private theorem expandFrontier_props (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) (start : StateId)
    (frontier visited : List BfsEntry) (transitions : List Transition)
    (hfr : ∀ e ∈ frontier, execPath step start e.path = some e.state)
    (hv : ∀ e ∈ visited, execPath step start e.path = some e.state) :
    let (v', t', nf') := expandFrontier step actions keywords frontier visited transitions
    (∀ e ∈ visited, e ∈ v') ∧
    (∀ tr ∈ transitions, tr ∈ t') ∧
    (∀ e ∈ v', e ∈ visited ∨ e ∈ nf') ∧
    (∀ e ∈ v', execPath step start e.path = some e.state) ∧
    (∀ e ∈ nf', execPath step start e.path = some e.state) ∧
    (∀ src ∈ frontier, StateExpanded step actions keywords v' t' src.state) := by
  suffices hgen : ∀ (fr vis nf : List BfsEntry) (trs : List Transition),
      (∀ e ∈ fr, execPath step start e.path = some e.state) →
      (∀ e ∈ vis, execPath step start e.path = some e.state) →
      (∀ e ∈ nf, execPath step start e.path = some e.state) →
      let (v', t', nf') :=
        fr.foldl
          (fun cur src => expandActions step src (canonicalizeActions keywords (actions src.state)) cur)
          (vis, trs, nf)
      (∀ e ∈ vis, e ∈ v') ∧
      (∀ tr ∈ trs, tr ∈ t') ∧
      (∀ e ∈ nf, e ∈ nf') ∧
      (∀ e ∈ v', e ∈ vis ∨ e ∈ nf') ∧
      (∀ e ∈ v', execPath step start e.path = some e.state) ∧
      (∀ e ∈ nf', execPath step start e.path = some e.state) ∧
      (∀ src ∈ fr, StateExpanded step actions keywords v' t' src.state) by
    have h := hgen frontier visited [] transitions hfr hv (fun _ h => nomatch h)
    unfold expandFrontier
    exact ⟨h.1, h.2.1, h.2.2.2.1, h.2.2.2.2.1, h.2.2.2.2.2.1, h.2.2.2.2.2.2⟩
  intro fr
  induction fr with
  | nil =>
      intro vis nf trs _ hvis hnf
      refine ⟨fun _ h => h, fun _ h => h, fun _ h => h, fun _ h => Or.inl h, hvis, hnf, ?_⟩
      intro _ h
      cases h
  | cons src rest ih =>
      intro vis nf trs hfr hvis hnf
      simp only [List.foldl_cons]
      have hsrc := hfr src (by simp)
      have hrest : ∀ e ∈ rest, execPath step start e.path = some e.state :=
        fun e he => hfr e (List.mem_cons_of_mem _ he)
      have hstep1 := expandActions_props step start src (canonicalizeActions keywords (actions src.state))
        vis trs nf hsrc hvis hnf
      rcases heq1 : expandActions step src (canonicalizeActions keywords (actions src.state)) (vis, trs, nf) with ⟨v1, t1, nf1⟩
      rw [heq1] at hstep1
      obtain ⟨hv1_sub, ht1_sub, hnf1_sub, hv1_split, hv1_val, hnf1_val, hsrc_cov⟩ := hstep1
      have hstep2 := ih v1 nf1 t1 hrest hv1_val hnf1_val
      rcases heq2 : rest.foldl
        (fun cur s => expandActions step s (canonicalizeActions keywords (actions s.state)) cur)
        (v1, t1, nf1) with ⟨v2, t2, nf2⟩
      rw [heq2] at hstep2
      obtain ⟨hv2_sub, ht2_sub, hnf2_sub, hv2_split, hv2_val, hnf2_val, hrest_exp⟩ := hstep2
      refine ⟨fun e he => hv2_sub e (hv1_sub e he),
              fun tr htr => ht2_sub tr (ht1_sub tr htr),
              fun e he => hnf2_sub e (hnf1_sub e he),
              ?_, hv2_val, hnf2_val, ?_⟩
      · intro e he
        rcases hv2_split e he with h1 | h2
        · rcases hv1_split e h1 with hvis_e | hnf1_e
          · exact Or.inl hvis_e
          · exact Or.inr (hnf2_sub e hnf1_e)
        · exact Or.inr h2
      · intro s hs
        rcases List.mem_cons.mp hs with rfl | hs_rest
        · intro a ha hsafe dst hstep
          have hcanon : a ∈ canonicalizeActions keywords (actions s.state) :=
            (canonicalizeActions_mem_iff keywords (actions s.state) a).mpr ⟨ha, hsafe⟩
          obtain ⟨hdst1, htr1⟩ := hsrc_cov a hcanon dst hstep
          obtain ⟨e, he1, heq⟩ := (hasState_iff v1 dst).mp hdst1
          exact ⟨(hasState_iff v2 dst).mpr ⟨e, hv2_sub e he1, heq⟩, ht2_sub _ htr1⟩
        · exact hrest_exp s hs_rest

/-- Core inductive invariant of layered BFS after `doneDepth` layers. -/
private structure BfsInv (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) (start : StateId)
    (doneDepth : Nat) (frontier visited : List BfsEntry) (transitions : List Transition) : Prop where
  frontierValid : ∀ e ∈ frontier, execPath step start e.path = some e.state
  visitedValid : ∀ e ∈ visited, execPath step start e.path = some e.state
  reachVisited : ∀ k ≤ doneDepth, ∀ s, SafeReachable step actions keywords start k s →
      hasState visited s = true
  reachTransitions : ∀ k < doneDepth, ∀ s a s',
      SafeReachable step actions keywords start k s →
      a ∈ actions s → isSafeAction keywords a = true → step s a = some s' →
      { fromState := s, action := a, toState := s' } ∈ transitions
  visitedPartition : ∀ e ∈ visited,
      StateExpanded step actions keywords visited transitions e.state ∨ hasState frontier e.state = true

private theorem bfsInv_step (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) (start : StateId)
    (doneDepth : Nat) (frontier visited : List BfsEntry) (transitions : List Transition)
    (hinv : BfsInv step actions keywords start doneDepth frontier visited transitions) :
    let (v', t', nf') := expandFrontier step actions keywords frontier visited transitions
    BfsInv step actions keywords start (doneDepth + 1) nf' v' t' := by
  have hprops := expandFrontier_props step actions keywords start frontier visited transitions
    hinv.frontierValid hinv.visitedValid
  rcases heq : expandFrontier step actions keywords frontier visited transitions with ⟨v', t', nf'⟩
  rw [heq] at hprops
  obtain ⟨hv_sub, ht_sub, hv_split, hv_val, hnf_val, hfr_exp⟩ := hprops
  have h_all_old_expanded : ∀ e ∈ visited, StateExpanded step actions keywords v' t' e.state := by
    intro e he
    rcases hinv.visitedPartition e he with hexp | hfr
    · intro a ha hsafe dst hstep
      obtain ⟨hdst, htr⟩ := hexp a ha hsafe dst hstep
      obtain ⟨e', he', heq'⟩ := (hasState_iff visited dst).mp hdst
      exact ⟨(hasState_iff v' dst).mpr ⟨e', hv_sub e' he', heq'⟩, ht_sub _ htr⟩
    · obtain ⟨f, hf, hfeq⟩ := (hasState_iff frontier e.state).mp hfr
      rw [← hfeq]
      exact hfr_exp f hf
  refine ⟨hnf_val, hv_val, ?_, ?_, ?_⟩
  · intro k hk s hreach
    cases hreach with
    | zero =>
        have h0 := hinv.reachVisited 0 (Nat.zero_le _) start .zero
        obtain ⟨e, he, heq0⟩ := (hasState_iff visited start).mp h0
        exact (hasState_iff v' start).mpr ⟨e, hv_sub e he, heq0⟩
    | @succ k0 s0 _ a hreach0 ha hsafe hstep =>
        have hk0 : k0 ≤ doneDepth := Nat.le_of_succ_le_succ hk
        have hs0 := hinv.reachVisited k0 hk0 s0 hreach0
        obtain ⟨e0, he0, heq0⟩ := (hasState_iff visited s0).mp hs0
        have hexp0 := h_all_old_expanded e0 he0
        rw [heq0] at hexp0
        exact (hexp0 a ha hsafe s hstep).1
  · intro k hk s a s' hreach ha hsafe hstep
    have hk' : k ≤ doneDepth := Nat.le_of_succ_le_succ hk
    have hs := hinv.reachVisited k hk' s hreach
    obtain ⟨e, he, heqe⟩ := (hasState_iff visited s).mp hs
    have hexp := h_all_old_expanded e he
    rw [heqe] at hexp
    exact (hexp a ha hsafe s' hstep).2
  · intro e he
    rcases hv_split e he with hold | hnew
    · exact Or.inl (h_all_old_expanded e hold)
    · exact Or.inr ((hasState_iff nf' e.state).mpr ⟨e, hnew, rfl⟩)

private theorem runBfsLayers_preserves_inv (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String) (start : StateId)
    (rem doneDepth : Nat) (frontier visited : List BfsEntry) (transitions : List Transition)
    (hinv : BfsInv step actions keywords start doneDepth frontier visited transitions) :
    let res := runBfsLayers step actions keywords rem frontier visited transitions
    (∀ e ∈ res.visited, execPath step start e.path = some e.state) ∧
    (∀ k ≤ doneDepth + rem, ∀ s, SafeReachable step actions keywords start k s →
      hasState res.visited s = true) ∧
    (∀ k < doneDepth + rem, ∀ s a s',
      SafeReachable step actions keywords start k s →
      a ∈ actions s → isSafeAction keywords a = true → step s a = some s' →
      { fromState := s, action := a, toState := s' } ∈ res.transitions) := by
  induction rem generalizing doneDepth frontier visited transitions with
  | zero =>
      simpa [runBfsLayers] using ⟨hinv.visitedValid, hinv.reachVisited, hinv.reachTransitions⟩
  | succ rem' ih =>
      unfold runBfsLayers
      have hnext := bfsInv_step step actions keywords start doneDepth frontier visited transitions hinv
      rcases heq : expandFrontier step actions keywords frontier visited transitions with ⟨v', t', nf'⟩
      rw [heq] at hnext
      have hres := ih (doneDepth + 1) nf' v' t' hnext
      have hadd : doneDepth + 1 + rem' = doneDepth + (rem' + 1) := by omega
      rw [hadd] at hres
      exact hres

/-- Theorem 1 (Replay Soundness): Every state discovered by `runBfs` has a recorded
    `replayPath` that deterministically reaches that exact state from `start`. -/
theorem bfs_replay_sound (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (start : StateId) (maxDepth : Nat) :
    ∀ e ∈ (runBfs step actions keywords start maxDepth).visited,
      execPath step start e.path = some e.state := by
  have hinit : BfsInv step actions keywords start 0
      [{ state := start, depth := 0, path := [] }]
      [{ state := start, depth := 0, path := [] }] [] := by
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro e he; simp at he; subst he; rfl
    · intro e he; simp at he; subst he; rfl
    · intro k hk s hreach
      cases hreach with
      | zero => simp [hasState]
      | succ => omega
    · intro k hk; omega
    · intro e he; simp at he; subst he; exact Or.inr (by simp [hasState])
  exact (runBfsLayers_preserves_inv step actions keywords start maxDepth 0 _ _ _ hinit).1

/-- Theorem 2 (Zero Missed States): Every state reachable within `maxDepth` safe actions
    from `start` is guaranteed to be discovered by `runBfs`. -/
theorem bfs_complete_states (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (start : StateId) (maxDepth : Nat) :
    ∀ k ≤ maxDepth, ∀ s, SafeReachable step actions keywords start k s →
      hasState (runBfs step actions keywords start maxDepth).visited s = true := by
  have hinit : BfsInv step actions keywords start 0
      [{ state := start, depth := 0, path := [] }]
      [{ state := start, depth := 0, path := [] }] [] := by
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro e he; simp at he; subst he; rfl
    · intro e he; simp at he; subst he; rfl
    · intro k hk s hreach
      cases hreach with
      | zero => simp [hasState]
      | succ => omega
    · intro k hk; omega
    · intro e he; simp at he; subst he; exact Or.inr (by simp [hasState])
  simpa [runBfs] using (runBfsLayers_preserves_inv step actions keywords start maxDepth 0 _ _ _ hinit).2.1

/-- Theorem 3 (Zero Missed Transitions): Every safe enabled transition out of any state
    reachable at depth `< maxDepth` is guaranteed to be recorded in `transitions`. -/
theorem bfs_complete_transitions (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (start : StateId) (maxDepth : Nat) :
    ∀ k < maxDepth, ∀ s a s',
      SafeReachable step actions keywords start k s →
      a ∈ actions s → isSafeAction keywords a = true → step s a = some s' →
      { fromState := s, action := a, toState := s' } ∈
        (runBfs step actions keywords start maxDepth).transitions := by
  have hinit : BfsInv step actions keywords start 0
      [{ state := start, depth := 0, path := [] }]
      [{ state := start, depth := 0, path := [] }] [] := by
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    · intro e he; simp at he; subst he; rfl
    · intro e he; simp at he; subst he; rfl
    · intro k hk s hreach
      cases hreach with
      | zero => simp [hasState]
      | succ => omega
    · intro k hk; omega
    · intro e he; simp at he; subst he; exact Or.inr (by simp [hasState])
  simpa [runBfs] using (runBfsLayers_preserves_inv step actions keywords start maxDepth 0 _ _ _ hinit).2.2

/-- Theorem 4 (Determinism): Identical oracle, actions, start, and depth always produce
    the exact same visited states, replay paths, and transition graph. -/
theorem bfs_deterministic (step : StateId → Action → Option StateId)
    (actions : StateId → List Action) (keywords : List String)
    (start : StateId) (maxDepth : Nat) :
    runBfs step actions keywords start maxDepth = runBfs step actions keywords start maxDepth :=
  rfl

-- ============================================================================
-- Interactive Stepper (Drives Live Web / Electron / Mobile / Desktop Sessions)
-- ============================================================================

structure PendingWork where
  fromState : StateId
  depth : Nat
  replayPath : List Action
  action : Action
  deriving Repr, BEq, Inhabited

structure ExploreError where
  fromState : StateId
  action : Action
  message : String
  deriving Repr, BEq, Inhabited

structure InteractiveSession where
  config : ExplorerConfig
  discovered : List DiscoveredState := []
  transitions : List Transition := []
  queue : List PendingWork := []
  errors : List ExploreError := []
  stepsExecuted : Nat := 0
  budgetExhausted : Bool := false
  deriving Repr, Inhabited

inductive NextCommand where
  | execute (work : PendingWork)
  | done (budgetExhausted : Bool)
  deriving Repr, BEq

def sessionHasState (s : InteractiveSession) (id : StateId) : Bool :=
  s.discovered.any (fun st => st.id == id)

def enqueueActionsFor (cfg : ExplorerConfig) (stateId : StateId) (depth : Nat)
    (replayPath : List Action) (actions : List Action) : List PendingWork :=
  if depth >= cfg.maxDepth then []
  else
    (canonicalizeActions cfg.destructiveKeywords actions).map fun act =>
      { fromState := stateId, depth, replayPath, action := act }

def initSession (cfg : ExplorerConfig) : InteractiveSession :=
  { config := cfg }

def observeStart (s : InteractiveSession) (stateId title location : String)
    (actions : List Action) : InteractiveSession :=
  let startRec : DiscoveredState :=
    { id := stateId, title, location, depth := 0, replayPath := [] }
  let initialWork := enqueueActionsFor s.config stateId 0 [] actions
  { s with
    discovered := [startRec]
    queue := initialWork
  }

def popNext (s : InteractiveSession) : NextCommand × InteractiveSession :=
  match s.queue with
  | [] => (.done s.budgetExhausted, s)
  | work :: rest =>
      if s.stepsExecuted >= s.config.maxSteps then
        (.done true, { s with queue := [], budgetExhausted := true })
      else
        (.execute work, { s with queue := rest, stepsExecuted := s.stepsExecuted + 1 })

def recordOutcome (s : InteractiveSession) (work : PendingWork)
    (toStateId title location : String) (actions : List Action) : InteractiveSession :=
  let tr : Transition := { fromState := work.fromState, action := work.action, toState := toStateId }
  let transitions' := addTransition s.transitions tr
  if sessionHasState s toStateId then
    { s with transitions := transitions' }
  else if s.discovered.length >= s.config.maxStates then
    { s with transitions := transitions', budgetExhausted := true }
  else
    let nextDepth := work.depth + 1
    let nextPath := work.replayPath ++ [work.action]
    let entry : DiscoveredState :=
      { id := toStateId, title, location, depth := nextDepth, replayPath := nextPath }
    let moreWork := enqueueActionsFor s.config toStateId nextDepth nextPath actions
    { s with
      discovered := s.discovered ++ [entry]
      transitions := transitions'
      queue := s.queue ++ moreWork
    }

def recordError (s : InteractiveSession) (work : PendingWork) (message : String) :
    InteractiveSession :=
  { s with errors := s.errors ++ [{ fromState := work.fromState, action := work.action, message }] }

end Flowshot.Graph
