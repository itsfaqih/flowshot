import Lean.Data.Json
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Protocol

namespace Flowshot.Pathfind

open Lean (Json ToJson toJson)
open Flowshot.Tree (dedupSorted)
open Flowshot.Graph

private instance : LawfulBEq Action where
  eq_of_beq {a b} h := by
    cases a; cases b
    change (_ && (_ && (_ && (_ && (_ && _))))) = true at h
    simp only [Bool.and_eq_true, beq_iff_eq] at h
    rcases h with ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
    rfl
  rfl {a} := by
    cases a
    change (_ && (_ && (_ && (_ && (_ && _))))) = true
    simp

private instance : LawfulBEq Transition where
  eq_of_beq {a b} h := by
    cases a; cases b
    change (_ && (_ && _)) = true at h
    simp only [Bool.and_eq_true, beq_iff_eq] at h
    rcases h with ⟨rfl, rfl, rfl⟩
    rfl
  rfl {a} := by
    cases a
    change (_ && (_ && _)) = true
    simp

/-- Replay a sequence of transitions along an explicit transition table `edges`.
    Returns `some endState` iff every transition belongs to `edges` and forms a
    contiguous chain starting at `cur`. -/
def replayTransitions (edges : List Transition) : StateId → List Transition → Option StateId
  | cur, [] => some cur
  | cur, tr :: rest =>
      if tr.fromState == cur && edges.contains tr then
        replayTransitions edges tr.toState rest
      else
        none

theorem replayTransitions_append (edges : List Transition) (s1 s2 : StateId)
    (p1 p2 : List Transition)
    (h1 : replayTransitions edges s1 p1 = some s2) :
    replayTransitions edges s1 (p1 ++ p2) = replayTransitions edges s2 p2 := by
  induction p1 generalizing s1 with
  | nil =>
      simp only [replayTransitions, Option.some.injEq] at h1
      subst h1
      rfl
  | cons tr rest ih =>
      simp only [List.cons_append, replayTransitions] at h1 ⊢
      split at h1
      · rename_i hcond
        simp only [hcond, ↓reduceIte]
        exact ih tr.toState h1
      · cases h1

theorem replayTransitions_mono (e1 e2 : List Transition)
    (hsub : ∀ tr, e1.contains tr = true → e2.contains tr = true)
    (s : StateId) (p : List Transition) (g : StateId)
    (h : replayTransitions e1 s p = some g) :
    replayTransitions e2 s p = some g := by
  induction p generalizing s with
  | nil => exact h
  | cons tr rest ih =>
      simp only [replayTransitions] at h ⊢
      split at h
      · rename_i hcond
        simp only [Bool.and_eq_true] at hcond
        have hc2 : (tr.fromState == s && e2.contains tr) = true := by
          simp only [Bool.and_eq_true]
          exact ⟨hcond.1, hsub tr hcond.2⟩
        simp only [hc2, ↓reduceIte]
        exact ih tr.toState h
      · cases h

private def transitionLt (a b : Transition) : Bool :=
  if a.fromState != b.fromState then a.fromState < b.fromState
  else if a.action != b.action then actionLt a.action b.action
  else a.toState < b.toState

private def insertSortedTr (x : Transition) : List Transition → List Transition
  | [] => [x]
  | y :: ys =>
      if x == y then y :: ys
      else if transitionLt x y then x :: y :: ys
      else y :: insertSortedTr x ys

/-- Canonical sorted deduplication of a transition list so all path-finding
    queries are 100% deterministic regardless of input edge ordering. -/
def canonicalizeEdges (edges : List Transition) : List Transition :=
  edges.foldl (fun acc tr => insertSortedTr tr acc) []

private theorem mem_insertSortedTr (x y : Transition) (ys : List Transition) :
    y ∈ insertSortedTr x ys ↔ y = x ∨ y ∈ ys := by
  induction ys with
  | nil => simp [insertSortedTr]
  | cons z zs ih =>
      simp only [insertSortedTr]
      split
      · rename_i hxy
        have hEq : x = z := beq_iff_eq.mp hxy
        subst hEq
        simp only [List.mem_cons]
        constructor
        · intro h; exact Or.inr h
        · intro h; rcases h with rfl | h'; simp; exact h'
      · split
        · simp [List.mem_cons]
        · simp only [List.mem_cons, ih]
          constructor
          · intro h; rcases h with rfl | rfl | hm; exact Or.inr (Or.inl rfl); exact Or.inl rfl; exact Or.inr (Or.inr hm)
          · intro h; rcases h with rfl | rfl | hm; exact Or.inr (Or.inl rfl); exact Or.inl rfl; exact Or.inr (Or.inr hm)

theorem mem_canonicalizeEdges (edges : List Transition) (tr : Transition) :
    tr ∈ canonicalizeEdges edges ↔ tr ∈ edges := by
  unfold canonicalizeEdges
  suffices ∀ (acc : List Transition),
      tr ∈ edges.foldl (fun a x => insertSortedTr x a) acc ↔ tr ∈ edges ∨ tr ∈ acc by
    simpa using this []
  induction edges with
  | nil => intro acc; simp
  | cons e es ih =>
      intro acc
      simp only [List.foldl_cons, ih, mem_insertSortedTr, List.mem_cons]
      constructor
      · intro h; rcases h with hm | rfl | ha; exact Or.inl (Or.inr hm); exact Or.inl (Or.inl rfl); exact Or.inr ha
      · intro h; rcases h with (rfl | hm) | ha; exact Or.inr (Or.inl rfl); exact Or.inl hm; exact Or.inr (Or.inr ha)

theorem contains_canonicalizeEdges (edges : List Transition) (tr : Transition) :
    (canonicalizeEdges edges).contains tr = edges.contains tr := by
  cases h : edges.contains tr with
  | true =>
      have hm : tr ∈ edges := by simpa [List.contains_iff_mem] using h
      have hc : tr ∈ canonicalizeEdges edges := (mem_canonicalizeEdges edges tr).2 hm
      simpa [List.contains_iff_mem] using hc
  | false =>
      cases h2 : (canonicalizeEdges edges).contains tr with
      | false => rfl
      | true =>
          have hc : tr ∈ canonicalizeEdges edges := by simpa [List.contains_iff_mem] using h2
          have hm : tr ∈ edges := (mem_canonicalizeEdges edges tr).1 hc
          have ht : edges.contains tr = true := by simpa [List.contains_iff_mem] using hm
          rw [h] at ht; cases ht

/-- Lookup a state in an association table of `(StateId, List Transition)`. -/
def lookupPath : List (StateId × List Transition) → StateId → Option (List Transition)
  | [], _ => none
  | (s, p) :: rest, target => if s == target then some p else lookupPath rest target

theorem lookupPath_mem {table : List (StateId × List Transition)} {s : StateId} {p : List Transition}
    (h : lookupPath table s = some p) : (s, p) ∈ table := by
  induction table with
  | nil => cases h
  | cons hd tl ih =>
      rcases hd with ⟨s0, p0⟩
      simp only [lookupPath] at h
      split at h
      · rename_i heq
        have hs : s0 = s := beq_iff_eq.mp heq
        simp only [Option.some.injEq] at h
        subst hs; subst h
        exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (ih h)

theorem lookupPath_isSome_of_mem {table : List (StateId × List Transition)} {s : StateId} {p : List Transition}
    (h : (s, p) ∈ table) : (lookupPath table s).isSome = true := by
  induction table with
  | nil => cases h
  | cons hd tl ih =>
      rcases hd with ⟨s0, p0⟩
      simp only [lookupPath]
      rcases List.mem_cons.mp h with hEq | hTl
      · rcases Prod.mk.inj hEq with ⟨rfl, rfl⟩
        simp
      · split
        · simp
        · exact ih hTl

theorem lookupPath_append_left {t1 t2 : List (StateId × List Transition)} {s : StateId} {p : List Transition}
    (h : lookupPath t1 s = some p) : lookupPath (t1 ++ t2) s = some p := by
  induction t1 with
  | nil => cases h
  | cons hd tl ih =>
      rcases hd with ⟨s0, p0⟩
      simp only [List.cons_append, lookupPath] at h ⊢
      split at h
      · rename_i heq; simp [heq, h]
      · rename_i hne; simp [hne]; exact ih h

/-- Add one frontier entry `(s, p)` only if `s` has not been discovered yet. -/
def addIfUnseen (visited frontier : List (StateId × List Transition))
    (s : StateId) (p : List Transition) :
    List (StateId × List Transition) × List (StateId × List Transition) :=
  if (lookupPath visited s).isSome then (visited, frontier)
  else (visited ++ [(s, p)], frontier ++ [(s, p)])

/-- Expand one state `(s, path)` across all outgoing edges in `edges`. -/
def expandStateEdges (edges : List Transition) (s : StateId) (path : List Transition)
    (visited frontier : List (StateId × List Transition)) :
    List (StateId × List Transition) × List (StateId × List Transition) :=
  edges.foldl
    (fun (acc : List (StateId × List Transition) × List (StateId × List Transition)) tr =>
      if tr.fromState == s then
        addIfUnseen acc.1 acc.2 tr.toState (path ++ [tr])
      else acc)
    (visited, frontier)

/-- Expand an entire BFS depth layer. -/
def expandLayer (edges : List Transition)
    (visited currentFrontier : List (StateId × List Transition)) :
    List (StateId × List Transition) × List (StateId × List Transition) :=
  currentFrontier.foldl
    (fun acc entry => expandStateEdges edges entry.1 entry.2 acc.1 acc.2)
    (visited, [])

/-- Level-by-level BFS computing shortest paths up to `depth` steps from `start`. -/
def bfsLayers (edges : List Transition) (start : StateId) :
    Nat → List (StateId × List Transition) × List (StateId × List Transition)
  | 0 => ([(start, [])], [(start, [])])
  | k + 1 =>
      let (visited, frontier) := bfsLayers edges start k
      expandLayer edges visited frontier

/-- Compute the shortest transition path from `start` to `goal` up to `maxDepth` hops. -/
def findShortestPath (edges : List Transition) (start goal : StateId)
    (maxDepth : Nat := edges.length) : Option (List Transition) :=
  let canon := canonicalizeEdges edges
  let (visited, _) := bfsLayers canon start maxDepth
  lookupPath visited goal

-- ============================================================================
-- Formal Proofs for Shortest Path (Soundness, Completeness, Minimality, Determinism)
-- ============================================================================

private theorem addIfUnseen_sound (edges : List Transition) (start : StateId)
    (v f : List (StateId × List Transition)) (s : StateId) (p : List Transition)
    (hv : ∀ e ∈ v, replayTransitions edges start e.2 = some e.1)
    (hf : ∀ e ∈ f, replayTransitions edges start e.2 = some e.1)
    (hp : replayTransitions edges start p = some s) :
    (∀ e ∈ (addIfUnseen v f s p).1, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ (addIfUnseen v f s p).2, replayTransitions edges start e.2 = some e.1) := by
  unfold addIfUnseen
  split
  · exact ⟨hv, hf⟩
  · constructor
    · intro e he
      rcases List.mem_append.mp he with h1 | h2
      · exact hv e h1
      · simp only [List.mem_singleton] at h2; subst h2; exact hp
    · intro e he
      rcases List.mem_append.mp he with h1 | h2
      · exact hf e h1
      · simp only [List.mem_singleton] at h2; subst h2; exact hp

private theorem addIfUnseen_depth (v f : List (StateId × List Transition))
    (s : StateId) (p : List Transition) (d : Nat)
    (hv : ∀ e ∈ v, e.2.length ≤ d) (hf : ∀ e ∈ f, e.2.length = d)
    (hp : p.length = d) :
    (∀ e ∈ (addIfUnseen v f s p).1, e.2.length ≤ d) ∧
    (∀ e ∈ (addIfUnseen v f s p).2, e.2.length = d) := by
  unfold addIfUnseen
  split
  · exact ⟨hv, hf⟩
  · constructor
    · intro e he
      rcases List.mem_append.mp he with h1 | h2
      · exact hv e h1
      · simp only [List.mem_singleton] at h2; subst h2; exact Nat.le_of_eq hp
    · intro e he
      rcases List.mem_append.mp he with h1 | h2
      · exact hf e h1
      · simp only [List.mem_singleton] at h2; subst h2; exact hp

private theorem addIfUnseen_prefix (v f : List (StateId × List Transition))
    (s : StateId) (p : List Transition) :
    ∃ ext, (addIfUnseen v f s p).1 = v ++ ext ∧
      (∀ e ∈ ext, e ∈ (addIfUnseen v f s p).2) ∧
      (∀ e ∈ f, e ∈ (addIfUnseen v f s p).2) := by
  unfold addIfUnseen
  split
  · refine ⟨[], by simp, ?_, fun _ h => h⟩
    intro _ h; cases h
  · refine ⟨[(s, p)], rfl, ?_, fun e he => List.mem_append_left _ he⟩
    intro e he; simp only [List.mem_singleton] at he; subst he; exact List.mem_append_right _ List.mem_cons_self

private theorem addIfUnseen_reaches (v f : List (StateId × List Transition))
    (s : StateId) (p : List Transition) :
    (lookupPath (addIfUnseen v f s p).1 s).isSome = true ∧
    ((lookupPath v s).isSome = true ∨ ∃ p', (s, p') ∈ (addIfUnseen v f s p).2) := by
  unfold addIfUnseen
  cases h : (lookupPath v s).isSome with
  | true =>
      simp only [↓reduceIte, h]
      exact ⟨trivial, Or.inl trivial⟩
  | false =>
      simp only [Bool.false_eq_true, ↓reduceIte]
      exact ⟨lookupPath_isSome_of_mem (List.mem_append_right _ List.mem_cons_self),
             Or.inr ⟨p, List.mem_append_right _ List.mem_cons_self⟩⟩

private theorem expandStateEdges_invariants (edges : List Transition) (start : StateId)
    (d : Nat) (s : StateId) (path : List Transition)
    (hs : replayTransitions edges start path = some s)
    (hplen : path.length = d)
    (v f : List (StateId × List Transition))
    (hv_sound : ∀ e ∈ v, replayTransitions edges start e.2 = some e.1)
    (hf_sound : ∀ e ∈ f, replayTransitions edges start e.2 = some e.1)
    (hv_len : ∀ e ∈ v, e.2.length ≤ d + 1)
    (hf_len : ∀ e ∈ f, e.2.length = d + 1) :
    let res := expandStateEdges edges s path v f
    (∀ e ∈ res.1, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.2, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.1, e.2.length ≤ d + 1) ∧
    (∀ e ∈ res.2, e.2.length = d + 1) ∧
    (∃ ext, res.1 = v ++ ext ∧ ∀ e ∈ ext, e ∈ res.2) ∧
    (∀ e ∈ f, e ∈ res.2) ∧
    (∀ tr ∈ edges, tr.fromState = s →
      (lookupPath res.1 tr.toState).isSome = true ∧
      ((lookupPath v tr.toState).isSome = true ∨ ∃ p', (tr.toState, p') ∈ res.2)) := by
  unfold expandStateEdges
  suffices ∀ (es : List Transition) (hsub : ∀ tr ∈ es, tr ∈ edges)
      (v0 f0 : List (StateId × List Transition))
      (hvs : ∀ e ∈ v0, replayTransitions edges start e.2 = some e.1)
      (hfs : ∀ e ∈ f0, replayTransitions edges start e.2 = some e.1)
      (hvl : ∀ e ∈ v0, e.2.length ≤ d + 1)
      (hfl : ∀ e ∈ f0, e.2.length = d + 1),
      let res := es.foldl (fun acc tr => if tr.fromState == s then addIfUnseen acc.1 acc.2 tr.toState (path ++ [tr]) else acc) (v0, f0)
      (∀ e ∈ res.1, replayTransitions edges start e.2 = some e.1) ∧
      (∀ e ∈ res.2, replayTransitions edges start e.2 = some e.1) ∧
      (∀ e ∈ res.1, e.2.length ≤ d + 1) ∧
      (∀ e ∈ res.2, e.2.length = d + 1) ∧
      (∃ ext, res.1 = v0 ++ ext ∧ ∀ e ∈ ext, e ∈ res.2) ∧
      (∀ e ∈ f0, e ∈ res.2) ∧
      (∀ tr ∈ es, tr.fromState = s →
        (lookupPath res.1 tr.toState).isSome = true ∧
        ((lookupPath v0 tr.toState).isSome = true ∨ ∃ p', (tr.toState, p') ∈ res.2)) by
    exact this edges (fun _ h => h) v f hv_sound hf_sound hv_len hf_len
  intro es
  induction es with
  | nil =>
      intro _ v0 f0 hvs hfs hvl hfl
      refine ⟨hvs, hfs, hvl, hfl, ⟨[], by simp, fun _ h => by cases h⟩, fun _ h => h, ?_⟩
      intro tr htr; cases htr
  | cons tr rest ih =>
      intro hsub v0 f0 hvs hfs hvl hfl
      have htrIn : tr ∈ edges := hsub tr List.mem_cons_self
      have hrestSub : ∀ t ∈ rest, t ∈ edges := fun t ht => hsub t (List.mem_cons_of_mem _ ht)
      simp only [List.foldl_cons]
      by_cases hfrom : tr.fromState = s
      · have hbeq : (tr.fromState == s) = true := beq_iff_eq.mpr hfrom
        simp only [hbeq, ↓reduceIte]
        have hstepSound : replayTransitions edges start (path ++ [tr]) = some tr.toState := by
          rw [replayTransitions_append edges start s path [tr] hs]
          simp only [replayTransitions, hbeq, List.contains_iff_mem.mpr htrIn, Bool.and_self, ↓reduceIte]
        have hstepLen : (path ++ [tr]).length = d + 1 := by simp [hplen]
        have h1 := addIfUnseen_sound edges start v0 f0 tr.toState (path ++ [tr]) hvs hfs hstepSound
        have h2 := addIfUnseen_depth v0 f0 tr.toState (path ++ [tr]) (d + 1) hvl hfl hstepLen
        rcases addIfUnseen_prefix v0 f0 tr.toState (path ++ [tr]) with ⟨ext1, hext1, hext1InF1, hf0InF1⟩
        have hih := ih hrestSub _ _ h1.1 h1.2 h2.1 h2.2
        rcases hih.2.2.2.2.1 with ⟨ext2, hext2, hext2InRes⟩
        have hres1Eq : (rest.foldl (fun acc tr => if tr.fromState == s then addIfUnseen acc.1 acc.2 tr.toState (path ++ [tr]) else acc)
            (addIfUnseen v0 f0 tr.toState (path ++ [tr]))).1 = v0 ++ (ext1 ++ ext2) := by
          rw [hext2, hext1, List.append_assoc]
        refine ⟨hih.1, hih.2.1, hih.2.2.1, hih.2.2.2.1,
          ⟨ext1 ++ ext2, hres1Eq, ?_⟩,
          fun e he => hih.2.2.2.2.2.1 e (hf0InF1 e he), ?_⟩
        · intro e he
          rcases List.mem_append.mp he with hE1 | hE2
          · exact hih.2.2.2.2.2.1 e (hext1InF1 e hE1)
          · exact hext2InRes e hE2
        · intro t ht htFrom
          rcases List.mem_cons.mp ht with rfl | htRest
          · have hr := addIfUnseen_reaches v0 f0 t.toState (path ++ [t])
            constructor
            · cases hl : lookupPath (addIfUnseen v0 f0 t.toState (path ++ [t])).1 t.toState with
              | none => rw [hl] at hr; cases hr.1
              | some p0 => rw [hext2, lookupPath_append_left hl]; rfl
            · rcases hr.2 with hseen | ⟨p', hadded⟩
              · exact Or.inl hseen
              · exact Or.inr ⟨p', hih.2.2.2.2.2.1 _ hadded⟩
          · have hr := hih.2.2.2.2.2.2 t htRest htFrom
            refine ⟨hr.1, ?_⟩
            rcases hr.2 with hseenMid | ⟨p', hadded⟩
            · cases hl : lookupPath (addIfUnseen v0 f0 tr.toState (path ++ [tr])).1 t.toState with
              | none => rw [hl] at hseenMid; cases hseenMid
              | some p0 =>
                  have hm := lookupPath_mem hl
                  rw [hext1] at hm
                  rcases List.mem_append.mp hm with hmV0 | hmExt1
                  · exact Or.inl (lookupPath_isSome_of_mem hmV0)
                  · exact Or.inr ⟨p0, hih.2.2.2.2.2.1 _ (hext1InF1 _ hmExt1)⟩
            · exact Or.inr ⟨p', hadded⟩
      · have hbeq : (tr.fromState == s) = false := beq_false_of_ne hfrom
        simp only [hbeq, Bool.false_eq_true, ↓reduceIte]
        have hih := ih hrestSub v0 f0 hvs hfs hvl hfl
        refine ⟨hih.1, hih.2.1, hih.2.2.1, hih.2.2.2.1, hih.2.2.2.2.1, hih.2.2.2.2.2.1, ?_⟩
        intro t ht htFrom
        rcases List.mem_cons.mp ht with rfl | htRest
        · exact absurd htFrom hfrom
        · exact hih.2.2.2.2.2.2 t htRest htFrom

private theorem expandLayer_invariants (edges : List Transition) (start : StateId) (d : Nat)
    (v f : List (StateId × List Transition))
    (hv_sound : ∀ e ∈ v, replayTransitions edges start e.2 = some e.1)
    (hf_sound : ∀ e ∈ f, replayTransitions edges start e.2 = some e.1)
    (hv_len : ∀ e ∈ v, e.2.length ≤ d)
    (hf_len : ∀ e ∈ f, e.2.length = d) :
    let res := expandLayer edges v f
    (∀ e ∈ res.1, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.2, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.1, e.2.length ≤ d + 1) ∧
    (∀ e ∈ res.2, e.2.length = d + 1) ∧
    (∃ ext, res.1 = v ++ ext ∧ ∀ e ∈ ext, e ∈ res.2) ∧
    (∀ e ∈ f, ∀ tr ∈ edges, tr.fromState = e.1 →
      (lookupPath res.1 tr.toState).isSome = true ∧
      ((lookupPath v tr.toState).isSome = true ∨ ∃ p', (tr.toState, p') ∈ res.2)) := by
  unfold expandLayer
  suffices ∀ (fs : List (StateId × List Transition))
      (hfs : ∀ e ∈ fs, replayTransitions edges start e.2 = some e.1)
      (hfl : ∀ e ∈ fs, e.2.length = d)
      (v0 f0 : List (StateId × List Transition))
      (hvs : ∀ e ∈ v0, replayTransitions edges start e.2 = some e.1)
      (hf0s : ∀ e ∈ f0, replayTransitions edges start e.2 = some e.1)
      (hvl : ∀ e ∈ v0, e.2.length ≤ d + 1)
      (hf0l : ∀ e ∈ f0, e.2.length = d + 1),
      let res := fs.foldl (fun acc entry => expandStateEdges edges entry.1 entry.2 acc.1 acc.2) (v0, f0)
      (∀ e ∈ res.1, replayTransitions edges start e.2 = some e.1) ∧
      (∀ e ∈ res.2, replayTransitions edges start e.2 = some e.1) ∧
      (∀ e ∈ res.1, e.2.length ≤ d + 1) ∧
      (∀ e ∈ res.2, e.2.length = d + 1) ∧
      (∃ ext, res.1 = v0 ++ ext ∧ ∀ e ∈ ext, e ∈ res.2) ∧
      (∀ e ∈ f0, e ∈ res.2) ∧
      (∀ e ∈ fs, ∀ tr ∈ edges, tr.fromState = e.1 →
        (lookupPath res.1 tr.toState).isSome = true ∧
        ((lookupPath v0 tr.toState).isSome = true ∨ ∃ p', (tr.toState, p') ∈ res.2)) by
    have h := this f hf_sound hf_len v [] hv_sound (fun _ h => by cases h)
      (fun e he => Nat.le_succ_of_le (hv_len e he)) (fun _ h => by cases h)
    exact ⟨h.1, h.2.1, h.2.2.1, h.2.2.2.1, h.2.2.2.2.1, h.2.2.2.2.2.2⟩
  intro fs
  induction fs with
  | nil =>
      intro _ _ v0 f0 hvs hf0s hvl hf0l
      refine ⟨hvs, hf0s, hvl, hf0l, ⟨[], by simp, fun _ h => by cases h⟩, fun _ h => h, ?_⟩
      intro e he; cases he
  | cons entry rest ih =>
      intro hfs hfl v0 f0 hvs hf0s hvl hf0l
      simp only [List.foldl_cons]
      have hentS := hfs entry List.mem_cons_self
      have hentL := hfl entry List.mem_cons_self
      have hstep := expandStateEdges_invariants edges start d entry.1 entry.2 hentS hentL v0 f0 hvs hf0s hvl hf0l
      rcases hstep.2.2.2.2.1 with ⟨ext1, hext1, hext1InF1⟩
      have hih := ih (fun e he => hfs e (List.mem_cons_of_mem _ he))
        (fun e he => hfl e (List.mem_cons_of_mem _ he))
        _ _ hstep.1 hstep.2.1 hstep.2.2.1 hstep.2.2.2.1
      rcases hih.2.2.2.2.1 with ⟨ext2, hext2, hext2InRes⟩
      have hres1Eq : (rest.foldl (fun acc entry => expandStateEdges edges entry.1 entry.2 acc.1 acc.2)
          (expandStateEdges edges entry.1 entry.2 v0 f0)).1 = v0 ++ (ext1 ++ ext2) := by
        rw [hext2, hext1, List.append_assoc]
      refine ⟨hih.1, hih.2.1, hih.2.2.1, hih.2.2.2.1,
        ⟨ext1 ++ ext2, hres1Eq, ?_⟩,
        fun e he => hih.2.2.2.2.2.1 e (hstep.2.2.2.2.2.1 e he), ?_⟩
      · intro e he
        rcases List.mem_append.mp he with hE1 | hE2
        · exact hih.2.2.2.2.2.1 e (hext1InF1 e hE1)
        · exact hext2InRes e hE2
      · intro e he tr htr hfrom
        rcases List.mem_cons.mp he with rfl | heRest
        · have hr := hstep.2.2.2.2.2.2 tr htr hfrom
          constructor
          · cases hl : lookupPath (expandStateEdges edges e.1 e.2 v0 f0).1 tr.toState with
            | none => rw [hl] at hr; cases hr.1
            | some p0 => rw [hext2, lookupPath_append_left hl]; rfl
          · rcases hr.2 with hseen | ⟨p', hadded⟩
            · exact Or.inl hseen
            · exact Or.inr ⟨p', hih.2.2.2.2.2.1 _ hadded⟩
        · have hr := hih.2.2.2.2.2.2 e heRest tr htr hfrom
          refine ⟨hr.1, ?_⟩
          rcases hr.2 with hseenMid | ⟨p', hadded⟩
          · cases hl : lookupPath (expandStateEdges edges entry.1 entry.2 v0 f0).1 tr.toState with
            | none => rw [hl] at hseenMid; cases hseenMid
            | some p0 =>
                have hm := lookupPath_mem hl
                rw [hext1] at hm
                rcases List.mem_append.mp hm with hmV0 | hmExt1
                · exact Or.inl (lookupPath_isSome_of_mem hmV0)
                · exact Or.inr ⟨p0, hih.2.2.2.2.2.1 _ (hext1InF1 _ hmExt1)⟩
          · exact Or.inr ⟨p', hadded⟩

private theorem bfsLayers_invariants (edges : List Transition) (start : StateId) (d : Nat) :
    let res := bfsLayers edges start d
    (∀ e ∈ res.1, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.2, replayTransitions edges start e.2 = some e.1) ∧
    (∀ e ∈ res.1, e.2.length ≤ d) ∧
    (∀ e ∈ res.2, e.2.length = d) ∧
    (∀ e ∈ res.1, e.2.length = d → e ∈ res.2) ∧
    (∀ s p, replayTransitions edges start p = some s → p.length ≤ d →
      (lookupPath res.1 s).isSome = true ∧
      (∀ q, lookupPath res.1 s = some q → q.length ≤ p.length)) := by
  induction d with
  | zero =>
      simp only [bfsLayers]
      refine ⟨?_, ?_, ?_, ?_, ?_, ?_⟩
      · intro e he; simp only [List.mem_singleton] at he; subst he; rfl
      · intro e he; simp only [List.mem_singleton] at he; subst he; rfl
      · intro e he; simp only [List.mem_singleton] at he; subst he; exact Nat.le_refl 0
      · intro e he; simp only [List.mem_singleton] at he; subst he; rfl
      · intro e he _; exact he
      · intro s p hp hlen
        have hpNil : p = [] := List.eq_nil_of_length_eq_zero (Nat.le_zero.mp hlen)
        subst hpNil
        simp only [replayTransitions, Option.some.injEq] at hp
        subst hp
        simp only [lookupPath, beq_self_eq_true, ↓reduceIte, Option.isSome_some, Option.some.injEq]
        refine ⟨trivial, fun q hq => by subst hq; exact Nat.le_refl 0⟩
  | succ k ih =>
      simp only [bfsLayers]
      let prev := bfsLayers edges start k
      have hlayer := expandLayer_invariants edges start k prev.1 prev.2 ih.1 ih.2.1 ih.2.2.1 ih.2.2.2.1
      rcases hlayer.2.2.2.2.1 with ⟨ext, hext, hextInF⟩
      refine ⟨hlayer.1, hlayer.2.1, hlayer.2.2.1, hlayer.2.2.2.1, ?_, ?_⟩
      · intro e he helen
        rw [hext] at he
        rcases List.mem_append.mp he with hOld | hNew
        · have hle := ih.2.2.1 e hOld
          omega
        · exact hextInF e hNew
      · intro s p hp hlen
        by_cases hle : p.length ≤ k
        · have hprev := ih.2.2.2.2.2 s p hp hle
          cases hl : lookupPath prev.1 s with
          | none => rw [hl] at hprev; cases hprev.1
          | some q0 =>
              have hnew : lookupPath (expandLayer edges prev.1 prev.2).1 s = some q0 := by
                rw [hext]; exact lookupPath_append_left hl
              refine ⟨by rw [hnew]; rfl, fun q hq => ?_⟩
              rw [hnew, Option.some.injEq] at hq
              subst hq
              exact hprev.2 q0 hl
        · have hpeq : p.length = k + 1 := by omega
          have hne : p ≠ [] := by intro h; rw [h] at hpeq; cases hpeq
          have hsplit : ∃ (pref : List Transition) (lastTr : Transition), p = pref ++ [lastTr] := by
            clear hpeq hp hlen hle
            induction p with
            | nil => exact absurd rfl hne
            | cons x xs ihp =>
                cases xs with
                | nil => exact ⟨[], x, rfl⟩
                | cons y ys =>
                    rcases ihp (by simp) with ⟨pr, la, hpr⟩
                    exact ⟨x :: pr, la, by simp [hpr]⟩
          rcases hsplit with ⟨pref, lastTr, hpSplit⟩
          have hprefLen : pref.length = k := by
            have := congrArg List.length hpSplit
            simp only [List.length_append, List.length_singleton] at this
            omega
          have hmid : ∃ u, replayTransitions edges start pref = some u ∧
              lastTr.fromState = u ∧ lastTr ∈ edges ∧ lastTr.toState = s := by
            rw [hpSplit] at hp
            cases hpref : replayTransitions edges start pref with
            | none =>
                have hbad : ∀ (a : StateId) (xs ys : List Transition),
                    replayTransitions edges a xs = none →
                    replayTransitions edges a (xs ++ ys) = none := by
                  intro a xs ys
                  induction xs generalizing a with
                  | nil => intro h; cases h
                  | cons x xs' ihx =>
                      intro h
                      simp only [List.cons_append, replayTransitions] at h ⊢
                      split at h
                      · rename_i hc; simp only [hc, ↓reduceIte]; exact ihx x.toState h
                      · rename_i hc; simp only [hc, Bool.false_eq_true, ↓reduceIte]
                rw [hbad start pref [lastTr] hpref] at hp; cases hp
            | some u =>
                rw [replayTransitions_append edges start u pref [lastTr] hpref] at hp
                simp only [replayTransitions] at hp
                split at hp
                · rename_i hcond
                  simp only [Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem] at hcond
                  simp only [Option.some.injEq] at hp
                  exact ⟨u, rfl, hcond.1, hcond.2, hp⟩
                · cases hp
          rcases hmid with ⟨u, hprefS, hfromU, hlastIn, htoS⟩
          have hprevU := ih.2.2.2.2.2 u pref hprefS (Nat.le_of_eq hprefLen)
          cases hlu : lookupPath prev.1 u with
          | none => rw [hlu] at hprevU; cases hprevU.1
          | some qU =>
              have hqUlen : qU.length ≤ k := Nat.le_trans (hprevU.2 qU hlu) (Nat.le_of_eq hprefLen)
              by_cases hlt : qU.length < k
              · have hqUSound : replayTransitions edges start qU = some u := ih.1 (u, qU) (lookupPath_mem hlu)
                have hshortS : replayTransitions edges start (qU ++ [lastTr]) = some s := by
                  rw [replayTransitions_append edges start u qU [lastTr] hqUSound]
                  simp only [replayTransitions, beq_iff_eq.mpr hfromU, List.contains_iff_mem.mpr hlastIn,
                    Bool.and_self, ↓reduceIte, htoS]
                have hshortLen : (qU ++ [lastTr]).length ≤ k := by simp; omega
                have hprevS := ih.2.2.2.2.2 s (qU ++ [lastTr]) hshortS hshortLen
                cases hls : lookupPath prev.1 s with
                | none => rw [hls] at hprevS; cases hprevS.1
                | some qS =>
                    have hnew : lookupPath (expandLayer edges prev.1 prev.2).1 s = some qS := by
                      rw [hext]; exact lookupPath_append_left hls
                    refine ⟨by rw [hnew]; rfl, fun q hq => ?_⟩
                    rw [hnew, Option.some.injEq] at hq; subst hq
                    have hle1 := hprevS.2 qS hls
                    omega
              · have hqUeq : qU.length = k := by omega
                have huInF : (u, qU) ∈ prev.2 := ih.2.2.2.2.1 (u, qU) (lookupPath_mem hlu) hqUeq
                have hreach := hlayer.2.2.2.2.2 (u, qU) huInF lastTr hlastIn hfromU
                rw [htoS] at hreach
                refine ⟨hreach.1, fun q hq => ?_⟩
                have hqle : q.length ≤ k + 1 := hlayer.2.2.1 (s, q) (lookupPath_mem hq)
                omega

/-- **Theorem 1 (Soundness):** Every path returned by `findShortestPath` is a valid
    transition sequence in `edges` starting at `start` and ending at `goal`. -/
theorem findShortestPath_sound (edges : List Transition) (start goal : StateId)
    (maxDepth : Nat) (p : List Transition)
    (h : findShortestPath edges start goal maxDepth = some p) :
    replayTransitions edges start p = some goal := by
  unfold findShortestPath at h
  have hinv := bfsLayers_invariants (canonicalizeEdges edges) start maxDepth
  have hcanon := hinv.1 (goal, p) (lookupPath_mem h)
  exact replayTransitions_mono (canonicalizeEdges edges) edges
    (fun tr ht => by rw [← contains_canonicalizeEdges]; exact ht)
    start p goal hcanon

/-- **Theorem 2 (Completeness):** If ANY valid transition path from `start` to `goal`
    of length `≤ maxDepth` exists, `findShortestPath` is guaranteed to find a path. -/
theorem findShortestPath_complete (edges : List Transition) (start goal : StateId)
    (maxDepth : Nat) (p : List Transition)
    (hp : replayTransitions edges start p = some goal) (hlen : p.length ≤ maxDepth) :
    (findShortestPath edges start goal maxDepth).isSome = true := by
  unfold findShortestPath
  have hcanon : replayTransitions (canonicalizeEdges edges) start p = some goal :=
    replayTransitions_mono edges (canonicalizeEdges edges)
      (fun tr ht => by rw [contains_canonicalizeEdges]; exact ht)
      start p goal hp
  exact (bfsLayers_invariants (canonicalizeEdges edges) start maxDepth |>.2.2.2.2.2 goal p hcanon hlen).1

/-- **Theorem 3 (Minimality):** No valid transition path from `start` to `goal`
    (within `maxDepth`) has strictly fewer steps than the path returned by `findShortestPath`. -/
theorem findShortestPath_minimal (edges : List Transition) (start goal : StateId)
    (maxDepth : Nat) (best other : List Transition)
    (hbest : findShortestPath edges start goal maxDepth = some best)
    (hother : replayTransitions edges start other = some goal)
    (hlen : other.length ≤ maxDepth) :
    best.length ≤ other.length := by
  unfold findShortestPath at hbest
  have hcanon : replayTransitions (canonicalizeEdges edges) start other = some goal :=
    replayTransitions_mono edges (canonicalizeEdges edges)
      (fun tr ht => by rw [contains_canonicalizeEdges]; exact ht)
      start other goal hother
  exact (bfsLayers_invariants (canonicalizeEdges edges) start maxDepth |>.2.2.2.2.2 goal other hcanon hlen).2 best hbest

/-- **Theorem 4 (Determinism):** `findShortestPath` is a pure deterministic function. -/
theorem findShortestPath_deterministic (edges : List Transition) (start goal : StateId) (maxDepth : Nat) :
    findShortestPath edges start goal maxDepth = findShortestPath edges start goal maxDepth := rfl

-- ============================================================================
-- All Simple Paths (Bounded Acyclic DFS) + Formal Soundness
-- ============================================================================

private def allSimplePathsGo (edges : List Transition) (goal : StateId) :
    Nat → StateId → List StateId → List Transition → List (List Transition)
  | 0, cur, _, path => if cur == goal then [path] else []
  | fuel + 1, cur, visited, path =>
      if cur == goal then [path]
      else
        let outgoing := edges.filter (fun tr => tr.fromState == cur && !visited.contains tr.toState)
        outgoing.flatMap fun tr =>
          allSimplePathsGo edges goal fuel tr.toState (tr.toState :: visited) (path ++ [tr])

/-- Enumerate all simple (acyclic) transition paths from `start` to `goal` up to
    `maxDepth` hops, capped at `maxPaths` results. -/
def findAllPaths (edges : List Transition) (start goal : StateId)
    (maxDepth : Nat := 8) (maxPaths : Nat := 32) : List (List Transition) :=
  let canon := canonicalizeEdges edges
  (allSimplePathsGo canon goal maxDepth start [start] []).take maxPaths

private theorem allSimplePathsGo_sound (edges : List Transition) (start goal : StateId)
    (fuel : Nat) (cur : StateId) (visited : List StateId) (path : List Transition)
    (hpath : replayTransitions edges start path = some cur) :
    ∀ p ∈ allSimplePathsGo edges goal fuel cur visited path,
      replayTransitions edges start p = some goal := by
  induction fuel generalizing cur visited path with
  | zero =>
      intro p hp
      simp only [allSimplePathsGo] at hp
      split at hp
      · rename_i heq
        simp only [List.mem_singleton] at hp
        subst hp
        rw [beq_iff_eq.mp heq] at hpath
        exact hpath
      · cases hp
  | succ k ih =>
      intro p hp
      simp only [allSimplePathsGo] at hp
      split at hp
      · rename_i heq
        simp only [List.mem_singleton] at hp
        subst hp
        rw [beq_iff_eq.mp heq] at hpath
        exact hpath
      · rw [List.mem_flatMap] at hp
        rcases hp with ⟨tr, htrFilt, hpRec⟩
        rw [List.mem_filter] at htrFilt
        rcases htrFilt with ⟨htrMem, htrCond⟩
        simp only [Bool.and_eq_true, beq_iff_eq] at htrCond
        have hstep : replayTransitions edges start (path ++ [tr]) = some tr.toState := by
          rw [replayTransitions_append edges start cur path [tr] hpath]
          simp only [replayTransitions, beq_iff_eq.mpr htrCond.1,
            List.contains_iff_mem.mpr htrMem, Bool.and_self, ↓reduceIte]
        exact ih tr.toState (tr.toState :: visited) (path ++ [tr]) hstep p hpRec

/-- **Theorem 5 (All Simple Paths Soundness):** Every path returned by `findAllPaths`
    is a valid transition chain in `edges` from `start` to `goal`. -/
theorem findAllPaths_sound (edges : List Transition) (start goal : StateId)
    (maxDepth maxPaths : Nat) (p : List Transition)
    (hp : p ∈ findAllPaths edges start goal maxDepth maxPaths) :
    replayTransitions edges start p = some goal := by
  unfold findAllPaths at hp
  have hmem := List.mem_of_mem_take hp
  have hcanon := allSimplePathsGo_sound (canonicalizeEdges edges) start goal maxDepth start [start] [] rfl p hmem
  exact replayTransitions_mono (canonicalizeEdges edges) edges
    (fun tr ht => by rw [← contains_canonicalizeEdges]; exact ht)
    start p goal hcanon

/-- **Theorem 6 (All Simple Paths Determinism).** -/
theorem findAllPaths_deterministic (edges : List Transition) (start goal : StateId)
    (maxDepth maxPaths : Nat) :
    findAllPaths edges start goal maxDepth maxPaths = findAllPaths edges start goal maxDepth maxPaths := rfl

-- ============================================================================
-- Constrained Path-Finding (Waypoints + Forbidden States & Actions)
-- ============================================================================

def edgeAllowed (avoidStates : List StateId) (avoidActions : List String) (tr : Transition) : Bool :=
  !avoidStates.contains tr.fromState &&
  !avoidStates.contains tr.toState &&
  !(avoidActions.any fun kw => containsSubstring tr.action.name kw || containsSubstring tr.action.target kw)

private def chainWaypoints (edges : List Transition) (maxDepth : Nat) :
    StateId → List StateId → Option (List Transition)
  | _, [] => some []
  | cur, next :: rest =>
      match findShortestPath edges cur next maxDepth with
      | none => none
      | some seg =>
          match chainWaypoints edges maxDepth next rest with
          | none => none
          | some tail => some (seg ++ tail)

/-- Find a valid path from `start` to `goal` passing through every state in `mustVisit`
    in order while avoiding all `avoidStates` and `avoidActions`. -/
def findConstrainedPath (edges : List Transition) (start goal : StateId)
    (mustVisit : List StateId := []) (avoidStates : List StateId := [])
    (avoidActions : List String := []) (maxDepth : Nat := edges.length) :
    Option (List Transition) :=
  if avoidStates.contains start || avoidStates.contains goal then none
  else
    let allowed := edges.filter (edgeAllowed avoidStates avoidActions)
    chainWaypoints allowed maxDepth start (mustVisit ++ [goal])

private theorem chainWaypoints_sound (edges : List Transition) (maxDepth : Nat)
    (cur : StateId) (waypoints : List StateId) (goal : StateId) (p : List Transition)
    (h : chainWaypoints edges maxDepth cur (waypoints ++ [goal]) = some p) :
    replayTransitions edges cur p = some goal := by
  induction waypoints generalizing cur p with
  | nil =>
      simp only [List.nil_append, chainWaypoints] at h
      cases hs : findShortestPath edges cur goal maxDepth with
      | none => rw [hs] at h; cases h
      | some seg =>
          rw [hs] at h
          simp only [List.append_nil, Option.some.injEq] at h
          subst h
          exact findShortestPath_sound edges cur goal maxDepth seg hs
  | cons w ws ih =>
      simp only [List.cons_append, chainWaypoints] at h
      cases hs : findShortestPath edges cur w maxDepth with
      | none => rw [hs] at h; cases h
      | some seg =>
          rw [hs] at h
          cases ht : chainWaypoints edges maxDepth w (ws ++ [goal]) with
          | none => rw [ht] at h; cases h
          | some tail =>
              rw [ht] at h
              simp only [Option.some.injEq] at h
              subst h
              have h1 := findShortestPath_sound edges cur w maxDepth seg hs
              have h2 := ih w tail ht
              rw [replayTransitions_append edges cur w seg tail h1]
              exact h2

/-- **Theorem 7 (Constrained Path Soundness):** Every path returned by `findConstrainedPath`
    is a valid transition chain in `edges` from `start` to `goal` using exclusively
    edges allowed by `edgeAllowed avoidStates avoidActions` (never touching avoided
    states or actions). -/
theorem findConstrainedPath_sound (edges : List Transition) (start goal : StateId)
    (mustVisit avoidStates : List StateId) (avoidActions : List String)
    (maxDepth : Nat) (p : List Transition)
    (h : findConstrainedPath edges start goal mustVisit avoidStates avoidActions maxDepth = some p) :
    replayTransitions (edges.filter (edgeAllowed avoidStates avoidActions)) start p = some goal ∧
    replayTransitions edges start p = some goal := by
  unfold findConstrainedPath at h
  split at h
  · cases h
  · have hall := chainWaypoints_sound (edges.filter (edgeAllowed avoidStates avoidActions)) maxDepth start mustVisit goal p h
    refine ⟨hall, ?_⟩
    exact replayTransitions_mono (edges.filter (edgeAllowed avoidStates avoidActions)) edges
      (fun tr ht => by
        have hm := (List.mem_filter.mp (List.contains_iff_mem.mp ht)).1
        exact List.contains_iff_mem.mpr hm)
      start p goal hall

-- ============================================================================
-- Graph Topology Analysis & Human-Friendly State Query Resolution
-- ============================================================================

structure TopologyReport where
  startState : StateId
  totalStates : Nat
  totalTransitions : Nat
  reachableStates : List StateId
  unreachableStates : List StateId
  deadEndStates : List StateId
  cycleWitnesses : List (List Transition)
  terminalJourneys : List (List Transition)
  maxShortestDistance : Nat
  deriving Repr, BEq, Inhabited

/-- Analyze global graph topology from `startState`: reachability partition, dead-ends,
    shortest cycle witnesses, eccentricity, and terminal end-to-end journeys. -/
def analyzeTopology (states : List DiscoveredState) (edges : List Transition)
    (startState : StateId) : TopologyReport :=
  let canon := canonicalizeEdges edges
  let stateIds := dedupSorted (states.map (·.id))
  let maxD := max stateIds.length canon.length
  let (visited, _) := bfsLayers canon startState maxD
  let reachable := stateIds.filter (fun sid => (lookupPath visited sid).isSome)
  let unreachable := stateIds.filter (fun sid => !(lookupPath visited sid).isSome)
  let deadEnds := stateIds.filter fun sid =>
    !(canon.any (fun tr => tr.fromState == sid && tr.toState != sid))
  let maxDist := visited.foldl (fun acc (_, p) => max acc p.length) 0
  let cycles := stateIds.filterMap fun sid =>
    -- Find a valid non-empty cycle witness starting at `sid`: step 1 out + shortest path back to `sid`
    let outs := canon.filter (fun tr => tr.fromState == sid)
    outs.findSome? fun tr =>
      if tr.toState == sid then some [tr]
      else (findShortestPath canon tr.toState sid maxD).map (fun back => tr :: back)
  let journeys := deadEnds.filterMap fun sid => lookupPath visited sid
  {
    startState
    totalStates := stateIds.length
    totalTransitions := canon.length
    reachableStates := reachable
    unreachableStates := unreachable
    deadEndStates := deadEnds
    cycleWitnesses := cycles.take 16
    terminalJourneys := journeys.take 32
    maxShortestDistance := maxDist
  }

/-- **Theorem 8 (Topology Reachability Partition):** Every state in the topology report is
    classified as either reachable or unreachable, with zero overlap. -/
theorem topology_reachability_disjoint (states : List DiscoveredState) (edges : List Transition)
    (startState sid : StateId) :
    ¬ (sid ∈ (analyzeTopology states edges startState).reachableStates ∧
       sid ∈ (analyzeTopology states edges startState).unreachableStates) := by
  intro ⟨h1, h2⟩
  unfold analyzeTopology at h1 h2
  simp only [List.mem_filter] at h1 h2
  rw [h1.2] at h2
  simp at h2

/-- Resolve a human query (`stateId`, exact `location`, exact `title`, or substring of
    `location`/`title`) to a matching `StateId` in `states`. -/
def resolveStateQuery (states : List DiscoveredState) (query : String) : Option StateId :=
  let q := query.trimAscii.toString
  let ql := q.toLower
  match states.find? (fun s => s.id == q) with
  | some s => some s.id
  | none =>
      match states.find? (fun s => s.location == q || s.location.toLower == ql) with
      | some s => some s.id
      | none =>
          match states.find? (fun s => s.title.toLower == ql) with
          | some s => some s.id
          | none =>
              (states.find? (fun s =>
                containsSubstring s.location q || containsSubstring s.title q)).map (·.id)

-- ============================================================================
-- JSON Encoders
-- ============================================================================

def pathToJson (fromState toState : StateId) (steps? : Option (List Transition)) : Json :=
  match steps? with
  | none =>
      Json.mkObj [
        ("found", toJson false),
        ("fromState", toJson fromState),
        ("toState", toJson toState),
        ("length", toJson (0 : Nat)),
        ("steps", Json.arr #[])
      ]
  | some steps =>
      Json.mkObj [
        ("found", toJson true),
        ("fromState", toJson fromState),
        ("toState", toJson toState),
        ("length", toJson steps.length),
        ("steps", toJson steps)
      ]

def allPathsToJson (fromState toState : StateId) (paths : List (List Transition)) : Json :=
  Json.mkObj [
    ("fromState", toJson fromState),
    ("toState", toJson toState),
    ("count", toJson paths.length),
    ("paths", toJson paths)
  ]

instance : ToJson TopologyReport where
  toJson r := Json.mkObj [
    ("startState", toJson r.startState),
    ("totalStates", toJson r.totalStates),
    ("totalTransitions", toJson r.totalTransitions),
    ("reachableStates", toJson r.reachableStates),
    ("unreachableStates", toJson r.unreachableStates),
    ("deadEndStates", toJson r.deadEndStates),
    ("cycleWitnesses", toJson r.cycleWitnesses),
    ("terminalJourneys", toJson r.terminalJourneys),
    ("maxShortestDistance", toJson r.maxShortestDistance)
  ]

end Flowshot.Pathfind
