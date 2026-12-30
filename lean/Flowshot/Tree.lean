namespace Flowshot.Tree

/-- Platform-agnostic accessibility tree node shared across Web ARIA, Electron,
    iOS/Android accessibility trees, Anomaly Rune, and macOS/Windows desktop APIs.
    `states` holds semantic state flags (`checked`, `selected`, `pressed`, `expanded`,
    `disabled`, `nonempty`, or active structural markers) so toggling interactive UI
    controls produces distinct state fingerprints. -/
inductive A11yNode where
  | node (role : String) (level : Option Nat) (states : List String) (children : List A11yNode)
  deriving Repr, BEq, Inhabited

/-- Roles that carry dynamic content rather than structural layout. -/
def dataOnlyRoles : List String := ["text", "img"]

/-- Collection roles whose repeated children collapse into a canonical sorted set.
    Note: `radiogroup`, `tablist`, and `listbox` are handled in `orderedChoiceRoles` instead
    because changing which option is selected must remain structurally distinguishable. -/
def collectionRoles : List String :=
  ["list", "table", "rowgroup", "grid", "treegrid", "tree", "feed", "menu"]

/-- Ordered choice containers whose children must keep exact positional identity
    (neither sorted-deduped nor run-collapsed) so selecting option `i` vs option `j`
    in a 4+ item `tablist`, `radiogroup`, or `listbox` always produces distinct fingerprints. -/
def orderedChoiceRoles : List String :=
  ["tablist", "radiogroup", "listbox"]

/-- Collapse consecutive equal elements so varying sibling counts share a template key. -/
def collapseRuns : List String → List String
  | [] => []
  | [x] => [x]
  | x :: y :: rest =>
      if x = y then collapseRuns (y :: rest)
      else x :: collapseRuns (y :: rest)

/-- Predicate stating that no two adjacent elements in a list are equal. -/
inductive NoAdjDup : List String → Prop where
  | nil : NoAdjDup []
  | single (x : String) : NoAdjDup [x]
  | cons {x y : String} {xs : List String} (hne : x ≠ y) (hrest : NoAdjDup (y :: xs)) :
      NoAdjDup (x :: y :: xs)

theorem collapseRuns_cons_head (y : String) (rest : List String) :
    ∃ tail, collapseRuns (y :: rest) = y :: tail := by
  induction rest generalizing y with
  | nil =>
      exact ⟨[], rfl⟩
  | cons z zs ih =>
      by_cases h : y = z
      · subst h
        simpa [collapseRuns] using ih y
      · exact ⟨collapseRuns (z :: zs), by simp [collapseRuns, h]⟩

theorem collapseRuns_noAdjDup (xs : List String) : NoAdjDup (collapseRuns xs) := by
  induction xs with
  | nil =>
      exact .nil
  | cons x rest ih =>
      cases rest with
      | nil =>
          exact .single x
      | cons y zs =>
          by_cases h : x = y
          · simp [collapseRuns, h]
            exact ih
          · simp [collapseRuns, h]
            obtain ⟨tail, htail⟩ := collapseRuns_cons_head y zs
            rw [htail]
            rw [htail] at ih
            exact .cons h ih

theorem collapseRuns_of_noAdjDup {xs : List String} (h : NoAdjDup xs) :
    collapseRuns xs = xs := by
  induction h with
  | nil => rfl
  | single _ => rfl
  | cons hne _ ih =>
      simp [collapseRuns, hne, ih]

/-- Collapsing consecutive runs is idempotent. -/
theorem collapseRuns_idempotent (xs : List String) :
    collapseRuns (collapseRuns xs) = collapseRuns xs :=
  collapseRuns_of_noAdjDup (collapseRuns_noAdjDup xs)

/-- Collapsing consecutive runs never increases list length. -/
theorem collapseRuns_length_le (xs : List String) :
    (collapseRuns xs).length ≤ xs.length := by
  induction xs with
  | nil => simp [collapseRuns]
  | cons x rest ih =>
      cases rest with
      | nil => simp [collapseRuns]
      | cons y zs =>
          by_cases h : x = y
          · simp [collapseRuns, h]
            exact Nat.le_trans ih (Nat.le_succ _)
          · simp [collapseRuns, h]
            exact ih

/-- Collapsing consecutive runs preserves exact element membership. -/
theorem collapseRuns_mem_iff (a : String) (xs : List String) :
    a ∈ collapseRuns xs ↔ a ∈ xs := by
  induction xs with
  | nil => simp [collapseRuns]
  | cons x rest ih =>
      cases rest with
      | nil => simp [collapseRuns]
      | cons y zs =>
          by_cases h : x = y
          · subst h
            simp [collapseRuns, ih]
          · simp [collapseRuns, h, ih]

/-- Insert into a strictly-sorted unique list of strings. -/
def insertSortedUnique (x : String) : List String → List String
  | [] => [x]
  | y :: ys =>
      if x = y then y :: ys
      else if x < y then x :: y :: ys
      else y :: insertSortedUnique x ys

/-- Canonical sorted deduplication for collection children and node state flags. -/
def dedupSorted : List String → List String
  | [] => []
  | x :: xs => insertSortedUnique x (dedupSorted xs)

theorem insertSortedUnique_mem_iff (a x : String) (xs : List String) :
    a ∈ insertSortedUnique x xs ↔ a = x ∨ a ∈ xs := by
  induction xs with
  | nil =>
      simp [insertSortedUnique]
  | cons y ys ih =>
      by_cases hxy : x = y
      · subst hxy
        simp [insertSortedUnique]
      · by_cases hlt : x < y
        · simp [insertSortedUnique, hxy, hlt]
        · simp [insertSortedUnique, hxy, hlt, ih, or_left_comm]

theorem dedupSorted_mem_iff (a : String) (xs : List String) :
    a ∈ dedupSorted xs ↔ a ∈ xs := by
  induction xs with
  | nil => simp [dedupSorted]
  | cons x rest ih =>
      simp [dedupSorted, insertSortedUnique_mem_iff, ih]

theorem dedupSorted_length_le (xs : List String) :
    (dedupSorted xs).length ≤ xs.length := by
  have insert_le : ∀ (x : String) (ys : List String),
      (insertSortedUnique x ys).length ≤ ys.length + 1 := by
    intro x ys
    induction ys with
    | nil => simp [insertSortedUnique]
    | cons y rest ih =>
        by_cases hxy : x = y
        · simp [insertSortedUnique, hxy]
        · by_cases hlt : x < y
          · simp [insertSortedUnique, hxy, hlt]
          · simp [insertSortedUnique, hxy, hlt]
            exact ih
  induction xs with
  | nil => simp [dedupSorted]
  | cons x rest ih =>
      simp [dedupSorted]
      exact Nat.le_trans (insert_le x (dedupSorted rest)) (Nat.succ_le_succ ih)

def joinComma : List String → String
  | [] => ""
  | [x] => x
  | x :: xs => x ++ "," ++ joinComma xs

def formatStates (states : List String) : String :=
  let canon := dedupSorted states
  if canon.isEmpty then "" else "[" ++ joinComma canon ++ "]"

mutual
  def skeletonOf : A11yNode → String
    | .node role level states children =>
        let childKeys := layoutChildren children
        let kept :=
          if collectionRoles.contains role then dedupSorted childKeys
          else if orderedChoiceRoles.contains role then childKeys
          else collapseRuns childKeys
        let lvl := match level with | none => "" | some n => "@" ++ toString n
        let st := formatStates states
        if kept.isEmpty then role ++ lvl ++ st
        else role ++ lvl ++ st ++ "(" ++ joinComma kept ++ ")"

  def layoutChildren : List A11yNode → List String
    | [] => []
    | (.node role level states children) :: rest =>
        if dataOnlyRoles.contains role then layoutChildren rest
        else skeletonOf (.node role level states children) :: layoutChildren rest
end

/-- Canonical structural fingerprint of a cross-platform accessibility tree. -/
def structureOf (tree : List A11yNode) : String :=
  joinComma (collapseRuns (layoutChildren tree))

/-- Structural fingerprinting is purely deterministic. -/
theorem structureOf_deterministic {t₁ t₂ : List A11yNode} (h : t₁ = t₂) :
    structureOf t₁ = structureOf t₂ :=
  congrArg structureOf h

theorem structureOf_nil : structureOf [] = "" := rfl

/-- Toggling a semantic state flag (e.g. `pressed`, `selected`, `checked`, `nonempty`)
    produces a distinct structural skeleton from an unflagged node. -/
theorem skeletonOf_state_distinguishes_flag (role : String) (level : Option Nat)
    (flag : String) :
    skeletonOf (.node role level [flag] []) ≠ skeletonOf (.node role level [] []) := by
  intro heq
  cases level <;>
    simp [skeletonOf, layoutChildren, formatStates, dedupSorted, collapseRuns, insertSortedUnique, joinComma] at heq <;>
    (have hlen := congrArg String.length heq; simp [String.length_append] at hlen;
     have hbr : ("[" : String).length = 1 := rfl; rw [hbr] at hlen; omega)

/-- Selecting option 1 vs option 2 in a `radiogroup` yields distinct structural fingerprints. -/
theorem radiogroup_selection_distinguished :
    skeletonOf (.node "radiogroup" none []
      [ .node "radio" none ["checked"] [], .node "radio" none [] [] ]) ≠
    skeletonOf (.node "radiogroup" none []
      [ .node "radio" none [] [], .node "radio" none ["checked"] [] ]) := by
  decide

/-- Selecting middle tab 1 vs middle tab 2 in a 4-tab `tablist` yields distinct fingerprints
    (preventing `collapseRuns` from collapsing both to `tab,tab[selected],tab`). -/
theorem tablist_middle_options_distinguished :
    skeletonOf (.node "tablist" none []
      [ .node "tab" none [] []
      , .node "tab" none ["selected"] []
      , .node "tab" none [] []
      , .node "tab" none [] [] ]) ≠
    skeletonOf (.node "tablist" none []
      [ .node "tab" none [] []
      , .node "tab" none [] []
      , .node "tab" none ["selected"] []
      , .node "tab" none [] [] ]) := by
  decide

/-- Selecting middle radio 1 vs middle radio 2 in a 4-option `radiogroup` yields distinct
    fingerprints. -/
theorem radiogroup_middle_options_distinguished :
    skeletonOf (.node "radiogroup" none []
      [ .node "radio" none [] []
      , .node "radio" none ["checked"] []
      , .node "radio" none [] []
      , .node "radio" none [] [] ]) ≠
    skeletonOf (.node "radiogroup" none []
      [ .node "radio" none [] []
      , .node "radio" none [] []
      , .node "radio" none ["checked"] []
      , .node "radio" none [] [] ]) := by
  decide

end Flowshot.Tree
