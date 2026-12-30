import Lean.Data.Json

namespace Flowshot.Flow

open Lean (Json ToJson toJson FromJson fromJson?)

structure ReachedFrom where
  screenId : String
  kind : String
  label : String
  deriving Repr, BEq, Inhabited

structure FlowScreen where
  id : String
  kind : String
  title : String
  urlPattern : String
  structureHash : String
  image : String
  reachedFrom : Option ReachedFrom := none
  deriving Repr, BEq, Inhabited

inductive FlowNode where
  | node (screen : FlowScreen) (matched : Bool) (children : List FlowNode)
  deriving Repr, BEq, Inhabited

instance : ToJson ReachedFrom where
  toJson r := Json.mkObj
    [ ("screenId", toJson r.screenId)
    , ("kind", toJson r.kind)
    , ("label", toJson r.label)
    ]

instance : ToJson FlowScreen where
  toJson s := Json.mkObj
    [ ("id", toJson s.id)
    , ("kind", toJson s.kind)
    , ("title", toJson s.title)
    , ("urlPattern", toJson s.urlPattern)
    , ("structureHash", toJson s.structureHash)
    , ("image", toJson s.image)
    , ("reachedFrom", match s.reachedFrom with | none => Json.null | some r => toJson r)
    ]

partial def flowNodeToJson : FlowNode → Json
  | .node screen matched children =>
      Json.mkObj
        [ ("screen", toJson screen)
        , ("matched", toJson matched)
        , ("children", Json.arr (children.toArray.map flowNodeToJson))
        ]

instance : ToJson FlowNode where
  toJson := flowNodeToJson

/-- Insert `child` under `parentId` inside a forest of `FlowNode`s, returning `(updated, inserted)`. -/
def insertUnder (parentId : String) (child : FlowNode) : List FlowNode → List FlowNode × Bool
  | [] => ([], false)
  | .node s m kids :: rest =>
      if s.id == parentId then
        (.node s m (kids ++ [child]) :: rest, true)
      else
        let (kids', ok1) := insertUnder parentId child kids
        if ok1 then
          (.node s m kids' :: rest, true)
        else
          let (rest', ok2) := insertUnder parentId child rest
          (.node s m kids :: rest', ok2)

/-- Nest each screen under the screen it was reached from; a screen whose source is missing or
    listed later starts a root flow, so every screen appears exactly once. -/
def buildFlows (screens : List FlowScreen) : List FlowNode :=
  screens.foldl (fun roots scr =>
    let leaf := FlowNode.node scr true []
    match scr.reachedFrom with
    | none => roots ++ [leaf]
    | some rf =>
        let (updated, inserted) := insertUnder rf.screenId leaf roots
        if inserted then updated else roots ++ [leaf]) []

/-- Filter flows keeping matching screens and any ancestor needed to show their path. -/
def filterFlows (keep : FlowScreen → Bool) : List FlowNode → List FlowNode
  | [] => []
  | .node s _ kids :: rest =>
      let kids' := filterFlows keep kids
      let matched := keep s
      let tail := filterFlows keep rest
      if matched || !kids'.isEmpty then
        .node s matched kids' :: tail
      else
        tail

/-- Depth-first preorder listing of all nodes in a flow forest. -/
def flowOrder : List FlowNode → List FlowNode
  | [] => []
  | n@(.node _ _ kids) :: rest => n :: (flowOrder kids ++ flowOrder rest)

/-- Total number of nodes in a flow forest. -/
def flowCount : List FlowNode → Nat
  | [] => 0
  | .node _ _ kids :: rest => 1 + flowCount kids + flowCount rest

/-- Locate a screen and its optional parent screen ID in a flow forest. -/
def findFlowParent (screenId : String) (parentId : Option String := none) :
    List FlowNode → Option (FlowScreen × Option String)
  | [] => none
  | .node s _ kids :: rest =>
      if s.id == screenId then some (s, parentId)
      else
        match findFlowParent screenId (some s.id) kids with
        | some hit => some hit
        | none => findFlowParent screenId parentId rest

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

private theorem flowCount_append (xs ys : List FlowNode) :
    flowCount (xs ++ ys) = flowCount xs + flowCount ys := by
  induction xs with
  | nil => simp [flowCount]
  | cons a b ih =>
      cases a with
      | node _ _ ks => simp [flowCount, ih]; omega

private theorem insertUnder_count (parentId : String) (child : FlowNode) (roots : List FlowNode) :
    flowCount (insertUnder parentId child roots).1 =
      if (insertUnder parentId child roots).2 then
        flowCount roots + flowCount [child]
      else
        flowCount roots := by
  match roots with
  | [] => simp [insertUnder, flowCount]
  | .node s m kids :: rest =>
      simp only [insertUnder]
      by_cases heq : s.id == parentId
      · simp only [heq, ↓reduceIte, flowCount]
        rw [flowCount_append]
        omega
      · simp only [heq, Bool.false_eq_true, ↓reduceIte]
        have hKids := insertUnder_count parentId child kids
        have hRest := insertUnder_count parentId child rest
        cases hk : insertUnder parentId child kids with
        | mk kids' ok1 =>
            rw [hk] at hKids
            cases ok1
            · simp only [Bool.false_eq_true, ↓reduceIte] at hKids ⊢
              cases hr : insertUnder parentId child rest with
              | mk rest' ok2 =>
                  rw [hr] at hRest
                  cases ok2 <;> simp [flowCount] at hRest ⊢ <;> omega
            · simp only [↓reduceIte, flowCount] at hKids ⊢
              omega
termination_by sizeOf roots

/-- Every input screen appears exactly once in `buildFlows screens` (zero drops, zero duplicates). -/
theorem buildFlows_exact_count (screens : List FlowScreen) :
    flowCount (buildFlows screens) = screens.length := by
  unfold buildFlows
  suffices h : ∀ (ss : List FlowScreen) (init : List FlowNode),
      flowCount (ss.foldl (fun roots scr =>
        let leaf := FlowNode.node scr true []
        match scr.reachedFrom with
        | none => roots ++ [leaf]
        | some rf =>
            let res := insertUnder rf.screenId leaf roots
            if res.2 then res.1 else roots ++ [leaf]) init) = flowCount init + ss.length by
    simpa [flowCount] using h screens []
  intro ss
  induction ss with
  | nil => intro init; simp
  | cons s rest ih =>
      intro init
      simp only [List.foldl_cons, List.length_cons]
      rw [ih]
      cases s.reachedFrom with
      | none =>
          rw [flowCount_append]
          simp [flowCount]
          omega
      | some rf =>
          dsimp only
          have hc := insertUnder_count rf.screenId (FlowNode.node s true []) init
          cases hres : insertUnder rf.screenId (FlowNode.node s true []) init with
          | mk upd ok =>
              rw [hres] at hc
              cases ok
              · simp only [Bool.false_eq_true, ↓reduceIte]
                rw [flowCount_append]
                simp [flowCount]
                omega
              · simp only [↓reduceIte] at hc ⊢
                simp [flowCount] at hc
                omega

/-- `buildFlows` is purely deterministic. -/
theorem buildFlows_deterministic {a b : List FlowScreen} (h : a = b) :
    buildFlows a = buildFlows b :=
  congrArg buildFlows h

end Flowshot.Flow
