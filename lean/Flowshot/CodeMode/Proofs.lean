import Flowshot.CodeMode.Catalog
import Flowshot.CodeMode.Policy
import Flowshot.CodeMode.Output
import Flowshot.CodeMode.Images
import Flowshot.CodeMode.JsValue

namespace Flowshot.CodeMode

/-- All 27 operation names in `catalogOps` are unique. -/
theorem operations_names_nodup : (catalogOps.map (·.name)).Nodup := by
  decide

/-- Every operation exposed on HTTP `/mcp` (`http = .allowed`) is strictly read-only. -/
theorem http_allowed_are_readOnly :
    ∀ op ∈ catalogOps, op.http = .allowed → op.access = .readOnly := by
  decide

/-- Authorization soundness for HTTP `/mcp`: any permitted call must target an `http = .allowed`
    operation with no non-empty path-override parameter. -/
theorem authorizeHttp_sound :
    ∀ op args, authorizeOp .readOnlyHttp op args = .ok () →
      op.http = .allowed ∧ pathOverrideViolation op args = none := by
  intro op args h
  unfold authorizeOp at h
  cases hhttp : op.http with
  | localOnly =>
      simp [hhttp] at h
  | allowed =>
      cases hviol : pathOverrideViolation op args with
      | some param =>
          simp [hhttp, hviol] at h
      | none =>
          exact ⟨rfl, rfl⟩

/-- Every operation visible in HTTP read-only mode is both HTTP-allowed and read-only. -/
theorem visibleOps_http_readOnly :
    ∀ op ∈ visibleOps true, op.http = .allowed ∧ op.access = .readOnly := by
  intro op hmem
  unfold visibleOps at hmem
  simp only [↓reduceIte, List.mem_filter, beq_iff_eq] at hmem
  exact ⟨hmem.2, http_allowed_are_readOnly op hmem.1 hmem.2⟩

private theorem infix_append_left {α : Type} {a b c : List α} (h : a <:+: b) :
    a <:+: (b ++ c) := by
  rcases h with ⟨l, r, rfl⟩
  exact ⟨l, r ++ c, by simp [List.append_assoc]⟩

private theorem infix_append_right {α : Type} {a b c : List α} (h : a <:+: c) :
    a <:+: (b ++ c) := by
  rcases h with ⟨l, r, rfl⟩
  exact ⟨b ++ l, r, by simp [List.append_assoc]⟩

private theorem mem_intercalate_infix (sep : String) :
    ∀ (lines : List String) (line : String),
      line ∈ lines → line.toList <:+: (String.intercalate sep lines).toList
  | [], _, h => nomatch h
  | [x], line, h => by
      simp only [List.mem_singleton] at h
      subst h
      simp [String.intercalate_singleton]
  | x :: y :: rest, line, h => by
      rw [String.intercalate_cons_cons, String.toList_append, String.toList_append]
      rcases List.mem_cons.mp h with rfl | htail
      · exact infix_append_left (infix_append_left (List.infix_refl _))
      · exact infix_append_right (mem_intercalate_infix sep (y :: rest) line htail)

private def isSublistBool : List Char → List Char → Bool
  | [], _ => true
  | _, [] => false
  | n, h :: hs => n.isPrefixOf (h :: hs) || isSublistBool n hs

private theorem isSublistBool_sound (n h : List Char) (heq : isSublistBool n h = true) :
    n <:+: h := by
  induction h generalizing n with
  | nil =>
      cases n with
      | nil => exact List.infix_refl []
      | cons _ _ => simp [isSublistBool] at heq
  | cons x xs ih =>
      cases n with
      | nil => exact ⟨[], x :: xs, rfl⟩
      | cons y ys =>
          simp only [isSublistBool, Bool.or_eq_true] at heq
          rcases heq with hpfx | htail
          · rcases List.isPrefixOf_iff_prefix.mp hpfx with ⟨r, hr⟩
            exact ⟨[], r, hr⟩
          · exact infix_append_right (b := [x]) (ih (y :: ys) htail)

/-- The generated TypeScript declarations for stdio include every visible operation name. -/
theorem tsDecl_covers_stdio_ops :
    ∀ op ∈ visibleOps false, (renderTsDeclarations false).contains op.name = true := by
  intro op hmem
  rw [String.contains_string_iff]
  unfold renderTsDeclarations
  refine List.IsInfix.trans ?_ (mem_intercalate_infix "\n" _ _
    (List.mem_append_left _ (List.mem_append_right _ (List.mem_append_left _ (List.mem_map_of_mem hmem)))))
  apply isSublistBool_sound
  revert op hmem
  decide

/-- The generated TypeScript declarations for HTTP `/mcp` include every visible HTTP operation name. -/
theorem tsDecl_covers_http_ops :
    ∀ op ∈ visibleOps true, (renderTsDeclarations true).contains op.name = true := by
  intro op hmem
  rw [String.contains_string_iff]
  unfold renderTsDeclarations
  refine List.IsInfix.trans ?_ (mem_intercalate_infix "\n" _ _
    (List.mem_append_left _ (List.mem_append_right _ (List.mem_append_left _ (List.mem_map_of_mem hmem)))))
  apply isSublistBool_sound
  revert op hmem
  decide

/-- Output within `maxChars` is returned unchanged. -/
theorem truncateOutput_short_unchanged :
    ∀ s n, s.length ≤ n → truncateOutput s n = s := by
  intro s n h
  simp [truncateOutput, h]

/-- Truncated output length is bounded by `maxChars + truncationMarker.length`. -/
theorem truncateOutput_length_bound :
    ∀ s n, s.length > n → (truncateOutput s n).length ≤ n + truncationMarker.length := by
  intro s n h
  have hnot : ¬ s.length ≤ n := Nat.not_le_of_gt h
  unfold truncateOutput
  simp only [hnot, ↓reduceIte, String.length_append, String.length_ofList, List.length_take]
  exact Nat.add_le_add_right (Nat.min_le_left n s.toList.length) truncationMarker.length

/-- Truncated output always ends with `truncationMarker`. -/
theorem truncateOutput_marks_overflow :
    ∀ s n, s.length > n → (truncateOutput s n).endsWith truncationMarker = true := by
  intro s n h
  have hnot : ¬ s.length ≤ n := Nat.not_le_of_gt h
  unfold truncateOutput
  simp only [hnot, ↓reduceIte]
  rw [String.endsWith_eq_endsWith_toSlice, String.Slice.endsWith_string_iff, String.copy_toSlice]
  simp [String.toList_append]

/-- Consuming fuel when zero remains always signals `.outOfFuel`. -/
theorem consumeFuel_zero : consumeFuel 0 = .outOfFuel := rfl

/-- `emitHandle` always rejects handles not registered in the current `ImageStore`. -/
theorem emitHandle_rejects_unknown :
    ∀ store id, (!store.entries.any (fun e => e.1 == id)) = true →
      (emitHandle store id).isOk = false := by
  intro store id h
  simp [emitHandle, h, Except.isOk, Except.toBool]

private theorem resolveFinalImages_loop_size_le (store : ImageStore) :
    ∀ (ids seen : List String) (acc : Array ImageAttachment),
      acc.size ≤ maxEmittedImages →
      (resolveFinalImages.loop store ids seen acc).size ≤ maxEmittedImages
  | [], _, acc, hacc => by
      simpa [resolveFinalImages.loop] using hacc
  | id :: rest, seen, acc, hacc => by
      unfold resolveFinalImages.loop
      by_cases hfull : acc.size ≥ maxEmittedImages
      · simp [hfull, hacc]
      · simp only [hfull, ↓reduceIte]
        by_cases hseen : seen.contains id
        · simp only [hseen]
          exact resolveFinalImages_loop_size_le store rest seen acc hacc
        · simp only [hseen]
          cases hfind : store.entries.find? (fun e => e.1 == id) with
          | none =>
              exact resolveFinalImages_loop_size_le store rest seen acc hacc
          | some pair =>
              have hlt : acc.size < maxEmittedImages := Nat.lt_of_not_ge hfull
              have hpush : (acc.push pair.2).size ≤ maxEmittedImages := by
                simpa [Array.size_push] using Nat.succ_le_of_lt hlt
              exact resolveFinalImages_loop_size_le store rest (id :: seen) (acc.push pair.2) hpush

/-- `resolveFinalImages` never returns more than `maxEmittedImages` attachments. -/
theorem resolveFinalImages_bounded :
    ∀ store j, (resolveFinalImages store j).size ≤ maxEmittedImages := by
  intro store j
  unfold resolveFinalImages
  exact resolveFinalImages_loop_size_le store _ [] #[] (Nat.zero_le _)

end Flowshot.CodeMode
