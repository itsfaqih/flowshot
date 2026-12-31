import Lean.Data.Json

namespace Flowshot.CodeMode

open Lean (Json ToJson toJson FromJson fromJson?)

/-- Maximum number of images emitted in a single Code Mode execution. -/
def maxEmittedImages : Nat := 4

structure ImageAttachment where
  data : String
  mimeType : String := "image/png"
  deriving Repr, DecidableEq, Inhabited

instance : ToJson ImageAttachment where
  toJson a := Json.mkObj [
    ("data", toJson a.data),
    ("mimeType", toJson a.mimeType)
  ]

instance : FromJson ImageAttachment where
  fromJson? j := do
    let data ← j.getObjVal? "data" >>= Json.getStr?
    let mimeType :=
      match (j.getObjVal? "mimeType").bind Json.getStr? with
      | .ok s => s
      | .error _ => "image/png"
    pure { data := data, mimeType := mimeType }

/-- Opaque handle returned to sandboxed Code Mode scripts; resolved to base64 data only on emit. -/
structure ImageHandle where
  handle : String
  mimeType : String := "image/png"
  deriving Repr, DecidableEq, Inhabited

instance : ToJson ImageHandle where
  toJson h := Json.mkObj [
    ("handle", toJson h.handle),
    ("mimeType", toJson h.mimeType)
  ]

instance : FromJson ImageHandle where
  fromJson? j := do
    let handle ← j.getObjVal? "handle" >>= Json.getStr?
    let mimeType :=
      match (j.getObjVal? "mimeType").bind Json.getStr? with
      | .ok s => s
      | .error _ => "image/png"
    pure { handle := handle, mimeType := mimeType }

structure ImageStore where
  entries : Array (String × ImageAttachment) := #[]
  emittedIds : Array String := #[]
  deriving Repr, Inhabited

/-- Register a base64 image attachment and return its opaque handle (`img_1`, `img_2`, ...). -/
def registerImage (store : ImageStore) (att : ImageAttachment) : ImageHandle × ImageStore :=
  let id := s!"img_{store.entries.size + 1}"
  let handle : ImageHandle := { handle := id, mimeType := att.mimeType }
  (handle, { store with entries := store.entries.push (id, att) })

/-- Extract an image handle ID from a bare string, `{ handle }`, or `{ image: { handle } }`. -/
def extractHandleId (j : Lean.Json) : Option String :=
  match j.getStr? with
  | .ok s => some s
  | .error _ =>
      match (j.getObjVal? "handle").bind Json.getStr? with
      | .ok s => some s
      | .error _ =>
          match (j.getObjVal? "image").bind (fun v => (v.getObjVal? "handle").bind Json.getStr?) with
          | .ok s => some s
          | .error _ => none

/-- Record an explicit image emission: rejects forged/unknown handles, deduplicates, and enforces
    `maxEmittedImages`. -/
def emitHandle (store : ImageStore) (id : String) : Except String ImageStore :=
  if !store.entries.any (fun e => e.1 == id) then
    .error s!"Unknown image handle: {id}"
  else if store.emittedIds.contains id then
    .ok store
  else if store.emittedIds.size ≥ maxEmittedImages then
    .error s!"Image emission limit reached ({maxEmittedImages} images per execution)"
  else
    .ok { store with emittedIds := store.emittedIds.push id }

/-- Walk a JSON value (bounded by `maxDepth`) collecting string `handle` fields from objects. -/
def scanJsonHandles (j : Lean.Json) (maxDepth : Nat := 32) : List String :=
  let rec go (j : Json) (depth : Nat) : List String :=
    match depth with
    | 0 => []
    | d + 1 =>
        match j with
        | .obj _ =>
            let here :=
              match (j.getObjVal? "handle").bind Json.getStr? with
              | .ok s => [s]
              | .error _ => []
            match j.getObj? with
            | .ok m => here ++ (m.toList.flatMap fun (_, v) => go v d)
            | .error _ => here
        | .arr xs => xs.toList.flatMap fun v => go v d
        | _ => []
  go j maxDepth

/-- Resolve final images for one execution: explicitly emitted handles first, then handles found in
    the final return JSON, keeping only registered handles, deduplicating in order, capped at
    `maxEmittedImages`. -/
def resolveFinalImages (store : ImageStore) (finalJson : Lean.Json) : Array ImageAttachment :=
  let ids := store.emittedIds.toList ++ scanJsonHandles finalJson
  let rec loop (ids : List String) (seen : List String) (acc : Array ImageAttachment) :
      Array ImageAttachment :=
    match ids with
    | [] => acc
    | id :: rest =>
        if acc.size ≥ maxEmittedImages then acc
        else if seen.contains id then loop rest seen acc
        else
          match store.entries.find? (fun e => e.1 == id) with
          | some (_, att) => loop rest (id :: seen) (acc.push att)
          | none => loop rest seen acc
  loop ids [] #[]

end Flowshot.CodeMode
