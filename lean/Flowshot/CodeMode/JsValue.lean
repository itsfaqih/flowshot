/-
Pure value representation, JSON conversion, and fuel step helper for the
Flowshot Code Mode JavaScript sandbox.

`jsValueToJsonBounded`, `jsonToJsValue`, and `consumeFuel` are pure functions
with no heap or IO dependency so verification proofs can reason about them
directly.
-/
import Lean.Data.Json

namespace Flowshot.CodeMode

/-- Result of attempting to consume one step of evaluator fuel. -/
inductive FuelStep where
  | outOfFuel
  | next (remaining : Nat)
  deriving Repr, DecidableEq, Inhabited

/-- Pure fuel decrement helper for bounded evaluation. -/
def consumeFuel : Nat → FuelStep
  | 0 => .outOfFuel
  | n + 1 => .next n

/-- Runtime JavaScript value. Pure JSON-shaped constructors (`arr`, `obj`,
`map`, `set`, primitives) are used by `jsonToJsValue` and
`jsValueToJsonBounded`; `*Ref` constructors reference mutable heap entries
owned by `JsEval` and are materialized with cycle detection before calling
`jsValueToJsonBounded`. -/
inductive JsValue where
  | undefined
  | null
  | bool (b : Bool)
  | num (n : Float)
  | str (s : String)
  | arr (elems : Array JsValue)
  | obj (props : Array (String × JsValue))
  | map (entries : Array (JsValue × JsValue))
  | set (items : Array JsValue)
  | fn (id : Nat)
  | nativeFn (name : String)
  | objRef (id : Nat)
  | arrRef (id : Nat)
  | mapRef (id : Nat)
  | setRef (id : Nat)
  | err (name : String) (message : String)
  | prom (resolved : Bool) (value : JsValue)
  deriving Inhabited

/-- NaN constant. -/
def jsNaN : Float := 0.0 / 0.0

/-- Positive infinity constant. -/
def jsInf : Float := 1.0 / 0.0

/-- Negative infinity constant. -/
def jsNegInf : Float := -1.0 / 0.0

/-- Truncate a floating-point number toward zero. -/
def jsFloatTrunc (f : Float) : Float :=
  if f.isNaN || f.isInf then f
  else if f ≥ 0.0 then f.floor else f.ceil

/-- Whether `f` is a finite integer value safely representable as `Int64`. -/
def jsIsSafeInt64 (f : Float) : Bool :=
  f.isFinite && f == f.floor && f ≥ -9223372036854774784.0 && f ≤ 9223372036854774784.0

/-- Format a `Float` using JavaScript-like number formatting (no trailing
zeros on integers or decimals; `"0"` for `-0`; `"NaN"`, `"Infinity"`,
`"-Infinity"`). -/
def jsFloatToString (f : Float) : String :=
  if f.isNaN then "NaN"
  else if f.isInf then (if f > 0.0 then "Infinity" else "-Infinity")
  else if f == 0.0 then "0"
  else if jsIsSafeInt64 f then
    let i := f.toInt64.toInt
    toString i
  else
    let s := f.toString
    if s.contains '.' then
      let trimmed := s.dropEndWhile (· == '0') |>.toString
      if trimmed.endsWith "." then (trimmed.dropEnd 1).toString else trimmed
    else s

/-- Convert a `Float` to a `Lean.Json` number (`null` for `NaN`/`Infinity`). -/
def floatToJson (f : Float) : Lean.Json :=
  if !f.isFinite then .null
  else if f == 0.0 then .num (Lean.JsonNumber.fromInt 0)
  else if jsIsSafeInt64 f then
    .num (Lean.JsonNumber.fromInt f.toInt64.toInt)
  else
    match Lean.JsonNumber.fromFloat? f with
    | .inr jn => .num jn
    | .inl _ => .null

/-- JavaScript `typeof` string for a value. -/
def jsTypeof : JsValue → String
  | .undefined => "undefined"
  | .null => "object"
  | .bool _ => "boolean"
  | .num _ => "number"
  | .str _ => "string"
  | .fn _ | .nativeFn _ => "function"
  | _ => "object"

/-- JavaScript truthiness coercion (`ToBoolean`). -/
def jsIsTruthy : JsValue → Bool
  | .undefined | .null => false
  | .bool b => b
  | .num n => !n.isNaN && n != 0.0
  | .str s => !s.isEmpty
  | _ => true

/-- Whether a value is `null` or `undefined` (nullish). -/
def jsIsNullish : JsValue → Bool
  | .null | .undefined => true
  | _ => false

/-- JavaScript `SameValueZero` equality (used by `Map`, `Set`, `Array.includes`). -/
def jsSameValueZero (a b : JsValue) : Bool :=
  match a, b with
  | .undefined, .undefined => true
  | .null, .null => true
  | .bool x, .bool y => x == y
  | .num x, .num y => (x.isNaN && y.isNaN) || (x == y)
  | .str x, .str y => x == y
  | .fn x, .fn y => x == y
  | .nativeFn x, .nativeFn y => x == y
  | .objRef x, .objRef y => x == y
  | .arrRef x, .arrRef y => x == y
  | .mapRef x, .mapRef y => x == y
  | .setRef x, .setRef y => x == y
  | _, _ => false

/-- JavaScript strict equality (`===`). -/
def jsStrictEq (a b : JsValue) : Bool :=
  match a, b with
  | .undefined, .undefined => true
  | .null, .null => true
  | .bool x, .bool y => x == y
  | .num x, .num y => !x.isNaN && !y.isNaN && x == y
  | .str x, .str y => x == y
  | .fn x, .fn y => x == y
  | .nativeFn x, .nativeFn y => x == y
  | .objRef x, .objRef y => x == y
  | .arrRef x, .arrRef y => x == y
  | .mapRef x, .mapRef y => x == y
  | .setRef x, .setRef y => x == y
  | _, _ => false

/-- Pure conversion from `Lean.Json` into `JsValue`. -/
partial def jsonToJsValue : Lean.Json → JsValue
  | .null => .null
  | .bool b => .bool b
  | .num n => .num n.toFloat
  | .str s => .str s
  | .arr elems => .arr (elems.map jsonToJsValue)
  | .obj kvs =>
      let pairs := kvs.foldl (init := #[]) fun acc k v => acc.push (k, jsonToJsValue v)
      .obj pairs

private def jsValueToJsonGo : Nat → Nat → JsValue → Except String (Lean.Json × Nat)
  | _, 0, _ => .error "JSON conversion exceeded maxJsonNodes limit"
  | depth, rem + 1, v =>
      match v with
      | .undefined | .fn _ | .nativeFn _ | .prom _ _ => .ok (.null, rem)
      | .null => .ok (.null, rem)
      | .bool b => .ok (.bool b, rem)
      | .num n => .ok (floatToJson n, rem)
      | .str s => .ok (.str s, rem)
      | .err name msg =>
          match depth with
          | 0 => .error "JSON conversion exceeded maxJsonDepth limit"
          | _ + 1 =>
              if rem < 2 then .error "JSON conversion exceeded maxJsonNodes limit"
              else
                .ok (Lean.Json.mkObj [("name", .str name), ("message", .str msg)], rem - 2)
      | .arr elems =>
          match depth with
          | 0 => .error "JSON conversion exceeded maxJsonDepth limit"
          | d + 1 => do
              let (acc, r') ← elems.foldlM (init := (#[], rem)) fun (acc, r) elem => do
                let (jv, rNext) ← jsValueToJsonGo d r elem
                pure (acc.push jv, rNext)
              pure (.arr acc, r')
      | .obj props =>
          match depth with
          | 0 => .error "JSON conversion exceeded maxJsonDepth limit"
          | d + 1 => do
              let (acc, r') ← props.foldlM (init := ([], rem)) fun (acc, r) (k, pv) =>
                match pv with
                | .undefined | .fn _ | .nativeFn _ => pure (acc, r)
                | _ => do
                    let (jv, rNext) ← jsValueToJsonGo d r pv
                    pure ((k, jv) :: acc, rNext)
              pure (Lean.Json.mkObj acc.reverse, r')
      | .map _ | .set _ =>
          match depth with
          | 0 => .error "JSON conversion exceeded maxJsonDepth limit"
          | _ + 1 => .ok (Lean.Json.mkObj [], rem)
      | .objRef _ | .arrRef _ | .mapRef _ | .setRef _ =>
          .error "cannot convert unmaterialized heap reference to JSON"

/-- Pure bounded conversion from `JsValue` into `Lean.Json`, enforcing both
`maxDepth` (nesting depth) and `maxNodes` (total JSON nodes visited). -/
def jsValueToJsonBounded (maxDepth maxNodes : Nat) (v : JsValue) : Except String Lean.Json :=
  (jsValueToJsonGo maxDepth maxNodes v).map Prod.fst

end Flowshot.CodeMode
