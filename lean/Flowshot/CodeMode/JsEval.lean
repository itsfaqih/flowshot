/-
Pure Lean 4 sandboxed JavaScript evaluator for Flowshot Code Mode.

Runs a bounded, single-threaded subset of JavaScript with:
- lexical scoping, closures with mutable cells, and per-iteration `for (let ...)` bindings
- object/array destructuring, default params, rest params, spread, optional chaining
- template literals, loops, `switch`, `try/catch/finally`, optional catch binding
- `codemode` host namespace backed by `HostHandler` (no direct IO or network access)
- allowlisted built-in stdlib (`Array`, `String`, `Object`, `JSON`, `Math`, `Promise`,
  `Map`, `Set`, `Number`, `Boolean`, `Error`, `TypeError`, `RangeError`, `console`)
- strict uncatchable resource limits (`maxFuel`, `maxCallDepth`, `maxHostCalls`, etc.)
- prototype-pollution guards (`__proto__`, `prototype`, `constructor`)
-/
import Lean.Data.Json
import Flowshot.CodeMode.JsAst
import Flowshot.CodeMode.JsLexer
import Flowshot.CodeMode.JsParser
import Flowshot.CodeMode.JsValue

namespace Flowshot.CodeMode

/-- Host side effects emitted by a Code Mode script. -/
inductive HostEffect where
  | callOp (name : String) (args : Lean.Json)
  | emitImage (ref : Lean.Json)
  | searchOps (query : Option String)
  | describeOp (name : String)
  | log (level : String) (text : String)
  deriving Inhabited

/-- Resource bounds enforced during parsing, evaluation, and JSON marshaling. -/
structure ExecLimits where
  maxSourceBytes : Nat := 65536
  maxParseDepth : Nat := 256
  maxFuel : Nat := 200000
  maxCallDepth : Nat := 64
  maxHostCalls : Nat := 32
  maxStringLen : Nat := 1000000
  maxArrayLen : Nat := 20000
  maxObjKeys : Nat := 10000
  maxJsonDepth : Nat := 64
  maxJsonNodes : Nat := 50000
  maxConsoleLines : Nat := 200
  deriving Repr, Inhabited

/-- Result of executing one Code Mode JavaScript script. -/
structure JsExecOutput where
  returnValue : Lean.Json
  returnIsString : Bool := false
  returnRawString : String := ""
  returnIsUndefined : Bool := false
  consoleLines : Array String := #[]
  hostCallsUsed : Nat := 0
  deriving Inhabited

/-- Callback handling host effects from `codemode.*` and `console.*`. -/
abbrev HostHandler := HostEffect → IO (Except String Lean.Json)

/-! ## Internal runtime state -/

private structure Binding where
  cell : Nat
  isConst : Bool
  deriving Inhabited

private structure EnvFrame where
  parent : Option Nat
  bindings : Array (String × Binding) := #[]
  isFuncScope : Bool := false
  deriving Inhabited

private structure JsClosure where
  fn : JsFn
  env : Nat
  deriving Inhabited

private inductive EvalSignal where
  | brk
  | cont
  | ret (val : JsValue)
  | throwVal (val : JsValue)
  | fatal (msg : String)
  deriving Inhabited

private structure JsState where
  cells : Array JsValue := #[]
  envs : Array EnvFrame := #[]
  objs : Array (Array (String × JsValue)) := #[]
  arrs : Array (Array JsValue) := #[]
  maps : Array (Array (JsValue × JsValue)) := #[]
  sets : Array (Array JsValue) := #[]
  fns : Array JsClosure := #[]
  fuel : Nat
  callDepth : Nat := 0
  hostCallsUsed : Nat := 0
  consoleLines : Array String := #[]
  limits : ExecLimits
  handler : HostHandler

private abbrev EvalM := ExceptT EvalSignal (StateT JsState IO)

private def forbiddenGlobals : Array String :=
  #["fetch", "process", "require", "fs", "eval", "Function", "globalThis",
    "window", "document", "global", "Buffer", "child_process", "Deno", "Bun",
    "WebSocket", "XMLHttpRequest", "importScripts", "setTimeout", "setInterval",
    "module", "exports", "__dirname", "__filename"]

private def forbiddenProps : Array String :=
  #["__proto__", "prototype", "constructor"]

private def isForbiddenProp (prop : String) : Bool :=
  forbiddenProps.contains prop

private def throwJs (name msg : String) : EvalM α :=
  throw (.throwVal (.err name msg))

private def throwFatal (msg : String) : EvalM α :=
  throw (.fatal msg)

private def checkPropAllowed (prop : String) : EvalM Unit :=
  if isForbiddenProp prop then
    throwJs "TypeError" s!"Access to '{prop}' is forbidden in the Code Mode sandbox"
  else pure ()

private def tickFuel : EvalM Unit := do
  let st ← get
  match consumeFuel st.fuel with
  | .outOfFuel =>
      throwFatal s!"Execution fuel limit ({st.limits.maxFuel}) exceeded"
  | .next rem =>
      set { st with fuel := rem }

private def checkStringLen (s : String) : EvalM String := do
  let st ← get
  if s.length > st.limits.maxStringLen then
    throwFatal s!"String length limit ({st.limits.maxStringLen}) exceeded"
  return s

private def checkArrayLen (n : Nat) : EvalM Unit := do
  let st ← get
  if n > st.limits.maxArrayLen then
    throwFatal s!"Array length limit ({st.limits.maxArrayLen}) exceeded"

private def checkObjKeys (n : Nat) : EvalM Unit := do
  let st ← get
  if n > st.limits.maxObjKeys then
    throwFatal s!"Object key limit ({st.limits.maxObjKeys}) exceeded"

/-! ## Heap allocation & mutation helpers -/

private def allocCell (v : JsValue) : EvalM Nat := do
  let st ← get
  let id := st.cells.size
  set { st with cells := st.cells.push v }
  return id

private def readCell (id : Nat) : EvalM JsValue := do
  let st ← get
  return st.cells.getD id .undefined

private def writeCell (id : Nat) (v : JsValue) : EvalM Unit := do
  modify fun st =>
    if id < st.cells.size then { st with cells := st.cells.set! id v } else st

private def allocEnv (parent : Option Nat) (isFuncScope : Bool) : EvalM Nat := do
  let st ← get
  let id := st.envs.size
  set { st with envs := st.envs.push { parent, bindings := #[], isFuncScope } }
  return id

private def allocObj (props : Array (String × JsValue) := #[]) : EvalM JsValue := do
  checkObjKeys props.size
  let st ← get
  let id := st.objs.size
  set { st with objs := st.objs.push props }
  return .objRef id

private def allocArr (elems : Array JsValue := #[]) : EvalM JsValue := do
  checkArrayLen elems.size
  let st ← get
  let id := st.arrs.size
  set { st with arrs := st.arrs.push elems }
  return .arrRef id

private def allocMap (entries : Array (JsValue × JsValue) := #[]) : EvalM JsValue := do
  let st ← get
  let id := st.maps.size
  set { st with maps := st.maps.push entries }
  return .mapRef id

private def allocSet (items : Array JsValue := #[]) : EvalM JsValue := do
  let st ← get
  let id := st.sets.size
  set { st with sets := st.sets.push items }
  return .setRef id

private def allocFn (fn : JsFn) (env : Nat) : EvalM JsValue := do
  let st ← get
  let id := st.fns.size
  set { st with fns := st.fns.push { fn, env } }
  return .fn id

private def getObjProps (id : Nat) : EvalM (Array (String × JsValue)) := do
  let st ← get
  return st.objs.getD id #[]

private def setObjProps (id : Nat) (props : Array (String × JsValue)) : EvalM Unit := do
  checkObjKeys props.size
  modify fun st =>
    if id < st.objs.size then { st with objs := st.objs.set! id props } else st

private def getArrElems (id : Nat) : EvalM (Array JsValue) := do
  let st ← get
  return st.arrs.getD id #[]

private def setArrElems (id : Nat) (elems : Array JsValue) : EvalM Unit := do
  checkArrayLen elems.size
  modify fun st =>
    if id < st.arrs.size then { st with arrs := st.arrs.set! id elems } else st

private def getMapEntries (id : Nat) : EvalM (Array (JsValue × JsValue)) := do
  let st ← get
  return st.maps.getD id #[]

private def setMapEntries (id : Nat) (entries : Array (JsValue × JsValue)) : EvalM Unit := do
  checkObjKeys entries.size
  modify fun st =>
    if id < st.maps.size then { st with maps := st.maps.set! id entries } else st

private def getSetItems (id : Nat) : EvalM (Array JsValue) := do
  let st ← get
  return st.sets.getD id #[]

private def setSetItems (id : Nat) (items : Array JsValue) : EvalM Unit := do
  checkArrayLen items.size
  modify fun st =>
    if id < st.sets.size then { st with sets := st.sets.set! id items } else st

private def objLookup (props : Array (String × JsValue)) (key : String) : Option JsValue :=
  Id.run do
    for i in [0:props.size] do
      let idx := props.size - 1 - i
      let (k, v) := props[idx]!
      if k == key then return some v
    return none

private def objHasKey (props : Array (String × JsValue)) (key : String) : Bool :=
  props.any fun (k, _) => k == key

private def objUpsert (props : Array (String × JsValue)) (key : String) (val : JsValue) :
    Array (String × JsValue) :=
  Id.run do
    for i in [0:props.size] do
      if (props[i]!).1 == key then
        return props.set! i (key, val)
    return props.push (key, val)

/-! ## Environment & binding helpers -/

private def bindInEnv (envId : Nat) (name : String) (val : JsValue) (isConst : Bool) :
    EvalM Unit := do
  let st ← get
  let frame := st.envs.getD envId { parent := none }
  -- Re-binding an existing variable in the same frame updates its cell (for var/hoisting)
  match frame.bindings.find? fun (n, _) => n == name with
  | some (_, b) =>
      if b.isConst && isConst then
        throwJs "SyntaxError" s!"Identifier '{name}' has already been declared"
      writeCell b.cell val
  | none =>
      let cid ← allocCell val
      modify fun s =>
        let f := s.envs.getD envId { parent := none }
        let f' := { f with bindings := f.bindings.push (name, { cell := cid, isConst }) }
        if envId < s.envs.size then { s with envs := s.envs.set! envId f' } else s

private partial def findFuncScope (envId : Nat) : EvalM Nat := do
  let st ← get
  let frame := st.envs.getD envId { parent := none, isFuncScope := true }
  if frame.isFuncScope then return envId
  match frame.parent with
  | some p => findFuncScope p
  | none => return envId

private def bindDecl (envId : Nat) (kind : DeclKind) (name : String) (val : JsValue) :
    EvalM Unit := do
  if kind == .vr then
    let fenv ← findFuncScope envId
    let st ← get
    let frame := st.envs.getD fenv { parent := none }
    match frame.bindings.find? fun (n, _) => n == name with
    | some (_, b) =>
        if b.isConst then
          throwJs "TypeError" s!"Assignment to constant variable '{name}'"
        writeCell b.cell val
    | none => bindInEnv fenv name val false
  else
    bindInEnv envId name val (kind == .cns)

private partial def lookupBinding (envId : Nat) (name : String) : EvalM (Option Binding) := do
  let st ← get
  let frame := st.envs.getD envId { parent := none }
  match frame.bindings.findRev? fun (n, _) => n == name with
  | some (_, b) => return some b
  | none =>
      match frame.parent with
      | some p => lookupBinding p name
      | none => return none

private def readIdent (envId : Nat) (name : String) : EvalM JsValue := do
  match ← lookupBinding envId name with
  | some b => readCell b.cell
  | none =>
      if forbiddenGlobals.contains name then
        throwJs "ReferenceError" s!"'{name}' is not available in the Code Mode sandbox"
      throwJs "ReferenceError" s!"{name} is not defined"

private def assignIdent (envId : Nat) (name : String) (val : JsValue) : EvalM Unit := do
  match ← lookupBinding envId name with
  | some b =>
      if b.isConst then
        throwJs "TypeError" s!"Assignment to constant variable '{name}'"
      writeCell b.cell val
  | none =>
      if forbiddenGlobals.contains name then
        throwJs "ReferenceError" s!"'{name}' is not available in the Code Mode sandbox"
      throwJs "ReferenceError" s!"{name} is not defined"

/-- Clone the bindings of a loop-header `let` frame into a fresh frame with new cells
so closures created in each iteration capture distinct values. -/
private def cloneEnvCells (envId : Nat) : EvalM Nat := do
  let st ← get
  let frame := st.envs.getD envId { parent := none }
  let newId ← allocEnv frame.parent frame.isFuncScope
  let mut newBindings : Array (String × Binding) := #[]
  for (name, b) in frame.bindings do
    let v ← readCell b.cell
    let cid ← allocCell v
    newBindings := newBindings.push (name, { cell := cid, isConst := b.isConst })
  modify fun s =>
    if newId < s.envs.size then
      { s with envs := s.envs.set! newId { frame with bindings := newBindings } }
    else s
  return newId

/-! ## Conversion between heap `JsValue` and pure JSON -/

/-- Deeply convert a `Lean.Json` into mutable heap-backed `JsValue`s. -/
private partial def jsonToHeapVal : Lean.Json → EvalM JsValue
  | .null => pure .null
  | .bool b => pure (.bool b)
  | .num n => pure (.num n.toFloat)
  | .str s => pure (.str s)
  | .arr elems => do
      let mut out := Array.mkEmpty elems.size
      for e in elems do
        out := out.push (← jsonToHeapVal e)
      allocArr out
  | .obj kvs => do
      let mut pairs : Array (String × JsValue) := #[]
      for (k, v) in kvs.toList do
        if !isForbiddenProp k then
          pairs := pairs.push (k, ← jsonToHeapVal v)
      allocObj pairs

/-- Materialize heap references into pure `JsValue` trees with cycle detection
and bounded depth/node counts. -/
private partial def materializeValue (st : JsState) (maxDepth maxNodes : Nat) (v : JsValue) :
    Except String JsValue :=
  (go maxDepth maxNodes [] [] v).map Prod.fst
where
  go (depth remaining : Nat) (seenObj seenArr : List Nat) (val : JsValue) :
      Except String (JsValue × Nat) :=
    match remaining with
    | 0 => .error "JSON conversion exceeded maxJsonNodes limit"
    | rem + 1 =>
        match val with
        | .undefined | .null | .bool _ | .num _ | .str _ | .fn _ | .nativeFn _ | .prom _ _ =>
            .ok (val, rem)
        | .err n m =>
            if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else if rem < 2 then .error "JSON conversion exceeded maxJsonNodes limit"
            else .ok (.err n m, rem - 2)
        | .arrRef id =>
            if seenArr.contains id then .error "Converting circular structure to JSON"
            else if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else do
              let elems := st.arrs.getD id #[]
              let mut acc : Array JsValue := #[]
              let mut r := rem
              for el in elems do
                let (m, r') ← go (depth - 1) r seenObj (id :: seenArr) el
                acc := acc.push m
                r := r'
              pure (.arr acc, r)
        | .objRef id =>
            if seenObj.contains id then .error "Converting circular structure to JSON"
            else if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else do
              let props := st.objs.getD id #[]
              let mut acc : Array (String × JsValue) := #[]
              let mut r := rem
              for (k, pv) in props do
                match pv with
                | .undefined | .fn _ | .nativeFn _ => pure ()
                | _ =>
                    let (m, r') ← go (depth - 1) r (id :: seenObj) seenArr pv
                    acc := acc.push (k, m)
                    r := r'
              pure (.obj acc, r)
        | .arr elems =>
            if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else do
              let mut acc : Array JsValue := #[]
              let mut r := rem
              for el in elems do
                let (m, r') ← go (depth - 1) r seenObj seenArr el
                acc := acc.push m
                r := r'
              pure (.arr acc, r)
        | .obj props =>
            if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else do
              let mut acc : Array (String × JsValue) := #[]
              let mut r := rem
              for (k, pv) in props do
                match pv with
                | .undefined | .fn _ | .nativeFn _ => pure ()
                | _ =>
                    let (m, r') ← go (depth - 1) r seenObj seenArr pv
                    acc := acc.push (k, m)
                    r := r'
              pure (.obj acc, r)
        | .mapRef _ | .map _ =>
            if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else .ok (.obj #[], rem)
        | .setRef _ | .set _ =>
            if depth == 0 then .error "JSON conversion exceeded maxJsonDepth limit"
            else .ok (.obj #[], rem)

private def valueToJson (v : JsValue) : EvalM Lean.Json := do
  let st ← get
  match materializeValue st st.limits.maxJsonDepth st.limits.maxJsonNodes v with
  | .error e => throwJs "TypeError" e
  | .ok pureVal =>
      match jsValueToJsonBounded st.limits.maxJsonDepth st.limits.maxJsonNodes pureVal with
      | .error e => throwJs "TypeError" e
      | .ok j => return j

/-! ## String / number / equality coercions -/

private def jsToNum (v : JsValue) : Float :=
  match v with
  | .undefined => jsNaN
  | .null => 0.0
  | .bool true => 1.0
  | .bool false => 0.0
  | .num n => n
  | .str s =>
      let t := s.trimAscii.toString
      if t.isEmpty then 0.0
      else if t == "Infinity" || t == "+Infinity" then jsInf
      else if t == "-Infinity" then jsNegInf
      else if t == "NaN" then jsNaN
      else JsLexer.parseNumber t
  | _ => jsNaN

private def parseFloatJs (s : String) : Float :=
  let t := s.trimAsciiStart.toString
  if t.isEmpty then jsNaN
  else if t.startsWith "Infinity" || t.startsWith "+Infinity" then jsInf
  else if t.startsWith "-Infinity" then jsNegInf
  else
    let arr := t.toList.toArray
    let n := arr.size
    let pfx := Id.run do
      let mut i := 0
      if i < n && (arr[i]! == '+' || arr[i]! == '-') then i := i + 1
      let mut sawDigit := false
      let mut sawDot := false
      while i < n && (JsLexer.isDigit arr[i]! || (!sawDot && arr[i]! == '.')) do
        if arr[i]! == '.' then sawDot := true else sawDigit := true
        i := i + 1
      if !sawDigit then return ""
      let mut endIdx := i
      if i < n && (arr[i]! == 'e' || arr[i]! == 'E') then
        let mut k := i + 1
        if k < n && (arr[k]! == '+' || arr[k]! == '-') then k := k + 1
        let mut expDigits := 0
        while k < n && JsLexer.isDigit arr[k]! do
          expDigits := expDigits + 1
          k := k + 1
        if expDigits > 0 then endIdx := k
      return String.ofList (arr.extract 0 endIdx).toList
    if pfx.isEmpty then jsNaN else JsLexer.parseNumber pfx

private def parseIntJs (s : String) (radixOpt : Option Nat) : Float :=
  let t := s.trimAsciiStart.toString
  if t.isEmpty then jsNaN
  else
    let arr := t.toList.toArray
    let n := arr.size
    let (neg, start) :=
      if arr[0]! == '-' then (true, 1)
      else if arr[0]! == '+' then (false, 1)
      else (false, 0)
    let (radix, idx) :=
      match radixOpt with
      | some 0 | none =>
          if start + 1 < n && arr[start]! == '0' &&
             (arr[start + 1]! == 'x' || arr[start + 1]! == 'X') then
            (16, start + 2)
          else (10, start)
      | some r =>
          if r == 16 && start + 1 < n && arr[start]! == '0' &&
             (arr[start + 1]! == 'x' || arr[start + 1]! == 'X') then
            (16, start + 2)
          else (r, start)
    if radix < 2 || radix > 36 then jsNaN
    else
      let val? := Id.run do
        let mut i := idx
        let mut acc : Nat := 0
        let mut count := 0
        while i < n do
          let c := arr[i]!
          let dv? : Option Nat :=
            if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
            else if 'a' ≤ c && c ≤ 'z' then some (c.toNat - 'a'.toNat + 10)
            else if 'A' ≤ c && c ≤ 'Z' then some (c.toNat - 'A'.toNat + 10)
            else none
          match dv? with
          | some dv =>
              if dv < radix then
                acc := acc * radix + dv
                count := count + 1
                i := i + 1
              else break
          | none => break
        return if count == 0 then none else some acc
      match val? with
      | none => jsNaN
      | some acc => if neg then -acc.toFloat else acc.toFloat

private partial def jsToStr (v : JsValue) : EvalM String := do
  match v with
  | .undefined => return "undefined"
  | .null => return "null"
  | .bool true => return "true"
  | .bool false => return "false"
  | .num n => return jsFloatToString n
  | .str s => return s
  | .err name msg => return if msg.isEmpty then name else s!"{name}: {msg}"
  | .fn _ | .nativeFn _ => return "[Function]"
  | .arrRef id =>
      let elems ← getArrElems id
      let mut parts : List String := []
      for e in elems do
        let s ← match e with | .null | .undefined => pure "" | _ => jsToStr e
        parts := parts ++ [s]
      return String.intercalate "," parts
  | .arr elems =>
      let mut parts : List String := []
      for e in elems do
        let s ← match e with | .null | .undefined => pure "" | _ => jsToStr e
        parts := parts ++ [s]
      return String.intercalate "," parts
  | .objRef _ | .obj _ => return "[object Object]"
  | .mapRef _ | .map _ => return "[object Map]"
  | .setRef _ | .set _ => return "[object Set]"
  | .prom _ _ => return "[object Promise]"

private def formatConsoleArg (v : JsValue) : EvalM String := do
  match v with
  | .str s => return s
  | .undefined => return "undefined"
  | .null => return "null"
  | .bool b => return if b then "true" else "false"
  | .num n => return jsFloatToString n
  | .err name msg => return if msg.isEmpty then name else s!"{name}: {msg}"
  | .fn _ | .nativeFn _ => return "[Function]"
  | .prom _ _ => return "[object Promise]"
  | .mapRef id =>
      let es ← getMapEntries id
      return s!"Map({es.size})"
  | .setRef id =>
      let is ← getSetItems id
      return s!"Set({is.size})"
  | _ =>
      let st ← get
      match materializeValue st st.limits.maxJsonDepth st.limits.maxJsonNodes v with
      | .error _ => return "[Circular]"
      | .ok pv =>
          match jsValueToJsonBounded st.limits.maxJsonDepth st.limits.maxJsonNodes pv with
          | .error _ => return "[Object]"
          | .ok j => return j.compress

private partial def jsLooseEq (a b : JsValue) : Bool :=
  if jsStrictEq a b then true
  else
    match a, b with
    | .null, .undefined | .undefined, .null => true
    | .num _, .str _ => jsStrictEq a (.num (jsToNum b))
    | .str _, .num _ => jsStrictEq (.num (jsToNum a)) b
    | .bool x, _ => jsLooseEq (.num (if x then 1.0 else 0.0)) b
    | _, .bool y => jsLooseEq a (.num (if y then 1.0 else 0.0))
    | _, _ => false

private def unwrapPromise (v : JsValue) : EvalM JsValue :=
  match v with
  | .prom true inner => return inner
  | .prom false err => throw (.throwVal err)
  | other => return other

private def normIdx (idx : Int) (len : Nat) : Nat :=
  if idx < 0 then
    let shifted : Int := Int.ofNat len + idx
    if shifted < 0 then 0 else shifted.toNat
  else min idx.toNat len

private def floatToIntDefault (v : JsValue) (default : Int) : Int :=
  match v with
  | .undefined => default
  | _ =>
      let f := jsToNum v
      if f.isNaN then default
      else if f.isInf then if f > 0.0 then Int.ofNat 1000000000 else -(Int.ofNat 1000000000)
      else (jsFloatTrunc f).toInt64.toInt

private def jsToSlice (s : String) (start endIdx : Nat) : String :=
  let chars := s.toList.toArray
  if start ≥ endIdx || start ≥ chars.size then ""
  else String.ofList (chars.extract start (min endIdx chars.size)).toList

private def findSubstrFrom (hay needle : String) (fromIdx : Nat) : Option Nat :=
  if needle.isEmpty then some (min fromIdx hay.length)
  else
    let h := hay.toList.toArray
    let nd := needle.toList.toArray
    if nd.size > h.size then none
    else Id.run do
      for i in [fromIdx:(h.size - nd.size + 1)] do
        let mut ok := true
        for j in [0:nd.size] do
          if h[i + j]! != nd[j]! then ok := false; break
        if ok then return some i
      return none

private def lastFindSubstr (hay needle : String) (fromOpt : Option Nat) : Option Nat :=
  if needle.isEmpty then
    some (match fromOpt with | none => hay.length | some k => min k hay.length)
  else
    let h := hay.toList.toArray
    let nd := needle.toList.toArray
    if nd.size > h.size then none
    else
      let maxStart :=
        match fromOpt with
        | none => h.size - nd.size
        | some k => min k (h.size - nd.size)
      Id.run do
        let mut best : Option Nat := none
        for i in [0:(maxStart + 1)] do
          let mut ok := true
          for j in [0:nd.size] do
            if h[i + j]! != nd[j]! then ok := false; break
          if ok then best := some i
        return best

private def replaceFirst (hay needle repl : String) : String :=
  match findSubstrFrom hay needle 0 with
  | none => hay
  | some idx =>
      jsToSlice hay 0 idx ++ repl ++ jsToSlice hay (idx + needle.length) hay.length

private def padString (s : String) (targetLen : Nat) (fill : String) (padStart : Bool) :
    EvalM String := do
  if s.length ≥ targetLen || fill.isEmpty then return s
  let st ← get
  if targetLen > st.limits.maxStringLen then
    throwFatal s!"String length limit ({st.limits.maxStringLen}) exceeded"
  let needed := targetLen - s.length
  let mut pad := ""
  while pad.length < needed do
    pad := pad ++ fill
  let exact := jsToSlice pad 0 needed
  return if padStart then exact ++ s else s ++ exact

private def checkInstanceOf (lhs rhs : JsValue) : Bool :=
  match rhs with
  | .nativeFn "global.Error" =>
      match lhs with | .err _ _ => true | _ => false
  | .nativeFn "global.TypeError" =>
      match lhs with | .err "TypeError" _ => true | _ => false
  | .nativeFn "global.RangeError" =>
      match lhs with | .err "RangeError" _ => true | _ => false
  | .nativeFn "global.Array" =>
      match lhs with | .arrRef _ | .arr _ => true | _ => false
  | .nativeFn "global.Map" =>
      match lhs with | .mapRef _ | .map _ => true | _ => false
  | .nativeFn "global.Set" =>
      match lhs with | .setRef _ | .set _ => true | _ => false
  | .nativeFn "global.Promise" =>
      match lhs with | .prom _ _ => true | _ => false
  | .nativeFn "global.Object" =>
      match lhs with
      | .objRef _ | .obj _ | .arrRef _ | .arr _ | .mapRef _ | .map _
      | .setRef _ | .set _ | .err _ _ | .prom _ _ => true
      | _ => false
  | _ => false

/-- Pretty-print a `Lean.Json` with a custom indent string. -/
private partial def stringifyIndent (j : Lean.Json) (indent : String) (depth : Nat := 0) : String :=
  if indent.isEmpty then j.compress
  else
    let curPad := String.join (List.replicate depth indent)
    let nextPad := String.join (List.replicate (depth + 1) indent)
    match j with
    | .null | .bool _ | .num _ | .str _ => j.compress
    | .arr elems =>
        if elems.isEmpty then "[]"
        else
          let items := elems.toList.map fun e => nextPad ++ stringifyIndent e indent (depth + 1)
          "[\n" ++ String.intercalate ",\n" items ++ "\n" ++ curPad ++ "]"
    | .obj kvs =>
        let entries := kvs.toList
        if entries.isEmpty then "{}"
        else
          let items := entries.map fun (k, v) =>
            nextPad ++ (Lean.Json.str k).compress ++ ": " ++ stringifyIndent v indent (depth + 1)
          "{\n" ++ String.intercalate ",\n" items ++ "\n" ++ curPad ++ "}"

/-! ## Iterable extraction -/

private def toIterableArray (v : JsValue) : EvalM (Array JsValue) := do
  match v with
  | .arrRef id => getArrElems id
  | .arr elems => return elems
  | .str s => return s.toList.toArray.map fun c => .str (String.singleton c)
  | .setRef id => getSetItems id
  | .set items => return items
  | .mapRef id =>
      let es ← getMapEntries id
      let mut out := Array.mkEmpty es.size
      for (k, val) in es do
        out := out.push (← allocArr #[k, val])
      return out
  | .map es =>
      let mut out := Array.mkEmpty es.size
      for (k, val) in es do
        out := out.push (← allocArr #[k, val])
      return out
  | .objRef id =>
      let props ← getObjProps id
      match objLookup props "length" with
      | some lv =>
          let len := (max 0 (floatToIntDefault lv 0)).toNat
          checkArrayLen len
          let mut out := Array.mkEmpty len
          for i in [0:len] do
            out := out.push ((objLookup props (toString i)).getD .undefined)
          return out
      | none => throwJs "TypeError" "Value is not iterable"
  | _ => throwJs "TypeError" "Value is not iterable"

/-! ## Evaluator core (mutual recursion) -/

mutual
  private partial def callValue (callee : JsValue) (args : Array JsValue) : EvalM JsValue := do
    tickFuel
    let st ← get
    if st.callDepth ≥ st.limits.maxCallDepth then
      throwFatal s!"Maximum call depth ({st.limits.maxCallDepth}) exceeded"
    modify fun s => { s with callDepth := s.callDepth + 1 }
    let res ←
      try
        match callee with
        | .fn id => invokeClosure id args
        | .nativeFn name => invokeNative name args
        | _ => throwJs "TypeError" s!"{← jsToStr callee} is not a function"
      catch e =>
        modify fun s => { s with callDepth := s.callDepth - 1 }
        throw e
    modify fun s => { s with callDepth := s.callDepth - 1 }
    return res

  private partial def invokeClosure (fnId : Nat) (args : Array JsValue) : EvalM JsValue := do
    let st ← get
    let clo := st.fns.getD fnId { fn := Inhabited.default, env := 0 }
    let f := clo.fn
    let callEnv ← allocEnv (some clo.env) true
    -- Named function expression binds its own name inside its body
    if let some nm := f.name then
      bindInEnv callEnv nm (.fn fnId) true
    -- Bind parameters with defaults and destructuring
    for i in [0:f.params.size] do
      let param := f.params[i]!
      let rawArg := args.getD i .undefined
      let val ←
        match rawArg, param.default with
        | .undefined, some defExpr => evalExpr callEnv defExpr
        | _, _ => pure rawArg
      bindPat callEnv .lts param.pat val
    if let some restPat := f.rest then
      let restElems := if args.size > f.params.size then args.extract f.params.size args.size else #[]
      let restArr ← allocArr restElems
      bindPat callEnv .lts restPat restArr
    -- Hoist var / function declarations
    hoistBody callEnv f.body
    -- Execute body
    let bodyRes : Except EvalSignal JsValue ←
      try
        let _ ← evalStmtList callEnv f.body
        pure (.ok .undefined)
      catch sig =>
        match sig with
        | .ret v => pure (.ok v)
        | other => pure (.error other)
    match bodyRes with
    | .ok v =>
        if f.isAsync then
          let inner ← unwrapPromise v
          return .prom true inner
        else return v
    | .error (.throwVal err) =>
        if f.isAsync then return .prom false err
        else throw (.throwVal err)
    | .error other => throw other

  private partial def hoistVars (funcEnv : Nat) (stmt : Stmt) : EvalM Unit := do
    match stmt with
    | .fnDecl fn =>
        if let some name := fn.name then
          let fnVal ← allocFn fn funcEnv
          bindInEnv funcEnv name fnVal false
    | .decl .vr decls =>
        for d in decls do
          hoistPatVars funcEnv d.pat
    | .block body =>
        for s in body do hoistVars funcEnv s
    | .ifS _ tb eb =>
        hoistVars funcEnv tb
        if let some e := eb then hoistVars funcEnv e
    | .whileS _ b | .doWhile b _ => hoistVars funcEnv b
    | .forS init _ _ b =>
        if let .decl .vr ds := init then
          for d in ds do hoistPatVars funcEnv d.pat
        hoistVars funcEnv b
    | .forOf (.decl .vr p) _ b | .forIn (.decl .vr p) _ b =>
        hoistPatVars funcEnv p
        hoistVars funcEnv b
    | .forOf _ _ b | .forIn _ _ b => hoistVars funcEnv b
    | .switchS _ cases =>
        for c in cases do
          let body := match c with | .case _ bs | .default bs => bs
          for s in body do hoistVars funcEnv s
    | .tryS b _ cb fb =>
        for s in b do hoistVars funcEnv s
        if let some cs := cb then for s in cs do hoistVars funcEnv s
        if let some fs := fb then for s in fs do hoistVars funcEnv s
    | _ => pure ()

  private partial def hoistPatVars (funcEnv : Nat) (p : Pat) : EvalM Unit := do
    match p with
    | .pident name =>
        let st ← get
        let frame := st.envs.getD funcEnv { parent := none }
        if !(frame.bindings.any fun (n, _) => n == name) then
          bindInEnv funcEnv name .undefined false
    | .pobj props rest =>
        for pp in props do hoistPatVars funcEnv pp.pat
        if let some r := rest then hoistPatVars funcEnv r
    | .parr elems rest =>
        for pe in elems do
          if let some ep := pe.pat then hoistPatVars funcEnv ep
        if let some r := rest then hoistPatVars funcEnv r

  private partial def hoistBody (funcEnv : Nat) (stmts : Array Stmt) : EvalM Unit := do
    for s in stmts do hoistVars funcEnv s

  private partial def bindPat (envId : Nat) (kind : DeclKind) (pat : Pat) (val : JsValue) :
      EvalM Unit := do
    match pat with
    | .pident name => bindDecl envId kind name val
    | .pobj props rest =>
        if jsIsNullish val then
          throwJs "TypeError" "Cannot destructure null or undefined"
        let mut usedKeys : Array String := #[]
        for pp in props do
          let key ←
            match pp.key with
            | .named s => pure s
            | .computed e => jsToStr (← evalExpr envId e)
          checkPropAllowed key
          usedKeys := usedKeys.push key
          let raw ← getProp val key
          let resolved ←
            match raw, pp.default with
            | .undefined, some defExpr => evalExpr envId defExpr
            | _, _ => pure raw
          bindPat envId kind pp.pat resolved
        if let some restPat := rest then
          let mut restProps : Array (String × JsValue) := #[]
          match val with
          | .objRef id =>
              let allProps ← getObjProps id
              for (k, v) in allProps do
                if !usedKeys.contains k && !isForbiddenProp k then
                  restProps := restProps.push (k, v)
          | .obj allProps =>
              for (k, v) in allProps do
                if !usedKeys.contains k && !isForbiddenProp k then
                  restProps := restProps.push (k, v)
          | _ => pure ()
          let restObj ← allocObj restProps
          bindPat envId kind restPat restObj
    | .parr elems rest =>
        let items ← toIterableArray val
        for i in [0:elems.size] do
          let pe := elems[i]!
          if let some p := pe.pat then
            let raw := items.getD i .undefined
            let resolved ←
              match raw, pe.default with
              | .undefined, some defExpr => evalExpr envId defExpr
              | _, _ => pure raw
            bindPat envId kind p resolved
        if let some restPat := rest then
          let restItems := if items.size > elems.size then items.extract elems.size items.size else #[]
          let restArr ← allocArr restItems
          bindPat envId kind restPat restArr

  private partial def assignPat (envId : Nat) (pat : Pat) (val : JsValue) : EvalM Unit := do
    match pat with
    | .pident name => assignIdent envId name val
    | _ => bindPat envId .lts pat val

  private partial def evalCallArgs (envId : Nat) (args : Array CallArg) : EvalM (Array JsValue) := do
    let mut out : Array JsValue := #[]
    for a in args do
      match a with
      | .arg e => out := out.push (← evalExpr envId e)
      | .spread e =>
          let iter ← evalExpr envId e
          let items ← toIterableArray iter
          checkArrayLen (out.size + items.size)
          out := out ++ items
    return out

  private partial def invokeHostCall (opName : String) (args : Array JsValue) : EvalM JsValue := do
    let st ← get
    if st.hostCallsUsed ≥ st.limits.maxHostCalls then
      throwFatal s!"Host call limit ({st.limits.maxHostCalls}) exceeded"
    modify fun s => { s with hostCallsUsed := s.hostCallsUsed + 1 }
    let argsJson ←
      match args.getD 0 .undefined with
      | .undefined => pure (Lean.Json.mkObj [])
      | v => valueToJson v
    let res ← (st.handler (.callOp opName argsJson) : IO (Except String Lean.Json))
    match res with
    | .ok j => jsonToHeapVal j
    | .error msg => throwJs "ToolError" msg

  private partial def invokeNative (name : String) (args : Array JsValue) : EvalM JsValue := do
    -- Dispatch `codemode.*`
    if name.startsWith "codemode." then
      let method := (name.drop "codemode.".length).toString
      let st ← get
      match method with
      | "search" =>
          let q ←
            match args.getD 0 .undefined with
            | .undefined | .null => pure none
            | v => some <$> jsToStr v
          let res ← (st.handler (.searchOps q) : IO (Except String Lean.Json))
          match res with
          | .ok j => jsonToHeapVal j
          | .error msg => throwJs "ToolError" msg
      | "describe" =>
          let opName ←
            match args.getD 0 .undefined with
            | .undefined => throwJs "TypeError" "codemode.describe requires an operation name"
            | v => jsToStr v
          let res ← (st.handler (.describeOp opName) : IO (Except String Lean.Json))
          match res with
          | .ok j => jsonToHeapVal j
          | .error msg => throwJs "ToolError" msg
      | "emitImage" =>
          let refJson ←
            match args.getD 0 .undefined with
            | .undefined => throwJs "TypeError" "codemode.emitImage requires an image ref"
            | v => valueToJson v
          let res ← (st.handler (.emitImage refJson) : IO (Except String Lean.Json))
          match res with
          | .ok j => jsonToHeapVal j
          | .error msg => throwJs "ToolError" msg
      | opName => invokeHostCall opName args
    -- Dispatch `console.*`
    else if name.startsWith "console." then
      let level := (name.drop "console.".length).toString
      let mut parts : List String := []
      for a in args do
        parts := parts ++ [← formatConsoleArg a]
      let text := String.intercalate " " parts
      let st ← get
      if st.consoleLines.size < st.limits.maxConsoleLines then
        let line := if level == "log" then text else s!"[{level}] {text}"
        modify fun s => { s with consoleLines := s.consoleLines.push line }
      let _ ← (st.handler (.log level text) : IO (Except String Lean.Json))
      return .undefined
    -- Dispatch `Array.*` statics
    else if name == "Array.isArray" then
      return .bool (match args.getD 0 .undefined with | .arrRef _ | .arr _ => true | _ => false)
    else if name == "Array.from" then
      let items ← toIterableArray (args.getD 0 .undefined)
      match args.getD 1 .undefined with
      | .undefined => allocArr items
      | mapFn =>
          let mut out := Array.mkEmpty items.size
          for i in [0:items.size] do
            out := out.push (← callValue mapFn #[items[i]!, .num i.toFloat])
          allocArr out
    -- Dispatch `Object.*` statics
    else if name == "Object.keys" then
      let v := args.getD 0 .undefined
      let ks ←
        match v with
        | .objRef id => pure ((← getObjProps id).map Prod.fst)
        | .obj ps => pure (ps.map Prod.fst)
        | .arrRef id =>
            let len := (← getArrElems id).size
            pure ((List.range len).toArray.map toString)
        | .arr es => pure ((List.range es.size).toArray.map toString)
        | _ => pure #[]
      allocArr (ks.map .str)
    else if name == "Object.values" then
      let v := args.getD 0 .undefined
      let vs ←
        match v with
        | .objRef id => pure ((← getObjProps id).map Prod.snd)
        | .obj ps => pure (ps.map Prod.snd)
        | .arrRef id => getArrElems id
        | .arr es => pure es
        | _ => pure #[]
      allocArr vs
    else if name == "Object.entries" then
      let v := args.getD 0 .undefined
      let mut out : Array JsValue := #[]
      match v with
      | .objRef id =>
          for (k, pv) in (← getObjProps id) do
            out := out.push (← allocArr #[.str k, pv])
      | .obj ps =>
          for (k, pv) in ps do
            out := out.push (← allocArr #[.str k, pv])
      | .arrRef id =>
          let es ← getArrElems id
          for i in [0:es.size] do
            out := out.push (← allocArr #[.str (toString i), es[i]!])
      | _ => pure ()
      allocArr out
    else if name == "Object.fromEntries" then
      let items ← toIterableArray (args.getD 0 .undefined)
      let mut props : Array (String × JsValue) := #[]
      for item in items do
        let pair ← toIterableArray item
        let k ← jsToStr (pair.getD 0 .undefined)
        checkPropAllowed k
        let pv := pair.getD 1 .undefined
        props := objUpsert props k pv
        checkObjKeys props.size
      allocObj props
    else if name == "Object.assign" then
      let target := args.getD 0 .undefined
      match target with
      | .objRef tid =>
          let mut props ← getObjProps tid
          for i in [1:args.size] do
            match args[i]! with
            | .objRef sid =>
                for (k, pv) in (← getObjProps sid) do
                  checkPropAllowed k
                  props := objUpsert props k pv
            | .obj ps =>
                for (k, pv) in ps do
                  checkPropAllowed k
                  props := objUpsert props k pv
            | _ => pure ()
          setObjProps tid props
          return target
      | _ => throwJs "TypeError" "Object.assign target must be an object"
    else if name == "Object.hasOwn" then
      let obj := args.getD 0 .undefined
      let k ← jsToStr (args.getD 1 .undefined)
      checkPropAllowed k
      match obj with
      | .objRef id => return .bool (objHasKey (← getObjProps id) k)
      | .obj ps => return .bool (objHasKey ps k)
      | .arrRef id =>
          let len := (← getArrElems id).size
          match k.toNat? with
          | some i => return .bool (i < len)
          | none => return .bool (k == "length")
      | _ => return .bool false
    -- Dispatch `JSON.*`
    else if name == "JSON.parse" then
      let s ← jsToStr (args.getD 0 .undefined)
      match Lean.Json.parse s with
      | .ok j => jsonToHeapVal j
      | .error e => throwJs "SyntaxError" s!"JSON.parse failed: {e}"
    else if name == "JSON.stringify" then
      let val := args.getD 0 .undefined
      match val with
      | .undefined | .fn _ | .nativeFn _ => return .undefined
      | _ =>
          let j ← valueToJson val
          let indent ←
            match args.getD 2 .undefined with
            | .undefined | .null => pure ""
            | .num n =>
                let count := min 10 (max 0 (jsFloatTrunc n).toInt64.toInt.toNat)
                pure (String.join (List.replicate count " "))
            | .str s => pure (jsToSlice s 0 10)
            | _ => pure ""
          let out := stringifyIndent j indent
          .str <$> checkStringLen out
    -- Dispatch `Math.*`
    else if name == "Math.abs" then return .num (jsToNum (args.getD 0 .undefined)).abs
    else if name == "Math.ceil" then return .num (jsToNum (args.getD 0 .undefined)).ceil
    else if name == "Math.floor" then return .num (jsToNum (args.getD 0 .undefined)).floor
    else if name == "Math.round" then
      let x := jsToNum (args.getD 0 .undefined)
      if x.isNaN || x.isInf then return .num x
      else return .num (x + 0.5).floor
    else if name == "Math.trunc" then return .num (jsFloatTrunc (jsToNum (args.getD 0 .undefined)))
    else if name == "Math.sqrt" then return .num (jsToNum (args.getD 0 .undefined)).sqrt
    else if name == "Math.pow" then
      return .num (Float.pow (jsToNum (args.getD 0 .undefined)) (jsToNum (args.getD 1 .undefined)))
    else if name == "Math.sign" then
      let x := jsToNum (args.getD 0 .undefined)
      if x.isNaN || x == 0.0 then return .num x
      else return .num (if x > 0.0 then 1.0 else -1.0)
    else if name == "Math.min" then
      if args.isEmpty then return .num jsInf
      let mut m := jsToNum args[0]!
      for i in [1:args.size] do
        let x := jsToNum args[i]!
        if x.isNaN then return .num jsNaN
        if x < m then m := x
      return .num m
    else if name == "Math.max" then
      if args.isEmpty then return .num jsNegInf
      let mut m := jsToNum args[0]!
      for i in [1:args.size] do
        let x := jsToNum args[i]!
        if x.isNaN then return .num jsNaN
        if x > m then m := x
      return .num m
    -- Dispatch `Promise.*`
    else if name == "Promise.resolve" then
      let v := args.getD 0 .undefined
      match v with
      | .prom _ _ => return v
      | _ => return .prom true v
    else if name == "Promise.reject" then
      return .prom false (args.getD 0 .undefined)
    else if name == "Promise.all" then
      let items ← toIterableArray (args.getD 0 .undefined)
      let mut out := Array.mkEmpty items.size
      for it in items do
        match it with
        | .prom false err => return .prom false err
        | .prom true v => out := out.push v
        | v => out := out.push v
      return .prom true (← allocArr out)
    else if name == "Promise.allSettled" then
      let items ← toIterableArray (args.getD 0 .undefined)
      let mut out := Array.mkEmpty items.size
      for it in items do
        match it with
        | .prom false err =>
            out := out.push (← allocObj #[("status", .str "rejected"), ("reason", err)])
        | .prom true v =>
            out := out.push (← allocObj #[("status", .str "fulfilled"), ("value", v)])
        | v =>
            out := out.push (← allocObj #[("status", .str "fulfilled"), ("value", v)])
      return .prom true (← allocArr out)
    -- Dispatch globals / conversions / constructors
    else if name == "global.Number" then return .num (if args.isEmpty then 0.0 else jsToNum args[0]!)
    else if name == "Number.isFinite" then
      return .bool (match args.getD 0 .undefined with | .num n => n.isFinite | _ => false)
    else if name == "Number.isInteger" then
      return .bool (match args.getD 0 .undefined with
        | .num n => n.isFinite && n == n.floor
        | _ => false)
    else if name == "Number.isNaN" then
      return .bool (match args.getD 0 .undefined with | .num n => n.isNaN | _ => false)
    else if name == "global.String" then
      if args.isEmpty then return .str "" else .str <$> jsToStr args[0]!
    else if name == "global.Boolean" then
      return .bool (jsIsTruthy (args.getD 0 .undefined))
    else if name == "global.parseInt" || name == "Number.parseInt" then
      let s ← jsToStr (args.getD 0 .undefined)
      let radixOpt :=
        match args.getD 1 .undefined with
        | .undefined => none
        | v => some (max 0 (floatToIntDefault v 0)).toNat
      return .num (parseIntJs s radixOpt)
    else if name == "global.parseFloat" || name == "Number.parseFloat" then
      return .num (parseFloatJs (← jsToStr (args.getD 0 .undefined)))
    else if name == "global.isNaN" then
      return .bool (jsToNum (args.getD 0 .undefined)).isNaN
    else if name == "global.isFinite" then
      return .bool (jsToNum (args.getD 0 .undefined)).isFinite
    else if name == "global.Error" then
      let msg ← match args.getD 0 .undefined with | .undefined => pure "" | v => jsToStr v
      return .err "Error" msg
    else if name == "global.TypeError" then
      let msg ← match args.getD 0 .undefined with | .undefined => pure "" | v => jsToStr v
      return .err "TypeError" msg
    else if name == "global.RangeError" then
      let msg ← match args.getD 0 .undefined with | .undefined => pure "" | v => jsToStr v
      return .err "RangeError" msg
    else if name == "global.Map" then
      match args.getD 0 .undefined with
      | .undefined | .null => allocMap #[]
      | init =>
          let items ← toIterableArray init
          let mut entries : Array (JsValue × JsValue) := #[]
          for item in items do
            let pair ← toIterableArray item
            let k := pair.getD 0 .undefined
            let v := pair.getD 1 .undefined
            match entries.findIdx? fun (ek, _) => jsSameValueZero ek k with
            | some idx => entries := entries.set! idx (k, v)
            | none => entries := entries.push (k, v)
          allocMap entries
    else if name == "global.Set" then
      match args.getD 0 .undefined with
      | .undefined | .null => allocSet #[]
      | init =>
          let items ← toIterableArray init
          let mut out : Array JsValue := #[]
          for item in items do
            if !(out.any fun e => jsSameValueZero e item) then
              out := out.push item
          allocSet out
    -- Dispatch extracted bound methods (`const push = arr.push; push(1)`)
    else if name.startsWith "__m__:" then
      let parts := name.splitOn ":"
      match parts with
      | ["__m__", "arr", idStr, method] =>
          match idStr.toNat? with
          | some id => invokeArrayMethod id method args
          | none => throwJs "TypeError" s!"Invalid array method binding: {name}"
      | ["__m__", "map", idStr, method] =>
          match idStr.toNat? with
          | some id => invokeMapMethod id method args
          | none => throwJs "TypeError" s!"Invalid map method binding: {name}"
      | ["__m__", "set", idStr, method] =>
          match idStr.toNat? with
          | some id => invokeSetMethod id method args
          | none => throwJs "TypeError" s!"Invalid set method binding: {name}"
      | _ => throwJs "TypeError" s!"Cannot invoke detached method '{name}'"
    else
      throwJs "TypeError" s!"Unknown native function: {name}"

  private partial def invokeBoundMethod (target : JsValue) (method : String) (args : Array JsValue) :
      EvalM JsValue := do
    match target with
    | .arrRef id => invokeArrayMethod id method args
    | .str s => invokeStringMethod s method args
    | .mapRef id => invokeMapMethod id method args
    | .setRef id => invokeSetMethod id method args
    | .prom resolved val => invokePromiseMethod resolved val method args
    | _ => throwJs "TypeError" s!"'{method}' is not a function"

  private partial def invokePromiseMethod (resolved : Bool) (val : JsValue) (method : String)
      (args : Array JsValue) : EvalM JsValue := do
    match method with
    | "then" =>
        let onFulfilled := args.getD 0 .undefined
        let onRejected := args.getD 1 .undefined
        if resolved then
          match onFulfilled with
          | .fn _ | .nativeFn _ =>
              try
                let r ← callValue onFulfilled #[val]
                match r with
                | .prom _ _ => return r
                | _ => return .prom true r
              catch
                | .throwVal e => return .prom false e
                | sig => throw sig
          | _ => return .prom true val
        else
          match onRejected with
          | .fn _ | .nativeFn _ =>
              try
                let r ← callValue onRejected #[val]
                match r with
                | .prom _ _ => return r
                | _ => return .prom true r
              catch
                | .throwVal e => return .prom false e
                | sig => throw sig
          | _ => return .prom false val
    | "catch" =>
        let onRejected := args.getD 0 .undefined
        if resolved then return .prom true val
        else
          match onRejected with
          | .fn _ | .nativeFn _ =>
              try
                let r ← callValue onRejected #[val]
                match r with
                | .prom _ _ => return r
                | _ => return .prom true r
              catch
                | .throwVal e => return .prom false e
                | sig => throw sig
          | _ => return .prom false val
    | "finally" =>
        let onFinally := args.getD 0 .undefined
        match onFinally with
        | .fn _ | .nativeFn _ =>
            try
              let _ ← callValue onFinally #[]
              return .prom resolved val
            catch
              | .throwVal e => return .prom false e
              | sig => throw sig
        | _ => return .prom resolved val
    | _ => throwJs "TypeError" s!"promise.{method} is not a function"

  private partial def invokeArrayMethod (arrId : Nat) (method : String) (args : Array JsValue) :
      EvalM JsValue := do
    let elems ← getArrElems arrId
    match method with
    | "at" =>
        let idx := floatToIntDefault (args.getD 0 .undefined) 0
        let pos := if idx < 0 then Int.ofNat elems.size + idx else idx
        if pos < 0 || pos ≥ Int.ofNat elems.size then return .undefined
        return elems.getD pos.toNat .undefined
    | "push" =>
        let next := elems ++ args
        setArrElems arrId next
        return .num next.size.toFloat
    | "pop" =>
        if elems.isEmpty then return .undefined
        let last := elems.back!
        setArrElems arrId elems.pop
        return last
    | "shift" =>
        if elems.isEmpty then return .undefined
        let first := elems[0]!
        setArrElems arrId (elems.extract 1 elems.size)
        return first
    | "unshift" =>
        let next := args ++ elems
        setArrElems arrId next
        return .num next.size.toFloat
    | "slice" =>
        let start := normIdx (floatToIntDefault (args.getD 0 .undefined) 0) elems.size
        let stop := normIdx (floatToIntDefault (args.getD 1 .undefined) (Int.ofNat elems.size)) elems.size
        let out := if start ≥ stop then #[] else elems.extract start stop
        allocArr out
    | "splice" =>
        let start := normIdx (floatToIntDefault (args.getD 0 .undefined) 0) elems.size
        let delCount :=
          match args[1]? with
          | none => elems.size - start
          | some v => (max 0 (floatToIntDefault v 0)).toNat
        let actualDel := min delCount (elems.size - start)
        let removed := elems.extract start (start + actualDel)
        let inserted := if args.size > 2 then args.extract 2 args.size else #[]
        let next := elems.extract 0 start ++ inserted ++ elems.extract (start + actualDel) elems.size
        setArrElems arrId next
        allocArr removed
    | "concat" =>
        let mut out := elems
        for a in args do
          match a with
          | .arrRef oid => out := out ++ (← getArrElems oid)
          | .arr es => out := out ++ es
          | v => out := out.push v
          checkArrayLen out.size
        allocArr out
    | "join" =>
        let sep ←
          match args.getD 0 .undefined with
          | .undefined => pure ","
          | v => jsToStr v
        let mut parts : List String := []
        for e in elems do
          let s ← match e with | .null | .undefined => pure "" | _ => jsToStr e
          parts := parts ++ [s]
        .str <$> checkStringLen (String.intercalate sep parts)
    | "includes" =>
        let needle := args.getD 0 .undefined
        let fromIdx := normIdx (floatToIntDefault (args.getD 1 .undefined) 0) elems.size
        for i in [fromIdx:elems.size] do
          if jsSameValueZero elems[i]! needle then return .bool true
        return .bool false
    | "indexOf" =>
        let needle := args.getD 0 .undefined
        let fromIdx := normIdx (floatToIntDefault (args.getD 1 .undefined) 0) elems.size
        for i in [fromIdx:elems.size] do
          if jsStrictEq elems[i]! needle then return .num i.toFloat
        return .num (-1.0)
    | "lastIndexOf" =>
        let needle := args.getD 0 .undefined
        let start : Int :=
          match args.getD 1 .undefined with
          | .undefined => Int.ofNat elems.size - 1
          | v =>
              let i := floatToIntDefault v 0
              if i < 0 then Int.ofNat elems.size + i else min i (Int.ofNat elems.size - 1)
        if start < (0 : Int) then return .num (-1.0)
        let mut found : Int := -1
        for i in [0:(start.toNat + 1)] do
          if jsStrictEq elems[i]! needle then found := Int.ofNat i
        return .num found.toInt64.toFloat
    | "map" =>
        let cb := args.getD 0 .undefined
        let mut out := Array.mkEmpty elems.size
        for i in [0:elems.size] do
          out := out.push (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId])
        allocArr out
    | "filter" =>
        let cb := args.getD 0 .undefined
        let mut out : Array JsValue := #[]
        for i in [0:elems.size] do
          if jsIsTruthy (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId]) then
            out := out.push elems[i]!
        allocArr out
    | "find" =>
        let cb := args.getD 0 .undefined
        for i in [0:elems.size] do
          if jsIsTruthy (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId]) then
            return elems[i]!
        return .undefined
    | "findIndex" =>
        let cb := args.getD 0 .undefined
        for i in [0:elems.size] do
          if jsIsTruthy (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId]) then
            return .num i.toFloat
        return .num (-1.0)
    | "some" =>
        let cb := args.getD 0 .undefined
        for i in [0:elems.size] do
          if jsIsTruthy (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId]) then
            return .bool true
        return .bool false
    | "every" =>
        let cb := args.getD 0 .undefined
        for i in [0:elems.size] do
          if !(jsIsTruthy (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId])) then
            return .bool false
        return .bool true
    | "forEach" =>
        let cb := args.getD 0 .undefined
        for i in [0:elems.size] do
          let _ ← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId]
        return .undefined
    | "reduce" =>
        let cb := args.getD 0 .undefined
        if elems.isEmpty && args.size < 2 then
          throwJs "TypeError" "Reduce of empty array with no initial value"
        let (startIdx, initAcc) :=
          if args.size ≥ 2 then (0, args[1]!) else (1, elems[0]!)
        let mut acc := initAcc
        for i in [startIdx:elems.size] do
          acc ← callValue cb #[acc, elems[i]!, .num i.toFloat, .arrRef arrId]
        return acc
    | "reduceRight" =>
        let cb := args.getD 0 .undefined
        if elems.isEmpty && args.size < 2 then
          throwJs "TypeError" "Reduce of empty array with no initial value"
        let (count, initAcc) :=
          if args.size ≥ 2 then (elems.size, args[1]!) else (elems.size - 1, elems.back!)
        let mut acc := initAcc
        for step in [0:count] do
          let idx := count - 1 - step
          acc ← callValue cb #[acc, elems[idx]!, .num idx.toFloat, .arrRef arrId]
        return acc
    | "flat" =>
        let depth := (max 0 (floatToIntDefault (args.getD 0 .undefined) 1)).toNat
        let out ← flattenArr elems depth
        allocArr out
    | "flatMap" =>
        let cb := args.getD 0 .undefined
        let mut mapped := Array.mkEmpty elems.size
        for i in [0:elems.size] do
          mapped := mapped.push (← callValue cb #[elems[i]!, .num i.toFloat, .arrRef arrId])
        let out ← flattenArr mapped 1
        allocArr out
    | "reverse" =>
        let rev := elems.reverse
        setArrElems arrId rev
        return .arrRef arrId
    | "sort" =>
        let cmp? :=
          match args.getD 0 .undefined with
          | .undefined => none
          | fn => some fn
        let sorted ← mergeSortJs elems cmp?
        setArrElems arrId sorted
        return .arrRef arrId
    | _ => throwJs "TypeError" s!"array.{method} is not a function"

  private partial def flattenArr (elems : Array JsValue) (depth : Nat) : EvalM (Array JsValue) := do
    if depth == 0 then return elems
    let mut out : Array JsValue := #[]
    for e in elems do
      match e with
      | .arrRef oid =>
          let inner ← getArrElems oid
          let flat ← flattenArr inner (depth - 1)
          checkArrayLen (out.size + flat.size)
          out := out ++ flat
      | .arr inner =>
          let flat ← flattenArr inner (depth - 1)
          checkArrayLen (out.size + flat.size)
          out := out ++ flat
      | other =>
          out := out.push other
          checkArrayLen out.size
    return out

  private partial def mergeSortJs (arr : Array JsValue) (cmp? : Option JsValue) :
      EvalM (Array JsValue) := do
    if arr.size ≤ 1 then return arr
    let mid := arr.size / 2
    let left ← mergeSortJs (arr.extract 0 mid) cmp?
    let right ← mergeSortJs (arr.extract mid arr.size) cmp?
    let mut i := 0
    let mut j := 0
    let mut out := Array.mkEmpty arr.size
    while i < left.size && j < right.size do
      let a := left[i]!
      let b := right[j]!
      let takeLeft ←
        match a, b with
        | .undefined, .undefined => pure true
        | .undefined, _ => pure false
        | _, .undefined => pure true
        | _, _ =>
            match cmp? with
            | some fn =>
                let c := jsToNum (← callValue fn #[a, b])
                pure (c.isNaN || c ≤ 0.0)
            | none =>
                let sa ← jsToStr a
                let sb ← jsToStr b
                pure (sa ≤ sb)
      if takeLeft then out := out.push a; i := i + 1
      else out := out.push b; j := j + 1
    while i < left.size do out := out.push left[i]!; i := i + 1
    while j < right.size do out := out.push right[j]!; j := j + 1
    return out

  private partial def invokeStringMethod (s : String) (method : String) (args : Array JsValue) :
      EvalM JsValue := do
    let len := s.length
    match method with
    | "at" =>
        let idx := floatToIntDefault (args.getD 0 .undefined) 0
        let pos := if idx < 0 then Int.ofNat len + idx else idx
        if pos < 0 || pos ≥ Int.ofNat len then return .undefined
        return .str (jsToSlice s pos.toNat (pos.toNat + 1))
    | "charAt" =>
        let idx := floatToIntDefault (args.getD 0 .undefined) 0
        if idx < 0 || idx ≥ Int.ofNat len then return .str ""
        return .str (jsToSlice s idx.toNat (idx.toNat + 1))
    | "includes" =>
        let needle ← jsToStr (args.getD 0 .undefined)
        let fromIdx := normIdx (floatToIntDefault (args.getD 1 .undefined) 0) len
        return .bool (findSubstrFrom s needle fromIdx).isSome
    | "startsWith" =>
        let pfx ← jsToStr (args.getD 0 .undefined)
        let pos := normIdx (floatToIntDefault (args.getD 1 .undefined) 0) len
        return .bool ((jsToSlice s pos len).startsWith pfx)
    | "endsWith" =>
        let sfx ← jsToStr (args.getD 0 .undefined)
        let endPos := normIdx (floatToIntDefault (args.getD 1 .undefined) (Int.ofNat len)) len
        return .bool ((jsToSlice s 0 endPos).endsWith sfx)
    | "indexOf" =>
        let needle ← jsToStr (args.getD 0 .undefined)
        let fromIdx := normIdx (floatToIntDefault (args.getD 1 .undefined) 0) len
        return .num (match findSubstrFrom s needle fromIdx with
          | some i => i.toFloat | none => -1.0)
    | "lastIndexOf" =>
        let needle ← jsToStr (args.getD 0 .undefined)
        let fromOpt :=
          match args.getD 1 .undefined with
          | .undefined => none
          | v => some (max 0 (floatToIntDefault v 0)).toNat
        return .num (match lastFindSubstr s needle fromOpt with
          | some i => i.toFloat | none => -1.0)
    | "slice" =>
        let start := normIdx (floatToIntDefault (args.getD 0 .undefined) 0) len
        let stop := normIdx (floatToIntDefault (args.getD 1 .undefined) (Int.ofNat len)) len
        return .str (jsToSlice s start stop)
    | "substring" =>
        let a := normIdx (max 0 (floatToIntDefault (args.getD 0 .undefined) 0)) len
        let b := normIdx (max 0 (floatToIntDefault (args.getD 1 .undefined) (Int.ofNat len))) len
        return .str (jsToSlice s (min a b) (max a b))
    | "split" =>
        match args.getD 0 .undefined with
        | .undefined => allocArr #[.str s]
        | sepVal =>
            let sep ← jsToStr sepVal
            let limitOpt :=
              match args.getD 1 .undefined with
              | .undefined => none
              | v => some (max 0 (floatToIntDefault v 0)).toNat
            let parts : List String :=
              if sep.isEmpty then s.toList.map String.singleton
              else s.splitOn sep
            let limited := match limitOpt with | none => parts | some k => parts.take k
            allocArr (limited.toArray.map .str)
    | "trim" => return .str s.trimAscii.toString
    | "trimStart" => return .str s.trimAsciiStart.toString
    | "trimEnd" => return .str s.trimAsciiEnd.toString
    | "toLowerCase" => return .str s.toLower
    | "toUpperCase" => return .str s.toUpper
    | "replace" =>
        let needle ← jsToStr (args.getD 0 .undefined)
        let repl ← jsToStr (args.getD 1 .undefined)
        .str <$> checkStringLen (replaceFirst s needle repl)
    | "replaceAll" =>
        let needle ← jsToStr (args.getD 0 .undefined)
        let repl ← jsToStr (args.getD 1 .undefined)
        if needle.isEmpty then
          let joined := repl ++ String.intercalate repl (s.toList.map String.singleton) ++ repl
          .str <$> checkStringLen joined
        else
          .str <$> checkStringLen (s.replace needle repl)
    | "padStart" =>
        let targetLen := (max 0 (floatToIntDefault (args.getD 0 .undefined) 0)).toNat
        let fill ← match args.getD 1 .undefined with | .undefined => pure " " | v => jsToStr v
        .str <$> padString s targetLen fill true
    | "padEnd" =>
        let targetLen := (max 0 (floatToIntDefault (args.getD 0 .undefined) 0)).toNat
        let fill ← match args.getD 1 .undefined with | .undefined => pure " " | v => jsToStr v
        .str <$> padString s targetLen fill false
    | "repeat" =>
        let count := floatToIntDefault (args.getD 0 .undefined) 0
        if count < 0 then throwJs "RangeError" "Invalid count value for String.repeat"
        let n := count.toNat
        let st ← get
        if len * n > st.limits.maxStringLen then
          throwFatal s!"String length limit ({st.limits.maxStringLen}) exceeded"
        return .str (String.join (List.replicate n s))
    | "concat" =>
        let mut out := s
        for a in args do
          out := out ++ (← jsToStr a)
          let _ ← checkStringLen out
        return .str out
    | _ => throwJs "TypeError" s!"string.{method} is not a function"

  private partial def invokeMapMethod (mapId : Nat) (method : String) (args : Array JsValue) :
      EvalM JsValue := do
    let entries ← getMapEntries mapId
    match method with
    | "get" =>
        let k := args.getD 0 .undefined
        match entries.find? fun (ek, _) => jsSameValueZero ek k with
        | some (_, v) => return v
        | none => return .undefined
    | "has" =>
        let k := args.getD 0 .undefined
        return .bool (entries.any fun (ek, _) => jsSameValueZero ek k)
    | "set" =>
        let k := args.getD 0 .undefined
        let v := args.getD 1 .undefined
        let next :=
          match entries.findIdx? fun (ek, _) => jsSameValueZero ek k with
          | some idx => entries.set! idx (k, v)
          | none => entries.push (k, v)
        setMapEntries mapId next
        return .mapRef mapId
    | "delete" =>
        let k := args.getD 0 .undefined
        let next := entries.filter fun (ek, _) => !jsSameValueZero ek k
        let deleted := next.size < entries.size
        if deleted then setMapEntries mapId next
        return .bool deleted
    | "clear" =>
        setMapEntries mapId #[]
        return .undefined
    | "keys" => allocArr (entries.map Prod.fst)
    | "values" => allocArr (entries.map Prod.snd)
    | "entries" =>
        let mut out := Array.mkEmpty entries.size
        for (k, v) in entries do out := out.push (← allocArr #[k, v])
        allocArr out
    | "forEach" =>
        let cb := args.getD 0 .undefined
        for (k, v) in entries do
          let _ ← callValue cb #[v, k, .mapRef mapId]
        return .undefined
    | _ => throwJs "TypeError" s!"map.{method} is not a function"

  private partial def invokeSetMethod (setId : Nat) (method : String) (args : Array JsValue) :
      EvalM JsValue := do
    let items ← getSetItems setId
    match method with
    | "add" =>
        let v := args.getD 0 .undefined
        if !(items.any fun e => jsSameValueZero e v) then
          setSetItems setId (items.push v)
        return .setRef setId
    | "has" =>
        let v := args.getD 0 .undefined
        return .bool (items.any fun e => jsSameValueZero e v)
    | "delete" =>
        let v := args.getD 0 .undefined
        let next := items.filter fun e => !jsSameValueZero e v
        let deleted := next.size < items.size
        if deleted then setSetItems setId next
        return .bool deleted
    | "clear" =>
        setSetItems setId #[]
        return .undefined
    | "keys" | "values" => allocArr items
    | "entries" =>
        let mut out := Array.mkEmpty items.size
        for v in items do out := out.push (← allocArr #[v, v])
        allocArr out
    | "forEach" =>
        let cb := args.getD 0 .undefined
        for v in items do
          let _ ← callValue cb #[v, v, .setRef setId]
        return .undefined
    | _ => throwJs "TypeError" s!"set.{method} is not a function"

  -- Property get/set

  private partial def getProp (obj : JsValue) (prop : String) : EvalM JsValue := do
    checkPropAllowed prop
    match obj with
    | .undefined | .null =>
        throwJs "TypeError" s!"Cannot read properties of {if jsIsNullish obj then match obj with | .null => "null" | _ => "undefined" else "value"} (reading '{prop}')"
    | .objRef id =>
        return (objLookup (← getObjProps id) prop).getD .undefined
    | .obj props =>
        return (objLookup props prop).getD .undefined
    | .arrRef id =>
        let elems ← getArrElems id
        if prop == "length" then return .num elems.size.toFloat
        if let some i := prop.toNat? then
          return elems.getD i .undefined
        return .nativeFn s!"__m__:arr:{id}:{prop}"
    | .str s =>
        if prop == "length" then return .num s.length.toFloat
        if let some i := prop.toNat? then
          return if i < s.length then .str (jsToSlice s i (i + 1)) else .undefined
        return .nativeFn s!"__m__:str:{prop}"
    | .mapRef id =>
        if prop == "size" then return .num (← getMapEntries id).size.toFloat
        return .nativeFn s!"__m__:map:{id}:{prop}"
    | .setRef id =>
        if prop == "size" then return .num (← getSetItems id).size.toFloat
        return .nativeFn s!"__m__:set:{id}:{prop}"
    | .err name msg =>
        match prop with
        | "name" => return .str name
        | "message" => return .str msg
        | _ => return .undefined
    | .prom _ _ =>
        if prop == "then" || prop == "catch" || prop == "finally" then
          return .nativeFn s!"__m__:prom:{prop}"
        return .undefined
    | .nativeFn "__ns__:codemode" =>
        return .nativeFn s!"codemode.{prop}"
    | .nativeFn "__ns__:console" =>
        if prop == "log" || prop == "info" || prop == "warn" || prop == "error" || prop == "debug" then
          return .nativeFn s!"console.{prop}"
        return .undefined
    | .nativeFn "__ns__:Array" =>
        if prop == "isArray" || prop == "from" then return .nativeFn s!"Array.{prop}"
        return .undefined
    | .nativeFn "__ns__:Object" =>
        if prop == "keys" || prop == "values" || prop == "entries" ||
           prop == "fromEntries" || prop == "assign" || prop == "hasOwn" then
          return .nativeFn s!"Object.{prop}"
        return .undefined
    | .nativeFn "__ns__:JSON" =>
        if prop == "parse" || prop == "stringify" then return .nativeFn s!"JSON.{prop}"
        return .undefined
    | .nativeFn "__ns__:Math" =>
        match prop with
        | "PI" => return .num 3.141592653589793
        | "E" => return .num 2.718281828459045
        | "abs" | "ceil" | "floor" | "round" | "trunc" | "min" | "max" | "pow" | "sqrt" | "sign" =>
            return .nativeFn s!"Math.{prop}"
        | _ => return .undefined
    | .nativeFn "__ns__:Promise" =>
        if prop == "resolve" || prop == "reject" || prop == "all" || prop == "allSettled" then
          return .nativeFn s!"Promise.{prop}"
        return .undefined
    | .nativeFn "global.Number" =>
        match prop with
        | "isFinite" | "isInteger" | "isNaN" | "parseInt" | "parseFloat" =>
            return .nativeFn s!"Number.{prop}"
        | "MAX_SAFE_INTEGER" => return .num 9007199254740991.0
        | "MIN_SAFE_INTEGER" => return .num (-9007199254740991.0)
        | _ => return .undefined
    | _ => return .undefined

  private partial def setProp (obj : JsValue) (prop : String) (val : JsValue) : EvalM Unit := do
    checkPropAllowed prop
    match obj with
    | .objRef id =>
        let props ← getObjProps id
        setObjProps id (objUpsert props prop val)
    | .arrRef id =>
        if let some i := prop.toNat? then
          checkArrayLen (i + 1)
          let mut elems ← getArrElems id
          while elems.size ≤ i do
            elems := elems.push .undefined
          setArrElems id (elems.set! i val)
        else if prop == "length" then
          let n := (max 0 (floatToIntDefault val 0)).toNat
          checkArrayLen n
          let mut elems ← getArrElems id
          if n < elems.size then elems := elems.extract 0 n
          else
            while elems.size < n do elems := elems.push .undefined
          setArrElems id elems
        else
          throwJs "TypeError" s!"Cannot set property '{prop}' on array"
    | _ =>
        throwJs "TypeError" s!"Cannot set property '{prop}' on non-object"

  -- Expression evaluation

  private partial def evalBinary (op : BinOp) (lhs rhs : JsValue) : EvalM JsValue := do
    match op with
    | .add =>
        match lhs, rhs with
        | .str a, b =>
            let s ← checkStringLen (a ++ (← jsToStr b))
            return .str s
        | a, .str b =>
            let s ← checkStringLen ((← jsToStr a) ++ b)
            return .str s
        | a, b => return .num (jsToNum a + jsToNum b)
    | .sub => return .num (jsToNum lhs - jsToNum rhs)
    | .mul => return .num (jsToNum lhs * jsToNum rhs)
    | .div => return .num (jsToNum lhs / jsToNum rhs)
    | .mod =>
        let a := jsToNum lhs
        let b := jsToNum rhs
        if a.isNaN || b.isNaN || a.isInf || b == 0.0 then return .num jsNaN
        if b.isInf then return .num a
        let q := jsFloatTrunc (a / b)
        return .num (a - q * b)
    | .pow => return .num (Float.pow (jsToNum lhs) (jsToNum rhs))
    | .lt =>
        match lhs, rhs with
        | .str a, .str b => return .bool (a < b)
        | _, _ => return .bool (jsToNum lhs < jsToNum rhs)
    | .le =>
        match lhs, rhs with
        | .str a, .str b => return .bool (a ≤ b)
        | _, _ => return .bool (jsToNum lhs ≤ jsToNum rhs)
    | .gt =>
        match lhs, rhs with
        | .str a, .str b => return .bool (a > b)
        | _, _ => return .bool (jsToNum lhs > jsToNum rhs)
    | .ge =>
        match lhs, rhs with
        | .str a, .str b => return .bool (a ≥ b)
        | _, _ => return .bool (jsToNum lhs ≥ jsToNum rhs)
    | .eq => return .bool (jsLooseEq lhs rhs)
    | .ne => return .bool (!jsLooseEq lhs rhs)
    | .seq => return .bool (jsStrictEq lhs rhs)
    | .sne => return .bool (!jsStrictEq lhs rhs)
    | .inOp =>
        let key ← jsToStr lhs
        checkPropAllowed key
        match rhs with
        | .objRef id => return .bool (objHasKey (← getObjProps id) key)
        | .obj ps => return .bool (objHasKey ps key)
        | .arrRef id =>
            let len := (← getArrElems id).size
            match key.toNat? with
            | some i => return .bool (i < len)
            | none => return .bool (key == "length")
        | _ => throwJs "TypeError" "Cannot use 'in' operator on non-object"
    | .instOf => return .bool (checkInstanceOf lhs rhs)

  private partial def applyAssignOp (op : AssignOp) (cur val : JsValue) : EvalM JsValue := do
    match op with
    | .asn => return val
    | .addA => evalBinary .add cur val
    | .subA => evalBinary .sub cur val
    | .mulA => evalBinary .mul cur val
    | .divA => evalBinary .div cur val
    | .modA => evalBinary .mod cur val
    | _ => return val

  private partial def evalExpr (envId : Nat) (e : JsExpr) : EvalM JsValue := do
    tickFuel
    match e with
    | .litNull => return .null
    | .litUndef => return .undefined
    | .litBool b => return .bool b
    | .litNum v _ => return .num v
    | .litStr s => return .str s
    | .template parts =>
        let mut out := ""
        for p in parts do
          match p with
          | .lit s => out := out ++ s
          | .hole ex => out := out ++ (← jsToStr (← evalExpr envId ex))
          let _ ← checkStringLen out
        return .str out
    | .ident name => readIdent envId name
    | .array elems =>
        let mut out : Array JsValue := #[]
        for el in elems do
          match el with
          | .hole => out := out.push .undefined
          | .elem ex => out := out.push (← evalExpr envId ex)
          | .spread ex =>
              let iter ← evalExpr envId ex
              let items ← toIterableArray iter
              checkArrayLen (out.size + items.size)
              out := out ++ items
        allocArr out
    | .object props =>
        let mut out : Array (String × JsValue) := #[]
        for p in props do
          match p with
          | .kv key valExpr =>
              let k ←
                match key with
                | .named s => pure s
                | .computed ex => jsToStr (← evalExpr envId ex)
              checkPropAllowed k
              let v ← evalExpr envId valExpr
              out := objUpsert out k v
              checkObjKeys out.size
          | .spread ex =>
              let sv ← evalExpr envId ex
              match sv with
              | .objRef id =>
                  for (k, v) in (← getObjProps id) do
                    if !isForbiddenProp k then
                      out := objUpsert out k v
                      checkObjKeys out.size
              | .obj ps =>
                  for (k, v) in ps do
                    if !isForbiddenProp k then
                      out := objUpsert out k v
                      checkObjKeys out.size
              | .null | .undefined => pure ()
              | _ => pure ()
        allocObj out
    | .fn f => allocFn f envId
    | .member objExpr prop optional =>
        let obj ← evalExpr envId objExpr
        if optional && jsIsNullish obj then return .undefined
        getProp obj prop
    | .index objExpr idxExpr optional =>
        let obj ← evalExpr envId objExpr
        if optional && jsIsNullish obj then return .undefined
        let key ← jsToStr (← evalExpr envId idxExpr)
        getProp obj key
    | .call calleeExpr argExprs optional =>
        match calleeExpr with
        | .member objExpr prop optMember =>
            let obj ← evalExpr envId objExpr
            if (optMember || optional) && jsIsNullish obj then return .undefined
            checkPropAllowed prop
            -- Fast method dispatch directly on receiver without losing receiver binding
            match obj with
            | .arrRef _ | .str _ | .mapRef _ | .setRef _ | .prom _ _ =>
                if (match obj with | .arrRef _ => prop == "length" | .str _ => prop == "length" | .mapRef _ => prop == "size" | .setRef _ => prop == "size" | _ => false) then
                  throwJs "TypeError" s!"{prop} is not a function"
                let args ← evalCallArgs envId argExprs
                invokeBoundMethod obj prop args
            | _ =>
                let callee ← getProp obj prop
                if optional && jsIsNullish callee then return .undefined
                let args ← evalCallArgs envId argExprs
                callValue callee args
        | .index objExpr idxExpr optIdx =>
            let obj ← evalExpr envId objExpr
            if (optIdx || optional) && jsIsNullish obj then return .undefined
            let prop ← jsToStr (← evalExpr envId idxExpr)
            checkPropAllowed prop
            match obj with
            | .arrRef _ | .str _ | .mapRef _ | .setRef _ | .prom _ _ =>
                let args ← evalCallArgs envId argExprs
                invokeBoundMethod obj prop args
            | _ =>
                let callee ← getProp obj prop
                if optional && jsIsNullish callee then return .undefined
                let args ← evalCallArgs envId argExprs
                callValue callee args
        | _ =>
            let callee ← evalExpr envId calleeExpr
            if optional && jsIsNullish callee then return .undefined
            let args ← evalCallArgs envId argExprs
            callValue callee args
    | .newE calleeExpr argExprs =>
        let callee ← evalExpr envId calleeExpr
        let args ← evalCallArgs envId argExprs
        match callee with
        | .nativeFn "global.Error" | .nativeFn "global.TypeError" | .nativeFn "global.RangeError"
        | .nativeFn "global.Map" | .nativeFn "global.Set" =>
            callValue callee args
        | _ => throwJs "TypeError" "Constructor is not supported in the Code Mode sandbox"
    | .unary op argExpr =>
        match op with
        | .typeOf =>
            match argExpr with
            | .ident name =>
                match ← lookupBinding envId name with
                | none =>
                    if forbiddenGlobals.contains name then return .str "undefined"
                    return .str "undefined"
                | some b => return .str (jsTypeof (← readCell b.cell))
            | _ => return .str (jsTypeof (← evalExpr envId argExpr))
        | .void => let _ ← evalExpr envId argExpr; return .undefined
        | .not => return .bool (!jsIsTruthy (← evalExpr envId argExpr))
        | .neg => return .num (-(jsToNum (← evalExpr envId argExpr)))
        | .pos => return .num (jsToNum (← evalExpr envId argExpr))
    | .binary op lhsExpr rhsExpr =>
        let lhs ← evalExpr envId lhsExpr
        let rhs ← evalExpr envId rhsExpr
        evalBinary op lhs rhs
    | .logical op lhsExpr rhsExpr =>
        let lhs ← evalExpr envId lhsExpr
        match op with
        | .and => if jsIsTruthy lhs then evalExpr envId rhsExpr else return lhs
        | .or => if jsIsTruthy lhs then return lhs else evalExpr envId rhsExpr
        | .coal => if jsIsNullish lhs then evalExpr envId rhsExpr else return lhs
    | .cond testExpr consExpr altExpr =>
        if jsIsTruthy (← evalExpr envId testExpr) then evalExpr envId consExpr
        else evalExpr envId altExpr
    | .assign op targetExpr valExpr =>
        match targetExpr with
        | .ident name =>
            let cur ← if op == .asn then pure .undefined else readIdent envId name
            match op with
            | .coalA =>
                if jsIsNullish cur then
                  let v ← evalExpr envId valExpr
                  assignIdent envId name v; return v
                else return cur
            | .orA =>
                if !jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  assignIdent envId name v; return v
                else return cur
            | .andA =>
                if jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  assignIdent envId name v; return v
                else return cur
            | _ =>
                let rhs ← evalExpr envId valExpr
                let next ← applyAssignOp op cur rhs
                assignIdent envId name next
                return next
        | .member objExpr prop false =>
            let obj ← evalExpr envId objExpr
            checkPropAllowed prop
            let cur ← if op == .asn then pure .undefined else getProp obj prop
            match op with
            | .coalA =>
                if jsIsNullish cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | .orA =>
                if !jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | .andA =>
                if jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | _ =>
                let rhs ← evalExpr envId valExpr
                let next ← applyAssignOp op cur rhs
                setProp obj prop next
                return next
        | .index objExpr idxExpr false =>
            let obj ← evalExpr envId objExpr
            let prop ← jsToStr (← evalExpr envId idxExpr)
            checkPropAllowed prop
            let cur ← if op == .asn then pure .undefined else getProp obj prop
            match op with
            | .coalA =>
                if jsIsNullish cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | .orA =>
                if !jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | .andA =>
                if jsIsTruthy cur then
                  let v ← evalExpr envId valExpr
                  setProp obj prop v; return v
                else return cur
            | _ =>
                let rhs ← evalExpr envId valExpr
                let next ← applyAssignOp op cur rhs
                setProp obj prop next
                return next
        | _ => throwJs "SyntaxError" "Invalid assignment target"
    | .update op targetExpr =>
        let delta := match op with | .preInc | .postInc => 1.0 | .preDec | .postDec => -1.0
        let isPost := match op with | .postInc | .postDec => true | _ => false
        match targetExpr with
        | .ident name =>
            let oldNum := jsToNum (← readIdent envId name)
            let newNum := oldNum + delta
            assignIdent envId name (.num newNum)
            return .num (if isPost then oldNum else newNum)
        | .member objExpr prop false =>
            let obj ← evalExpr envId objExpr
            checkPropAllowed prop
            let oldNum := jsToNum (← getProp obj prop)
            let newNum := oldNum + delta
            setProp obj prop (.num newNum)
            return .num (if isPost then oldNum else newNum)
        | .index objExpr idxExpr false =>
            let obj ← evalExpr envId objExpr
            let prop ← jsToStr (← evalExpr envId idxExpr)
            checkPropAllowed prop
            let oldNum := jsToNum (← getProp obj prop)
            let newNum := oldNum + delta
            setProp obj prop (.num newNum)
            return .num (if isPost then oldNum else newNum)
        | _ => throwJs "SyntaxError" "Invalid update target"
    | .seq exprs =>
        let mut last : JsValue := .undefined
        for ex in exprs do
          last ← evalExpr envId ex
        return last
    | .awaitE argExpr =>
        let v ← evalExpr envId argExpr
        unwrapPromise v

  -- Statement evaluation

  private partial def evalStmtList (envId : Nat) (stmts : Array Stmt) : EvalM JsValue := do
    let mut lastVal : JsValue := .undefined
    for s in stmts do
      lastVal ← evalStmt envId s lastVal
    return lastVal

  private partial def evalStmt (envId : Nat) (stmt : Stmt) (prevVal : JsValue := .undefined) :
      EvalM JsValue := do
    tickFuel
    match stmt with
    | .emptyS => return prevVal
    | .expr e => evalExpr envId e
    | .fnDecl fn =>
        -- Already hoisted in enclosing scope; re-assign only if not yet present
        if let some name := fn.name then
          if (← lookupBinding envId name).isNone then
            let fv ← allocFn fn envId
            bindInEnv envId name fv false
        return prevVal
    | .decl kind decls =>
        for d in decls do
          let val ← match d.init with | some e => evalExpr envId e | none => pure .undefined
          bindPat envId kind d.pat val
        return prevVal
    | .block body =>
        let blockEnv ← allocEnv (some envId) false
        evalStmtList blockEnv body
    | .ifS condExpr thenB elseB =>
        if jsIsTruthy (← evalExpr envId condExpr) then
          evalStmt envId thenB prevVal
        else
          match elseB with
          | some eb => evalStmt envId eb prevVal
          | none => return prevVal
    | .whileS condExpr body =>
        let mut last := prevVal
        let mut running := true
        while running do
          tickFuel
          if !jsIsTruthy (← evalExpr envId condExpr) then
            running := false
          else
            let iterRes : Except EvalSignal JsValue ←
              try
                let v ← evalStmt envId body last
                pure (.ok v)
              catch sig => pure (.error sig)
            match iterRes with
            | .ok v => last := v
            | .error .cont => pure ()
            | .error .brk => running := false
            | .error other => throw other
        return last
    | .doWhile body condExpr =>
        let mut last := prevVal
        let mut running := true
        while running do
          tickFuel
          let iterRes : Except EvalSignal JsValue ←
            try
              let v ← evalStmt envId body last
              pure (.ok v)
            catch sig => pure (.error sig)
          match iterRes with
          | .ok v => last := v
          | .error .cont => pure ()
          | .error .brk => running := false
          | .error other => throw other
          if running && !jsIsTruthy (← evalExpr envId condExpr) then
            running := false
        return last
    | .forS init condOpt updateOpt body =>
        let isLet := match init with | .decl .lts _ => true | _ => false
        let mut loopEnv ← allocEnv (some envId) false
        match init with
        | .noneI => pure ()
        | .expr e => let _ ← evalExpr loopEnv e
        | .decl kind decls =>
            for d in decls do
              let v ← match d.init with | some e => evalExpr loopEnv e | none => pure .undefined
              bindPat loopEnv kind d.pat v
        let mut last := prevVal
        let mut running := true
        while running do
          tickFuel
          let ok ← match condOpt with
            | none => pure true
            | some c => jsIsTruthy <$> evalExpr loopEnv c
          if !ok then
            running := false
          else
            let iterRes : Except EvalSignal JsValue ←
              try
                let v ← evalStmt loopEnv body last
                pure (.ok v)
              catch sig => pure (.error sig)
            match iterRes with
            | .ok v => last := v
            | .error .cont => pure ()
            | .error .brk => running := false
            | .error other => throw other
            if running then
              if isLet then
                loopEnv ← cloneEnvCells loopEnv
              if let some u := updateOpt then
                let _ ← evalExpr loopEnv u
        return last
    | .forOf target iterExpr body =>
        let items ← toIterableArray (← evalExpr envId iterExpr)
        let mut last := prevVal
        let mut running := true
        for item in items do
          if !running then break
          tickFuel
          let iterEnv ← allocEnv (some envId) false
          match target with
          | .decl kind pat => bindPat iterEnv kind pat item
          | .expr e =>
              match e with
              | .ident name => assignIdent iterEnv name item
              | .member oe p false => setProp (← evalExpr iterEnv oe) p item
              | .index oe ie false =>
                  let o ← evalExpr iterEnv oe
                  let k ← jsToStr (← evalExpr iterEnv ie)
                  setProp o k item
              | _ => throwJs "SyntaxError" "Invalid for..of target"
          let iterRes : Except EvalSignal JsValue ←
            try
              let v ← evalStmt iterEnv body last
              pure (.ok v)
            catch sig => pure (.error sig)
          match iterRes with
          | .ok v => last := v
          | .error .cont => pure ()
          | .error .brk => running := false
          | .error other => throw other
        return last
    | .forIn target objExpr body =>
        let obj ← evalExpr envId objExpr
        let keys : Array String ←
          match obj with
          | .objRef id => pure ((← getObjProps id).map Prod.fst)
          | .obj ps => pure (ps.map Prod.fst)
          | .arrRef id =>
              let len := (← getArrElems id).size
              pure ((List.range len).toArray.map toString)
          | .arr es => pure ((List.range es.size).toArray.map toString)
          | .null | .undefined => pure #[]
          | _ => pure #[]
        let mut last := prevVal
        let mut running := true
        for k in keys do
          if !running then break
          if isForbiddenProp k then continue
          tickFuel
          let iterEnv ← allocEnv (some envId) false
          match target with
          | .decl kind pat => bindPat iterEnv kind pat (.str k)
          | .expr e =>
              match e with
              | .ident name => assignIdent iterEnv name (.str k)
              | .member oe p false => setProp (← evalExpr iterEnv oe) p (.str k)
              | .index oe ie false =>
                  let o ← evalExpr iterEnv oe
                  let pk ← jsToStr (← evalExpr iterEnv ie)
                  setProp o pk (.str k)
              | _ => throwJs "SyntaxError" "Invalid for..in target"
          let iterRes : Except EvalSignal JsValue ←
            try
              let v ← evalStmt iterEnv body last
              pure (.ok v)
            catch sig => pure (.error sig)
          match iterRes with
          | .ok v => last := v
          | .error .cont => pure ()
          | .error .brk => running := false
          | .error other => throw other
        return last
    | .switchS discExpr cases =>
        let disc ← evalExpr envId discExpr
        let switchEnv ← allocEnv (some envId) false
        let mut matchIdx : Option Nat := none
        let mut defaultIdx : Option Nat := none
        for i in [0:cases.size] do
          match cases[i]! with
          | .case testExpr _ =>
              if matchIdx.isNone then
                let tv ← evalExpr switchEnv testExpr
                if jsStrictEq disc tv then matchIdx := some i
          | .default _ =>
              if defaultIdx.isNone then defaultIdx := some i
        match matchIdx <|> defaultIdx with
        | none => return prevVal
        | some start =>
            let mut last := prevVal
            let res : Except EvalSignal JsValue ←
              try
                for i in [start:cases.size] do
                  let bs := match cases[i]! with | .case _ b | .default b => b
                  last ← evalStmtList switchEnv bs
                pure (.ok last)
              catch sig => pure (.error sig)
            match res with
            | .ok v => return v
            | .error .brk => return last
            | .error other => throw other
    | .brk => throw .brk
    | .cont => throw .cont
    | .ret eOpt =>
        let v ← match eOpt with | some e => evalExpr envId e | none => pure .undefined
        throw (.ret v)
    | .throwS e =>
        let v ← evalExpr envId e
        throw (.throwVal v)
    | .tryS body catchBind catchBody finallyBody =>
        let tryRes : Except EvalSignal JsValue ←
          try
            let tbEnv ← allocEnv (some envId) false
            let v ← evalStmtList tbEnv body
            pure (.ok v)
          catch sig => pure (.error sig)
        let afterCatch : Except EvalSignal JsValue ←
          match tryRes, catchBody with
          | .error (.throwVal errVal), some cb =>
              try
                let cEnv ← allocEnv (some envId) false
                if let .pat p := catchBind then
                  bindPat cEnv .lts p errVal
                let v ← evalStmtList cEnv cb
                pure (.ok v)
              catch sig => pure (.error sig)
          | other, _ => pure other
        -- Run finally unless fatal limit error occurred
        match afterCatch, finallyBody with
        | .error (.fatal msg), _ => throw (.fatal msg)
        | _, some fb =>
            let fEnv ← allocEnv (some envId) false
            let _ ← evalStmtList fEnv fb
            match afterCatch with
            | .ok v => return v
            | .error sig => throw sig
        | .ok v, none => return v
        | .error sig, none => throw sig
end

/-! ## Global environment initialization -/

private def initGlobalEnv : EvalM Nat := do
  let envId ← allocEnv none true
  let globals : List (String × JsValue) := [
    ("codemode", .nativeFn "__ns__:codemode"),
    ("console", .nativeFn "__ns__:console"),
    ("Array", .nativeFn "__ns__:Array"),
    ("Object", .nativeFn "__ns__:Object"),
    ("JSON", .nativeFn "__ns__:JSON"),
    ("Math", .nativeFn "__ns__:Math"),
    ("Promise", .nativeFn "__ns__:Promise"),
    ("Number", .nativeFn "global.Number"),
    ("String", .nativeFn "global.String"),
    ("Boolean", .nativeFn "global.Boolean"),
    ("parseInt", .nativeFn "global.parseInt"),
    ("parseFloat", .nativeFn "global.parseFloat"),
    ("isNaN", .nativeFn "global.isNaN"),
    ("isFinite", .nativeFn "global.isFinite"),
    ("Error", .nativeFn "global.Error"),
    ("TypeError", .nativeFn "global.TypeError"),
    ("RangeError", .nativeFn "global.RangeError"),
    ("Map", .nativeFn "global.Map"),
    ("Set", .nativeFn "global.Set"),
    ("NaN", .num jsNaN),
    ("Infinity", .num jsInf),
    ("undefined", .undefined)
  ]
  for (name, val) in globals do
    bindInEnv envId name val true
  return envId

/-! ## Script entrypoint -/

/-- Parse and execute a Code Mode JavaScript script under `limits` and `handler`.

Supports both Cloudflare style (`async () => { ... }`, auto-invoked when the
script is a single expression evaluating to a function) and top-level statement
scripts (returning the explicit `return` value or last expression statement). -/
def runScript (limits : ExecLimits) (handler : HostHandler) (source : String) :
    IO (Except String JsExecOutput) := do
  if source.utf8ByteSize > limits.maxSourceBytes then
    return .error s!"Script size ({source.utf8ByteSize} bytes) exceeds maxSourceBytes ({limits.maxSourceBytes})"
  let stmts ←
    match JsParser.parse source limits.maxParseDepth with
    | .ok s => pure s
    | .error e => return .error e
  let initState : JsState := {
    fuel := limits.maxFuel
    limits
    handler
  }
  let action : EvalM JsValue := do
    let globalEnv ← initGlobalEnv
    hoistBody globalEnv stmts
    match stmts with
    | #[.expr e] =>
        let v ← evalExpr globalEnv e
        match v with
        | .fn _ | .nativeFn _ =>
            let res ← callValue v #[]
            unwrapPromise res
        | _ => unwrapPromise v
    | _ =>
        let raw ←
          try
            evalStmtList globalEnv stmts
          catch
            | .ret v => pure v
            | sig => throw sig
        unwrapPromise raw
  let (res, finalState) ← (action.run).run initState
  match res with
  | .error (.fatal msg) => return .error msg
  | .error (.throwVal err) =>
      let msg := match err with
        | .err n m => if m.isEmpty then n else s!"{n}: {m}"
        | .str s => s
        | .undefined => "undefined"
        | .null => "null"
        | .bool b => if b then "true" else "false"
        | .num n => jsFloatToString n
        | _ => "Uncaught exception"
      return .error msg
  | .error .brk => return .error "Illegal break statement"
  | .error .cont => return .error "Illegal continue statement"
  | .error (.ret _) => return .error "Unexpected return signal"
  | .ok finalVal =>
      match finalVal with
      | .undefined =>
          return .ok {
            returnValue := .null
            returnIsUndefined := true
            consoleLines := finalState.consoleLines
            hostCallsUsed := finalState.hostCallsUsed
          }
      | .str s =>
          return .ok {
            returnValue := .str s
            returnIsString := true
            returnRawString := s
            consoleLines := finalState.consoleLines
            hostCallsUsed := finalState.hostCallsUsed
          }
      | _ =>
          match materializeValue finalState limits.maxJsonDepth limits.maxJsonNodes finalVal with
          | .error e => return .error e
          | .ok pureVal =>
              match jsValueToJsonBounded limits.maxJsonDepth limits.maxJsonNodes pureVal with
              | .error e => return .error e
              | .ok j =>
                  return .ok {
                    returnValue := j
                    consoleLines := finalState.consoleLines
                    hostCallsUsed := finalState.hostCallsUsed
                  }

end Flowshot.CodeMode
