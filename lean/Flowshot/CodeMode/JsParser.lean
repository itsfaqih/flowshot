/-
Recursive-descent parser for the Flowshot Code Mode JavaScript subset.

Enforces `maxParseDepth` to guard against deeply nested source inputs,
performs minimal automatic semicolon insertion, and rejects unsupported
JavaScript syntax (classes, generators, `import`/`export`, `yield`, `with`,
`this`, `super`, `delete`, bitwise/shift operators, tagged templates) with
clear `line:col` diagnostics.
-/
import Flowshot.CodeMode.JsAst
import Flowshot.CodeMode.JsLexer

namespace Flowshot.CodeMode.JsParser

open Flowshot.CodeMode
open Flowshot.CodeMode.JsLexer

private structure PState where
  toks : Array Tok
  pos : Nat := 0
  depth : Nat := 0
  maxDepth : Nat := 256

private abbrev ParserM := ExceptT String (StateM PState)

private def eofTok : Tok := { kind := .eof, text := "", line := 1, col := 1, nl := false }

private def peek : ParserM Tok := do
  let st ← get
  return st.toks.getD st.pos (st.toks.back?.getD eofTok)

private def peekAt (offset : Nat) : ParserM Tok := do
  let st ← get
  return st.toks.getD (st.pos + offset) (st.toks.back?.getD eofTok)

private def prevTok : ParserM (Option Tok) := do
  let st ← get
  if st.pos == 0 then return none
  else return st.toks[st.pos - 1]?

private def advance : ParserM Tok := do
  let t ← peek
  modify fun st => { st with pos := if st.pos < st.toks.size then st.pos + 1 else st.pos }
  return t

private def atEof : ParserM Bool := do
  return (← peek).kind == .eof

private def failAt (t : Tok) (msg : String) : ParserM α :=
  throw s!"{t.line}:{t.col}: {msg}"

private def failHere (msg : String) : ParserM α := do
  failAt (← peek) msg

private def withDepth (act : ParserM α) : ParserM α := do
  let st ← get
  if st.depth ≥ st.maxDepth then
    failHere s!"maximum parse nesting depth ({st.maxDepth}) exceeded"
  modify fun s => { s with depth := s.depth + 1 }
  try
    let res ← act
    modify fun s => { s with depth := s.depth - 1 }
    return res
  catch e =>
    modify fun s => { s with depth := s.depth - 1 }
    throw e

private def checkPunct (p : String) : ParserM Bool := do
  let t ← peek
  return t.kind == .punct && t.text == p

private def eatPunct (p : String) : ParserM Bool := do
  if ← checkPunct p then
    let _ ← advance
    return true
  return false

private def expectPunct (p : String) : ParserM Unit := do
  let t ← peek
  if t.kind == .punct && t.text == p then
    let _ ← advance
  else
    failAt t s!"expected '{p}', got {if t.kind == .eof then "end of input" else s!"'{t.text}'"}"

private def checkKw (kw : String) : ParserM Bool := do
  let t ← peek
  return t.kind == .ident && t.text == kw

private def eatKw (kw : String) : ParserM Bool := do
  if ← checkKw kw then
    let _ ← advance
    return true
  return false

private def reservedWords : Array String :=
  #["break", "case", "catch", "class", "const", "continue", "debugger", "default",
    "delete", "do", "else", "enum", "export", "extends", "false", "finally", "for",
    "function", "if", "import", "in", "instanceof", "let", "new", "null", "return",
    "super", "switch", "this", "throw", "true", "try", "typeof", "var", "void",
    "while", "with", "yield", "await", "implements", "interface", "package",
    "private", "protected", "public", "static"]

private def unsupportedKeywords : Array String :=
  #["class", "import", "export", "yield", "with", "debugger", "super", "this",
    "delete", "enum", "interface", "implements", "package", "private", "protected", "public"]

private def bitwisePuncts : Array String :=
  #["&", "|", "^", "~", "<<", ">>", ">>>", "&=", "|=", "^=", "<<=", ">>=", ">>>=", "**="]

private def isBindingName (name : String) : Bool :=
  !reservedWords.contains name

private def expectSemi : ParserM Unit := do
  if ← eatPunct ";" then return
  let t ← peek
  if t.kind == .eof || (t.kind == .punct && t.text == "}") || t.nl then
    return
  failAt t s!"expected ';', got '{t.text}'"

/-- Find matching closing delimiter starting right after the opening token at `startPos`. -/
private def findMatching (openTok closeTok : String) (startPos : Nat) : ParserM (Option Nat) := do
  let st ← get
  let mut idx := startPos
  let mut depth : Nat := 1
  while idx < st.toks.size && depth > 0 do
    let t := st.toks[idx]!
    if t.kind == .eof then return none
    if t.kind == .punct then
      if t.text == openTok then depth := depth + 1
      else if t.text == closeTok then
        depth := depth - 1
        if depth == 0 then return some idx
    idx := idx + 1
  return none

/-- Check whether the current `(` begins an arrow function parameter list `(...) =>`. -/
private def isArrowParen (offset : Nat := 0) : ParserM Bool := do
  let st ← get
  let openPos := st.pos + offset
  let tOpen := st.toks.getD openPos eofTok
  if tOpen.kind != .punct || tOpen.text != "(" then return false
  match ← findMatching "(" ")" (openPos + 1) with
  | none => return false
  | some closePos =>
      let after := st.toks.getD (closePos + 1) eofTok
      return after.kind == .punct && after.text == "=>" && !after.nl

private def isAssignTarget (e : JsExpr) : Bool :=
  match e with
  | .ident _ | .member _ _ false | .index _ _ false => true
  | _ => false

private def parseAssignOp? : ParserM (Option AssignOp) := do
  let t ← peek
  if t.kind != .punct then return none
  match t.text with
  | "=" => return some .asn
  | "+=" => return some .addA
  | "-=" => return some .subA
  | "*=" => return some .mulA
  | "/=" => return some .divA
  | "%=" => return some .modA
  | "??=" => return some .coalA
  | "||=" => return some .orA
  | "&&=" => return some .andA
  | _ => return none

private def checkPropName : ParserM (Option String) := do
  let t ← peek
  if t.kind == .ident then return some t.text
  return none

mutual
  private partial def parsePat : ParserM Pat := withDepth do
    let t ← peek
    if t.kind == .punct && t.text == "{" then
      let _ ← advance
      let mut props : Array PatProp := #[]
      let mut rest : Option Pat := none
      while !(← checkPunct "}") do
        if ← atEof then failHere "unterminated object destructuring pattern"
        if ← eatPunct "..." then
          let r ← parsePat
          rest := some r
          let _ ← eatPunct ","
          if !(← checkPunct "}") then
            failHere "rest element must be the last element in destructuring pattern"
        else
          let (key, shorthandName) ← parseObjKey
          if let some name := shorthandName then
            if ← eatPunct ":" then
              let p ← parsePat
              let d ← if ← eatPunct "=" then some <$> parseAssignExpr else pure none
              props := props.push { key, pat := p, default := d }
            else
              if !isBindingName name then
                failAt t s!"invalid binding identifier '{name}'"
              let d ← if ← eatPunct "=" then some <$> parseAssignExpr else pure none
              props := props.push { key, pat := .pident name, default := d }
          else
            expectPunct ":"
            let p ← parsePat
            let d ← if ← eatPunct "=" then some <$> parseAssignExpr else pure none
            props := props.push { key, pat := p, default := d }
          if !(← eatPunct ",") then break
      expectPunct "}"
      return .pobj props rest
    else if t.kind == .punct && t.text == "[" then
      let _ ← advance
      let mut elems : Array PatElem := #[]
      let mut rest : Option Pat := none
      while !(← checkPunct "]") do
        if ← atEof then failHere "unterminated array destructuring pattern"
        if ← eatPunct "," then
          elems := elems.push { pat := none, default := none }
        else if ← eatPunct "..." then
          let r ← parsePat
          rest := some r
          let _ ← eatPunct ","
          if !(← checkPunct "]") then
            failHere "rest element must be the last element in destructuring pattern"
        else
          let p ← parsePat
          let d ← if ← eatPunct "=" then some <$> parseAssignExpr else pure none
          elems := elems.push { pat := some p, default := d }
          if !(← eatPunct ",") then break
      expectPunct "]"
      return .parr elems rest
    else if t.kind == .ident && isBindingName t.text then
      let _ ← advance
      return .pident t.text
    else
      failAt t s!"expected binding pattern, got '{t.text}'"

  /-- Returns `(key, some shorthandIdent)` if key is a bare identifier. -/
  private partial def parseObjKey : ParserM (ObjKey × Option String) := do
    let t ← peek
    if t.kind == .punct && t.text == "[" then
      let _ ← advance
      let e ← parseAssignExpr
      expectPunct "]"
      return (.computed e, none)
    else if t.kind == .str then
      let _ ← advance
      return (.named t.text, none)
    else if t.kind == .num then
      let _ ← advance
      return (.named (Flowshot.CodeMode.JsLexer.parseNumber t.text |>.toString |> fun _ => t.text), none)
    else if t.kind == .ident then
      let _ ← advance
      return (.named t.text, some t.text)
    else
      failAt t s!"expected object property key, got '{t.text}'"

  private partial def parseParamList : ParserM (Array Param × Option Pat) := do
    expectPunct "("
    let mut params : Array Param := #[]
    let mut rest : Option Pat := none
    while !(← checkPunct ")") do
      if ← atEof then failHere "unterminated parameter list"
      if ← eatPunct "..." then
        let r ← parsePat
        rest := some r
        let _ ← eatPunct ","
        if !(← checkPunct ")") then
          failHere "rest parameter must be the last parameter"
      else
        let p ← parsePat
        let d ← if ← eatPunct "=" then some <$> parseAssignExpr else pure none
        params := params.push { pat := p, default := d }
        if !(← eatPunct ",") then break
    expectPunct ")"
    return (params, rest)

  private partial def parseFnTail (isAsync : Bool) (requireName : Bool) : ParserM JsFn := do
    if ← checkPunct "*" then
      failHere "unsupported syntax: generator functions (function*)"
    let name ←
      if (← peek).kind == .ident then
        let nt ← advance
        if !isBindingName nt.text then
          failAt nt s!"invalid function name '{nt.text}'"
        pure (some nt.text)
      else if requireName then
        failHere "expected function name"
      else pure none
    let (params, rest) ← parseParamList
    let body ← parseBlockBody
    return { name, params, rest, body, isAsync }

  private partial def parseArrowBody (isAsync : Bool) (params : Array Param) (rest : Option Pat) :
      ParserM JsExpr := do
    expectPunct "=>"
    let body ←
      if ← checkPunct "{" then
        parseBlockBody
      else
        let e ← parseAssignExpr
        pure #[.ret (some e)]
    return .fn { name := none, params, rest, body, isAsync }

  private partial def parseCallArgs : ParserM (Array CallArg) := do
    expectPunct "("
    let mut args : Array CallArg := #[]
    while !(← checkPunct ")") do
      if ← atEof then failHere "unterminated argument list"
      if ← eatPunct "..." then
        let e ← parseAssignExpr
        args := args.push (.spread e)
      else
        let e ← parseAssignExpr
        args := args.push (.arg e)
      if !(← eatPunct ",") then break
    expectPunct ")"
    return args

  private partial def parseTemplateParts (tok : Tok) : ParserM (Array TemplatePart) := withDepth do
    let mut parts : Array TemplatePart := #[]
    for p in tok.parts do
      match p with
      | .lit s => parts := parts.push (.lit s)
      | .hole src line col =>
          let innerToks ←
            match lexFrom src line col with
            | .ok ts => pure ts
            | .error e => throw e
          let saved ← get
          if saved.depth ≥ saved.maxDepth then
            failAt tok s!"maximum parse nesting depth ({saved.maxDepth}) exceeded"
          set ({ toks := innerToks, pos := 0, depth := saved.depth + 1, maxDepth := saved.maxDepth } : PState)
          let exprRes ←
            try
              let e ← parseExpr
              if !(← atEof) then
                failHere "unexpected token inside template literal expression"
              pure (Except.ok e)
            catch e =>
              pure (Except.error e)
          set saved
          match exprRes with
          | .ok e => parts := parts.push (.hole e)
          | .error e => throw e
    return parts

  private partial def parseObjectLit : ParserM JsExpr := withDepth do
    expectPunct "{"
    let mut props : Array ObjProp := #[]
    while !(← checkPunct "}") do
      if ← atEof then failHere "unterminated object literal"
      if ← eatPunct "..." then
        let e ← parseAssignExpr
        props := props.push (.spread e)
      else
        -- Method shorthand: `async foo(...) { ... }`
        let t0 ← peek
        let t1 ← peekAt 1
        let t2 ← peekAt 2
        if t0.kind == .ident && t0.text == "async" && t1.kind == .ident &&
            t2.kind == .punct && t2.text == "(" then
          let _ ← advance
          let nameTok ← advance
          let (params, rest) ← parseParamList
          let body ← parseBlockBody
          props := props.push (.kv (.named nameTok.text)
            (.fn { name := some nameTok.text, params, rest, body, isAsync := true }))
        else
          let (key, shorthandName) ← parseObjKey
          if ← checkPunct "(" then
            -- Method shorthand: `foo(...) { ... }`
            let (params, rest) ← parseParamList
            let body ← parseBlockBody
            let mName := shorthandName
            props := props.push (.kv key (.fn { name := mName, params, rest, body, isAsync := false }))
          else if ← eatPunct ":" then
            let v ← parseAssignExpr
            props := props.push (.kv key v)
          else if let some name := shorthandName then
            if !isBindingName name && name != "undefined" && name != "NaN" && name != "Infinity" then
              failAt t0 s!"expected ':' after property key '{name}'"
            props := props.push (.kv key (.ident name))
          else
            failHere "expected ':' after object property key"
      if !(← eatPunct ",") then break
    expectPunct "}"
    return .object props

  private partial def parseArrayLit : ParserM JsExpr := withDepth do
    expectPunct "["
    let mut elems : Array ArrayElem := #[]
    while !(← checkPunct "]") do
      if ← atEof then failHere "unterminated array literal"
      if ← eatPunct "," then
        elems := elems.push .hole
      else if ← eatPunct "..." then
        let e ← parseAssignExpr
        elems := elems.push (.spread e)
        if !(← eatPunct ",") then break
      else
        let e ← parseAssignExpr
        elems := elems.push (.elem e)
        if !(← eatPunct ",") then break
    expectPunct "]"
    return .array elems

  private partial def parsePrimary : ParserM JsExpr := withDepth do
    let t ← peek
    match t.kind with
    | .eof => failAt t "unexpected end of input"
    | .num =>
        let _ ← advance
        return .litNum (parseNumber t.text) t.text
    | .str =>
        let _ ← advance
        return .litStr t.text
    | .template =>
        let _ ← advance
        let parts ← parseTemplateParts t
        return .template parts
    | .punct =>
        match t.text with
        | "(" =>
            let _ ← advance
            let e ← parseExpr
            expectPunct ")"
            return e
        | "[" => parseArrayLit
        | "{" => parseObjectLit
        | p =>
            if bitwisePuncts.contains p then
              failAt t s!"unsupported syntax: operator '{p}'"
            else
              failAt t s!"unexpected token '{p}'"
    | .ident =>
        if unsupportedKeywords.contains t.text then
          failAt t s!"unsupported syntax: '{t.text}'"
        match t.text with
        | "null" => let _ ← advance; return .litNull
        | "true" => let _ ← advance; return .litBool true
        | "false" => let _ ← advance; return .litBool false
        | "undefined" => let _ ← advance; return .litUndef
        | "function" =>
            let _ ← advance
            let fn ← parseFnTail false false
            return .fn fn
        | "async" =>
            let t1 ← peekAt 1
            if t1.kind == .ident && t1.text == "function" && !t1.nl then
              let _ ← advance
              let _ ← advance
              let fn ← parseFnTail true false
              return .fn fn
            else
              let _ ← advance
              return .ident "async"
        | name =>
            if reservedWords.contains name then
              failAt t s!"unexpected keyword '{name}'"
            let _ ← advance
            return .ident name

  private partial def parseNewExpr : ParserM JsExpr := withDepth do
    let _ ← advance -- consume `new`
    let mut callee ←
      if ← checkKw "new" then parseNewExpr
      else parsePrimary
    -- Attach member/index lookups (not calls) to the constructor callee
    let mut cont := true
    while cont do
      if ← eatPunct "." then
        match ← checkPropName with
        | some name =>
            let _ ← advance
            callee := .member callee name false
        | none => failHere "expected property name after '.'"
      else if ← eatPunct "[" then
        let idx ← parseExpr
        expectPunct "]"
        callee := .index callee idx false
      else
        cont := false
    let args ← if ← checkPunct "(" then parseCallArgs else pure #[]
    return .newE callee args

  private partial def parseCallMemberExpr : ParserM JsExpr := withDepth do
    let mut expr ←
      if ← checkKw "new" then parseNewExpr
      else parsePrimary
    let mut cont := true
    while cont do
      let t ← peek
      if t.kind == .punct && t.text == "." then
        let _ ← advance
        match ← checkPropName with
        | some name =>
            let _ ← advance
            expr := .member expr name false
        | none => failHere "expected property name after '.'"
      else if t.kind == .punct && t.text == "?." then
        let _ ← advance
        if ← checkPunct "[" then
          let _ ← advance
          let idx ← parseExpr
          expectPunct "]"
          expr := .index expr idx true
        else if ← checkPunct "(" then
          let args ← parseCallArgs
          expr := .call expr args true
        else
          match ← checkPropName with
          | some name =>
              let _ ← advance
              expr := .member expr name true
          | none => failHere "expected property name, '[', or '(' after '?.'"
      else if t.kind == .punct && t.text == "[" then
        let _ ← advance
        let idx ← parseExpr
        expectPunct "]"
        expr := .index expr idx false
      else if t.kind == .punct && t.text == "(" then
        let args ← parseCallArgs
        expr := .call expr args false
      else if t.kind == .template then
        failAt t "unsupported syntax: tagged template literals"
      else
        cont := false
    return expr

  private partial def parsePostfixExpr : ParserM JsExpr := do
    let e ← parseCallMemberExpr
    let t ← peek
    if !t.nl && t.kind == .punct && (t.text == "++" || t.text == "--") then
      if !isAssignTarget e then
        failAt t s!"invalid left-hand side expression in postfix '{t.text}'"
      let _ ← advance
      return .update (if t.text == "++" then .postInc else .postDec) e
    return e

  private partial def parseUnaryExpr : ParserM JsExpr := withDepth do
    let t ← peek
    if t.kind == .punct then
      match t.text with
      | "!" => let _ ← advance; return .unary .not (← parseUnaryExpr)
      | "-" => let _ ← advance; return .unary .neg (← parseUnaryExpr)
      | "+" => let _ ← advance; return .unary .pos (← parseUnaryExpr)
      | "++" =>
          let _ ← advance
          let target ← parseUnaryExpr
          if !isAssignTarget target then
            failAt t "invalid left-hand side expression in prefix '++'"
          return .update .preInc target
      | "--" =>
          let _ ← advance
          let target ← parseUnaryExpr
          if !isAssignTarget target then
            failAt t "invalid left-hand side expression in prefix '--'"
          return .update .preDec target
      | "~" => failAt t "unsupported syntax: bitwise NOT operator '~'"
      | _ => parsePostfixExpr
    else if t.kind == .ident then
      match t.text with
      | "typeof" => let _ ← advance; return .unary .typeOf (← parseUnaryExpr)
      | "void" => let _ ← advance; return .unary .void (← parseUnaryExpr)
      | "await" => let _ ← advance; return .awaitE (← parseUnaryExpr)
      | "delete" => failAt t "unsupported syntax: 'delete' operator"
      | _ => parsePostfixExpr
    else
      parsePostfixExpr

  private partial def parsePowExpr : ParserM JsExpr := withDepth do
    let lhs ← parseUnaryExpr
    if ← eatPunct "**" then
      let rhs ← parsePowExpr
      return .binary .pow lhs rhs
    return lhs

  private partial def parseMulExpr : ParserM JsExpr := do
    let mut lhs ← parsePowExpr
    let mut cont := true
    while cont do
      if ← eatPunct "*" then lhs := .binary .mul lhs (← parsePowExpr)
      else if ← eatPunct "/" then lhs := .binary .div lhs (← parsePowExpr)
      else if ← eatPunct "%" then lhs := .binary .mod lhs (← parsePowExpr)
      else cont := false
    return lhs

  private partial def parseAddExpr : ParserM JsExpr := do
    let mut lhs ← parseMulExpr
    let mut cont := true
    while cont do
      if ← eatPunct "+" then lhs := .binary .add lhs (← parseMulExpr)
      else if ← eatPunct "-" then lhs := .binary .sub lhs (← parseMulExpr)
      else cont := false
    return lhs

  private partial def parseRelExpr : ParserM JsExpr := do
    let mut lhs ← parseAddExpr
    let mut cont := true
    while cont do
      let t ← peek
      if t.kind == .punct && bitwisePuncts.contains t.text then
        failAt t s!"unsupported syntax: operator '{t.text}'"
      if ← eatPunct "<" then lhs := .binary .lt lhs (← parseAddExpr)
      else if ← eatPunct "<=" then lhs := .binary .le lhs (← parseAddExpr)
      else if ← eatPunct ">" then lhs := .binary .gt lhs (← parseAddExpr)
      else if ← eatPunct ">=" then lhs := .binary .ge lhs (← parseAddExpr)
      else if ← eatKw "in" then lhs := .binary .inOp lhs (← parseAddExpr)
      else if ← eatKw "instanceof" then lhs := .binary .instOf lhs (← parseAddExpr)
      else cont := false
    return lhs

  private partial def parseEqExpr : ParserM JsExpr := do
    let mut lhs ← parseRelExpr
    let mut cont := true
    while cont do
      if ← eatPunct "===" then lhs := .binary .seq lhs (← parseRelExpr)
      else if ← eatPunct "!==" then lhs := .binary .sne lhs (← parseRelExpr)
      else if ← eatPunct "==" then lhs := .binary .eq lhs (← parseRelExpr)
      else if ← eatPunct "!=" then lhs := .binary .ne lhs (← parseRelExpr)
      else cont := false
    return lhs

  private partial def parseAndExpr : ParserM JsExpr := do
    let mut lhs ← parseEqExpr
    while ← eatPunct "&&" do
      lhs := .logical .and lhs (← parseEqExpr)
    return lhs

  private partial def parseOrExpr : ParserM JsExpr := do
    let mut lhs ← parseAndExpr
    while ← eatPunct "||" do
      lhs := .logical .or lhs (← parseAndExpr)
    return lhs

  private partial def parseNullishExpr : ParserM JsExpr := do
    let mut lhs ← parseOrExpr
    while ← eatPunct "??" do
      lhs := .logical .coal lhs (← parseOrExpr)
    return lhs

  private partial def parseCondExpr : ParserM JsExpr := withDepth do
    let test ← parseNullishExpr
    if ← eatPunct "?" then
      let cons ← parseAssignExpr
      expectPunct ":"
      let alt ← parseAssignExpr
      return .cond test cons alt
    return test

  private partial def parseAssignExpr : ParserM JsExpr := withDepth do
    let t0 ← peek
    let t1 ← peekAt 1
    let t2 ← peekAt 2
    -- Async arrow function: `async () => ...` or `async x => ...`
    if t0.kind == .ident && t0.text == "async" && !t1.nl then
      if t1.kind == .punct && t1.text == "(" && (← isArrowParen 1) then
        let _ ← advance
        let (params, rest) ← parseParamList
        return ← parseArrowBody true params rest
      else if t1.kind == .ident && isBindingName t1.text && !t2.nl &&
          t2.kind == .punct && t2.text == "=>" then
        let _ ← advance
        let nameTok ← advance
        return ← parseArrowBody true #[{ pat := .pident nameTok.text, default := none }] none
    -- Sync arrow function: `() => ...` or `x => ...`
    if t0.kind == .punct && t0.text == "(" && (← isArrowParen 0) then
      let (params, rest) ← parseParamList
      return ← parseArrowBody false params rest
    if t0.kind == .ident && isBindingName t0.text && !t1.nl &&
        t1.kind == .punct && t1.text == "=>" then
      let nameTok ← advance
      return ← parseArrowBody false #[{ pat := .pident nameTok.text, default := none }] none
    -- Regular assignment / ternary expression
    let lhs ← parseCondExpr
    let nextTok ← peek
    if nextTok.kind == .punct && bitwisePuncts.contains nextTok.text then
      failAt nextTok s!"unsupported syntax: operator '{nextTok.text}'"
    match ← parseAssignOp? with
    | some op =>
        if !isAssignTarget lhs then
          failAt nextTok s!"invalid assignment target"
        let _ ← advance
        let rhs ← parseAssignExpr
        return .assign op lhs rhs
    | none => return lhs

  private partial def parseExpr : ParserM JsExpr := do
    let first ← parseAssignExpr
    if !(← checkPunct ",") then return first
    let mut exprs := #[first]
    while ← eatPunct "," do
      exprs := exprs.push (← parseAssignExpr)
    return .seq exprs

  private partial def parseDeclList (allowNoInit : Bool) : ParserM (Array Declarator) := do
    let mut decls : Array Declarator := #[]
    let mut first := true
    while first || (← eatPunct ",") do
      first := false
      let pat ← parsePat
      let init ←
        if ← eatPunct "=" then some <$> parseAssignExpr
        else if !allowNoInit then
          failHere "const declaration requires an initializer"
        else pure none
      decls := decls.push { pat, init }
    return decls

  private partial def parseDeclKind? : ParserM (Option DeclKind) := do
    let t ← peek
    if t.kind != .ident then return none
    match t.text with
    | "const" => return some .cns
    | "let" => return some .lts
    | "var" => return some .vr
    | _ => return none

  private partial def parseBlockBody : ParserM (Array Stmt) := withDepth do
    expectPunct "{"
    let mut stmts : Array Stmt := #[]
    while !(← checkPunct "}") do
      if ← atEof then failHere "unterminated block statement"
      stmts := stmts.push (← parseStmt)
    expectPunct "}"
    return stmts

  private partial def parseForStmt : ParserM Stmt := withDepth do
    expectPunct "("
    if ← eatPunct ";" then
      let cond ← if ← checkPunct ";" then pure none else some <$> parseExpr
      expectPunct ";"
      let update ← if ← checkPunct ")" then pure none else some <$> parseExpr
      expectPunct ")"
      let body ← parseStmt
      return .forS .noneI cond update body
    match ← parseDeclKind? with
    | some kind =>
        let _ ← advance
        let pat ← parsePat
        if ← eatKw "of" then
          let iter ← parseExpr
          expectPunct ")"
          let body ← parseStmt
          return .forOf (.decl kind pat) iter body
        else if ← eatKw "in" then
          let obj ← parseExpr
          expectPunct ")"
          let body ← parseStmt
          return .forIn (.decl kind pat) obj body
        else
          let init ←
            if ← eatPunct "=" then some <$> parseAssignExpr
            else if kind == .cns then failHere "const declaration requires an initializer"
            else pure none
          let mut decls := #[{ pat, init }]
          while ← eatPunct "," do
            let p2 ← parsePat
            let i2 ←
              if ← eatPunct "=" then some <$> parseAssignExpr
              else if kind == .cns then failHere "const declaration requires an initializer"
              else pure none
            decls := decls.push { pat := p2, init := i2 }
          expectPunct ";"
          let cond ← if ← checkPunct ";" then pure none else some <$> parseExpr
          expectPunct ";"
          let update ← if ← checkPunct ")" then pure none else some <$> parseExpr
          expectPunct ")"
          let body ← parseStmt
          return .forS (.decl kind decls) cond update body
    | none =>
        -- Check `for (x of expr)` / `for (x in expr)` vs classic `for (init; cond; update)`
        let saved ← get
        let targetRes ←
          try
            let e ← parseCallMemberExpr
            if ← eatKw "of" then
              pure (some (true, e))
            else if ← eatKw "in" then
              pure (some (false, e))
            else
              pure none
          catch _ => pure none
        match targetRes with
        | some (isOf, target) =>
            if !isAssignTarget target then
              failHere "invalid for-loop target"
            let rhs ← parseExpr
            expectPunct ")"
            let body ← parseStmt
            return if isOf then .forOf (.expr target) rhs body
                   else .forIn (.expr target) rhs body
        | none =>
            set saved
            let init ← parseExpr
            expectPunct ";"
            let cond ← if ← checkPunct ";" then pure none else some <$> parseExpr
            expectPunct ";"
            let update ← if ← checkPunct ")" then pure none else some <$> parseExpr
            expectPunct ")"
            let body ← parseStmt
            return .forS (.expr init) cond update body

  private partial def parseSwitchStmt : ParserM Stmt := withDepth do
    expectPunct "("
    let disc ← parseExpr
    expectPunct ")"
    expectPunct "{"
    let mut cases : Array SwitchCase := #[]
    while !(← checkPunct "}") do
      if ← atEof then failHere "unterminated switch statement"
      if ← eatKw "case" then
        let test ← parseExpr
        expectPunct ":"
        let mut body : Array Stmt := #[]
        while !(← checkKw "case") && !(← checkKw "default") && !(← checkPunct "}") do
          if ← atEof then failHere "unterminated switch case"
          body := body.push (← parseStmt)
        cases := cases.push (.case test body)
      else if ← eatKw "default" then
        expectPunct ":"
        let mut body : Array Stmt := #[]
        while !(← checkKw "case") && !(← checkKw "default") && !(← checkPunct "}") do
          if ← atEof then failHere "unterminated switch default"
          body := body.push (← parseStmt)
        cases := cases.push (.default body)
      else
        failHere "expected 'case' or 'default' in switch statement"
    expectPunct "}"
    return .switchS disc cases

  private partial def parseTryStmt : ParserM Stmt := withDepth do
    let body ← parseBlockBody
    let (catchBind, catchBody) ←
      if ← eatKw "catch" then
        let bind ←
          if ← eatPunct "(" then
            let p ← parsePat
            expectPunct ")"
            pure (.pat p)
          else
            pure .noneB
        let cb ← parseBlockBody
        pure (bind, some cb)
      else
        pure (.noneB, none)
    let finallyBody ←
      if ← eatKw "finally" then
        some <$> parseBlockBody
      else
        pure none
    if catchBody.isNone && finallyBody.isNone then
      failHere "try statement requires a catch or finally block"
    return .tryS body catchBind catchBody finallyBody

  private partial def parseStmt : ParserM Stmt := withDepth do
    let t ← peek
    if t.kind == .punct && t.text == ";" then
      let _ ← advance
      return .emptyS
    if t.kind == .punct && t.text == "{" then
      return .block (← parseBlockBody)
    if t.kind == .ident then
      if unsupportedKeywords.contains t.text then
        failAt t s!"unsupported syntax: '{t.text}'"
      match t.text with
      | "const" =>
          let _ ← advance
          let decls ← parseDeclList false
          expectSemi
          return .decl .cns decls
      | "let" =>
          let _ ← advance
          let decls ← parseDeclList true
          expectSemi
          return .decl .lts decls
      | "var" =>
          let _ ← advance
          let decls ← parseDeclList true
          expectSemi
          return .decl .vr decls
      | "function" =>
          let t1 ← peekAt 1
          if t1.kind == .punct && t1.text == "(" then
            let _ ← advance
            let fn ← parseFnTail false false
            let _ ← eatPunct ";"
            return .expr (.fn fn)
          else
            let _ ← advance
            let fn ← parseFnTail false true
            return .fnDecl fn
      | "async" =>
          let t1 ← peekAt 1
          if t1.kind == .ident && t1.text == "function" && !t1.nl then
            let t2 ← peekAt 2
            if t2.kind == .punct && t2.text == "(" then
              let _ ← advance
              let _ ← advance
              let fn ← parseFnTail true false
              let _ ← eatPunct ";"
              return .expr (.fn fn)
            else
              let _ ← advance
              let _ ← advance
              let fn ← parseFnTail true true
              return .fnDecl fn
          else
            let e ← parseExpr
            expectSemi
            return .expr e
      | "if" =>
          let _ ← advance
          expectPunct "("
          let cond ← parseExpr
          expectPunct ")"
          let thenB ← parseStmt
          let elseB ← if ← eatKw "else" then some <$> parseStmt else pure none
          return .ifS cond thenB elseB
      | "while" =>
          let _ ← advance
          expectPunct "("
          let cond ← parseExpr
          expectPunct ")"
          let body ← parseStmt
          return .whileS cond body
      | "do" =>
          let _ ← advance
          let body ← parseStmt
          if !(← eatKw "while") then failHere "expected 'while' after do body"
          expectPunct "("
          let cond ← parseExpr
          expectPunct ")"
          let _ ← eatPunct ";"
          return .doWhile body cond
      | "for" =>
          let _ ← advance
          parseForStmt
      | "switch" =>
          let _ ← advance
          parseSwitchStmt
      | "break" =>
          let _ ← advance
          expectSemi
          return .brk
      | "continue" =>
          let _ ← advance
          expectSemi
          return .cont
      | "return" =>
          let _ ← advance
          let nxt ← peek
          if nxt.kind == .eof || nxt.nl || (nxt.kind == .punct && (nxt.text == ";" || nxt.text == "}")) then
            let _ ← eatPunct ";"
            return .ret none
          let e ← parseExpr
          expectSemi
          return .ret (some e)
      | "throw" =>
          let _ ← advance
          let nxt ← peek
          if nxt.kind == .eof || nxt.nl || (nxt.kind == .punct && (nxt.text == ";" || nxt.text == "}")) then
            failAt nxt "illegal newline or missing expression after 'throw'"
          let e ← parseExpr
          expectSemi
          return .throwS e
      | "try" =>
          let _ ← advance
          parseTryStmt
      | _ =>
          let e ← parseExpr
          expectSemi
          return .expr e
    else
      let e ← parseExpr
      expectSemi
      return .expr e
end

/-- Parse a complete JavaScript program into a list of statements. -/
def parse (src : String) (maxParseDepth : Nat := 256) : Except String (Array Stmt) := do
  let toks ← lex src
  let act : ParserM (Array Stmt) := do
    let mut stmts : Array Stmt := #[]
    while !(← atEof) do
      stmts := stmts.push (← parseStmt)
    return stmts
  let (res, _) := (act.run { toks, pos := 0, depth := 0, maxDepth := maxParseDepth })
  res

end Flowshot.CodeMode.JsParser
