import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Lexer

namespace Flowshot.Codeflow.Cfg

open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Lexer

structure SimpleCallRef where
  symbolId : Option String
  name : String
  deriving Repr, BEq, Inhabited

structure ResolvedBraceCall where
  call : Option SimpleCallRef
  isAwait : Bool
  deriving Repr, BEq, Inhabited

inductive GenericStmt where
  | simple (text : String) (span : SourceSpan) (call : Option SimpleCallRef) (isAwait : Bool)
  | ret (text : String) (span : SourceSpan) (call : Option SimpleCallRef)
  | thrw (text : String) (span : SourceSpan)
  | brk (text : String) (span : SourceSpan)
  | cont (text : String) (span : SourceSpan)
  | ifStmt (condition : String) (span : SourceSpan) (thenBranch elseBranch : List GenericStmt)
  | switchStmt (expression : String) (span : SourceSpan)
      (cases : List (String × Bool × List GenericStmt))
  | loopStmt (header : String) (span : SourceSpan) (body : List GenericStmt)
  | tryStmt (span : SourceSpan) (tryBody : List GenericStmt)
      (catchLabel : Option String) (catchSpan : Option SourceSpan) (catchBody : List GenericStmt)
      (finallySpan : Option SourceSpan) (finallyBody : List GenericStmt)
  deriving Repr, BEq, Inhabited

structure BraceCfgConfig where
  filePath : String
  switchKeywords : List String := ["switch"]
  loopKeywords : List String := ["for", "while"]
  tryKeywords : List String := ["try"]
  catchKeywords : List String := ["catch"]
  throwKeywords : List String := ["throw"]
  awaitKeywords : List String := ["await"]
  guardKeyword : Option String := none
  allowBracelessControl : Bool := false
  resolveCall : Array SourceToken → Nat → Nat → ResolvedBraceCall

private def stmtBoundaryKeywords : List String :=
  ["return", "throw", "break", "continue", "if", "for", "while", "switch", "when", "try"]

private def findNextBrace (tokens : Array SourceToken) (startIdx endIdx : Nat)
    (allowBraceless : Bool) : Option Nat :=
  Id.run do
    let bound := min endIdx tokens.size
    let startsWithParen := startIdx < bound && tokens[startIdx]!.value == "("
    let mut parenDepth : Nat := 0
    let mut bracketDepth : Nat := 0
    let mut closedHeaderParen := false
    for i in [startIdx:bound] do
      let tok := tokens[i]!
      if tok.kind == .punct then
        if tok.value == "(" then parenDepth := parenDepth + 1
        else if tok.value == ")" then
          parenDepth := parenDepth - 1
          if startsWithParen && parenDepth == 0 && bracketDepth == 0 then
            closedHeaderParen := true
        else if tok.value == "[" then bracketDepth := bracketDepth + 1
        else if tok.value == "]" then bracketDepth := bracketDepth - 1
        else if tok.value == "{" && parenDepth == 0 && bracketDepth == 0 then
          return some i
        else if tok.value == "}" && parenDepth == 0 && bracketDepth == 0 then
          return none
        else if allowBraceless && tok.value == ";" && parenDepth == 0 && bracketDepth == 0 then
          return none
      else if allowBraceless && parenDepth == 0 && bracketDepth == 0 &&
              tok.kind == .ident && stmtBoundaryKeywords.contains tok.value then
        return none
      else if allowBraceless && closedHeaderParen && parenDepth == 0 && bracketDepth == 0 &&
              tok.kind == .ident && tok.value != "else" && tok.value != "where" && tok.value != "throws" then
        return none
    return none

private def isExprContinuationNext (v : String) : Bool :=
  v == "." || v == "{" || v == ")" || v == "," || v == "?" || v == ":" ||
  v == "&&" || v == "||" || v == "|" || v == "else" || v == "->" || v == "=>" ||
  v == "/" || v == ">" || v == "+" || v == "-" || v == "??" ||
  v == "as" || v == "satisfies" || v == "["

private def findStatementEnd (tokens : Array SourceToken) (startIdx endIdx : Nat) : Nat :=
  Id.run do
    let bound := min endIdx tokens.size
    let startLine := if startIdx < bound then tokens[startIdx]!.line else 1
    let mut parenDepth : Nat := 0
    let mut bracketDepth : Nat := 0
    let mut braceDepth : Nat := 0
    for i in [startIdx:bound] do
      let tok := tokens[i]!
      if tok.kind == .punct then
        if tok.value == "(" then parenDepth := parenDepth + 1
        else if tok.value == ")" then parenDepth := parenDepth - 1
        else if tok.value == "[" then bracketDepth := bracketDepth + 1
        else if tok.value == "]" then bracketDepth := bracketDepth - 1
        else if tok.value == "{" then braceDepth := braceDepth + 1
        else if tok.value == "}" then
          if braceDepth == 0 then return i
          braceDepth := braceDepth - 1
          if braceDepth == 0 && parenDepth == 0 && bracketDepth == 0 then
            let continuesAfterBrace :=
              i + 1 < bound && isExprContinuationNext tokens[i + 1]!.value
            if !continuesAfterBrace then
              return i + 1
        else if tok.value == ";" && parenDepth == 0 && bracketDepth == 0 && braceDepth == 0 then
          return i + 1
      if i + 1 < bound && parenDepth == 0 && bracketDepth == 0 && braceDepth == 0 then
        let next := tokens[i + 1]!
        if next.line > tok.line && tok.line >= startLine &&
           tok.value != "." && tok.value != "," && tok.value != "+" && tok.value != "-" &&
           tok.value != "=" && tok.value != ":=" && tok.value != "&&" && tok.value != "||" &&
           tok.value != "?" && tok.value != ":" && tok.value != "??" && tok.value != "<" &&
           !isExprContinuationNext next.value then
          return i + 1
    return bound

private def stripOuterParens (s : String) : String :=
  let t := s.trimAscii.toString
  if t.startsWith "(" && t.endsWith ")" && t.length >= 2 then
    ((t.drop 1).dropEnd 1).toString.trimAscii.toString
  else t

/-- Bounded deterministic brace-language statement parser (Go, Java, Kotlin, Swift, Rust, PHP, TS/JS). -/
partial def parseBraceStatements (tokens : Array SourceToken) (rangeStart rangeEnd : Nat)
    (cfg : BraceCfgConfig) (depthFuel : Nat := 32) : List GenericStmt :=
  if depthFuel == 0 || rangeStart >= rangeEnd then []
  else Id.run do
    let bound := min rangeEnd tokens.size
    let mut stmts : Array GenericStmt := #[]
    let mut i := rangeStart
    while i < bound do
      let tok := tokens[i]!
      if tok.kind == .eof then break
      else if tok.kind == .punct && (tok.value == ";" || tok.value == "}") then
        i := i + 1
      -- Skip annotations/attributes `@Attr(...)`
      else if tok.kind == .punct && tok.value == "@" then
        i := i + 1
        if i < bound && tokens[i]!.kind == .ident then i := i + 1
        if i < bound && tokens[i]!.value == "(" then
          i := findMatchingDelimiter tokens i "(" ")" bound + 1
      -- Swift `guard <cond> else { <early-exit> }`
      else if cfg.guardKeyword == some tok.value && tok.kind == .ident then
        match findNextBrace tokens (i + 1) bound cfg.allowBracelessControl with
        | some openB =>
            let closeB := findMatchingDelimiter tokens openB "{" "}" bound
            let rawCond := sliceTokensText tokens (i + 1) openB
            let cond :=
              if rawCond.endsWith "else" then (rawCond.dropEnd 4).toString.trimAscii.toString
              else rawCond
            let elseBranch := parseBraceStatements tokens (openB + 1) closeB cfg (depthFuel - 1)
            stmts := stmts.push (.ifStmt (if cond.isEmpty then "guard" else cond)
              (makeSpan cfg.filePath tokens i closeB) [] elseBranch)
            i := closeB + 1
        | none =>
            let e := findStatementEnd tokens i bound
            let resolved := cfg.resolveCall tokens i e
            stmts := stmts.push (.simple (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))) resolved.call resolved.isAwait)
            i := max (i + 1) e
      -- `if` / `else if` / `else`
      else if tok.kind == .ident && tok.value == "if" then
        match findNextBrace tokens (i + 1) bound cfg.allowBracelessControl with
        | some openB =>
            let closeB := findMatchingDelimiter tokens openB "{" "}" bound
            let cond := stripOuterParens (sliceTokensText tokens (i + 1) openB)
            let thenBranch := parseBraceStatements tokens (openB + 1) closeB cfg (depthFuel - 1)
            let mut cur := closeB + 1
            let mut elseBranch : List GenericStmt := []
            if cur < bound && tokens[cur]!.kind == .ident && tokens[cur]!.value == "else" then
              cur := cur + 1
              if cur < bound && tokens[cur]!.kind == .ident && tokens[cur]!.value == "if" then
                match findNextBrace tokens (cur + 1) bound cfg.allowBracelessControl with
                | some nb =>
                    let mut chainEnd := findMatchingDelimiter tokens nb "{" "}" bound + 1
                    while chainEnd < bound && tokens[chainEnd]!.kind == .ident && tokens[chainEnd]!.value == "else" do
                      match findNextBrace tokens (chainEnd + 1) bound cfg.allowBracelessControl with
                      | some b => chainEnd := findMatchingDelimiter tokens b "{" "}" bound + 1
                      | none => break
                    let limitEnd := min chainEnd bound
                    elseBranch := parseBraceStatements tokens cur limitEnd cfg (depthFuel - 1)
                    cur := limitEnd
                | none =>
                    let se := findStatementEnd tokens cur bound
                    elseBranch := parseBraceStatements tokens cur se cfg (depthFuel - 1)
                    cur := se
              else if cur < bound && tokens[cur]!.value == "{" then
                let ec := findMatchingDelimiter tokens cur "{" "}" bound
                elseBranch := parseBraceStatements tokens (cur + 1) ec cfg (depthFuel - 1)
                cur := ec + 1
              else if cur < bound then
                let se := findStatementEnd tokens cur bound
                elseBranch := parseBraceStatements tokens cur se cfg (depthFuel - 1)
                cur := se
            stmts := stmts.push (.ifStmt (if cond.isEmpty then "condition" else cond)
              (makeSpan cfg.filePath tokens i (max i (cur - 1))) thenBranch elseBranch)
            i := max (i + 1) cur
        | none =>
            if cfg.allowBracelessControl && i + 1 < bound && tokens[i + 1]!.value == "(" then
              let closeCond := findMatchingDelimiter tokens (i + 1) "(" ")" bound
              let cond := sliceTokensText tokens (i + 2) closeCond
              let stmtStart := closeCond + 1
              let stmtEnd := findStatementEnd tokens stmtStart bound
              let thenBranch := parseBraceStatements tokens stmtStart stmtEnd cfg (depthFuel - 1)
              stmts := stmts.push (.ifStmt (if cond.isEmpty then "condition" else cond)
                (makeSpan cfg.filePath tokens i (max stmtStart (stmtEnd - 1))) thenBranch [])
              i := max (i + 1) stmtEnd
            else
              let e := findStatementEnd tokens i bound
              let resolved := cfg.resolveCall tokens i e
              stmts := stmts.push (.simple (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))) resolved.call resolved.isAwait)
              i := max (i + 1) e
      -- `switch` / `when` / `select` / `match`
      else if tok.kind == .ident && cfg.switchKeywords.contains tok.value then
        match findNextBrace tokens (i + 1) bound cfg.allowBracelessControl with
        | some openB =>
            let closeB := findMatchingDelimiter tokens openB "{" "}" bound
            let expr := stripOuterParens (sliceTokensText tokens (i + 1) openB)
            let mut cases : Array (String × Bool × List GenericStmt) := #[]
            let mut cur := openB + 1
            while cur < closeB do
              let ct := tokens[cur]!
              if ct.kind == .ident && (ct.value == "case" || ct.value == "default") then
                let isDef := ct.value == "default"
                let mut colonIdx := cur + 1
                while colonIdx < closeB && tokens[colonIdx]!.value != ":" && tokens[colonIdx]!.value != "->" && tokens[colonIdx]!.value != "=>" do
                  colonIdx := colonIdx + 1
                let label := if isDef then "default" else
                  let lbl := sliceTokensText tokens (cur + 1) colonIdx
                  if lbl.isEmpty then "case" else lbl
                let mut bodyEnd := colonIdx + 1
                let mut depth : Nat := 0
                while bodyEnd < closeB do
                  let bt := tokens[bodyEnd]!
                  if bt.value == "{" then depth := depth + 1
                  else if bt.value == "}" then depth := depth - 1
                  else if depth == 0 && bt.kind == .ident && (bt.value == "case" || bt.value == "default") then
                    break
                  bodyEnd := bodyEnd + 1
                cases := cases.push (label, isDef, parseBraceStatements tokens (colonIdx + 1) bodyEnd cfg (depthFuel - 1))
                cur := max (cur + 1) bodyEnd
              else
                -- Kotlin `when` (`expr -> ...`) or Rust `match` (`pat => ...`)
                let mut arrowIdx := cur
                let mut depth : Nat := 0
                while arrowIdx < closeB do
                  let bt := tokens[arrowIdx]!
                  if bt.value == "(" || bt.value == "{" then depth := depth + 1
                  else if bt.value == ")" || bt.value == "}" then depth := depth - 1
                  else if depth == 0 && (bt.value == "->" || bt.value == "=>") then break
                  else if depth == 0 && bt.line > ct.line then
                    arrowIdx := closeB
                    break
                  arrowIdx := arrowIdx + 1
                if arrowIdx < closeB && (tokens[arrowIdx]!.value == "->" || tokens[arrowIdx]!.value == "=>") then
                  let label := sliceTokensText tokens cur arrowIdx
                  let isDef := label == "else" || label == "_"
                  let afterA := arrowIdx + 1
                  if afterA < closeB && tokens[afterA]!.value == "{" then
                    let ac := findMatchingDelimiter tokens afterA "{" "}" closeB
                    cases := cases.push (if label.isEmpty then "arm" else label, isDef, parseBraceStatements tokens (afterA + 1) ac cfg (depthFuel - 1))
                    cur := max (cur + 1) (ac + 1)
                  else
                    let se := findStatementEnd tokens afterA closeB
                    cases := cases.push (if label.isEmpty then "arm" else label, isDef, parseBraceStatements tokens afterA se cfg (depthFuel - 1))
                    cur := max (cur + 1) se
                else
                  cur := cur + 1
            stmts := stmts.push (.switchStmt (if expr.isEmpty then tok.value else expr)
              (makeSpan cfg.filePath tokens i closeB) cases.toList)
            i := closeB + 1
        | none =>
            let e := findStatementEnd tokens i bound
            i := max (i + 1) e
      -- Loops (`for`, `while`, `loop`, `repeat`, `foreach`)
      else if tok.kind == .ident && cfg.loopKeywords.contains tok.value then
        match findNextBrace tokens (i + 1) bound cfg.allowBracelessControl with
        | some openB =>
            let closeB := findMatchingDelimiter tokens openB "{" "}" bound
            let header := sliceTokensText tokens i openB
            let body := parseBraceStatements tokens (openB + 1) closeB cfg (depthFuel - 1)
            stmts := stmts.push (.loopStmt (if header.isEmpty then tok.value else header)
              (makeSpan cfg.filePath tokens i closeB) body)
            i := closeB + 1
        | none =>
            let e := findStatementEnd tokens i bound
            i := max (i + 1) e
      -- `try` / Swift `do { ... } catch ...`
      else if tok.kind == .ident && cfg.tryKeywords.contains tok.value then
        match findNextBrace tokens (i + 1) bound cfg.allowBracelessControl with
        | some openB =>
            let closeB := findMatchingDelimiter tokens openB "{" "}" bound
            let tryBody := parseBraceStatements tokens (openB + 1) closeB cfg (depthFuel - 1)
            let mut cur := closeB + 1
            let mut catchBody : List GenericStmt := []
            let mut catchLabel : Option String := none
            let mut catchSpan : Option SourceSpan := none
            let mut finallyBody : List GenericStmt := []
            let mut finallySpan : Option SourceSpan := none
            while cur < bound && tokens[cur]!.kind == .ident && cfg.catchKeywords.contains tokens[cur]!.value do
              let cStart := cur
              match findNextBrace tokens (cur + 1) bound cfg.allowBracelessControl with
              | some cbOpen =>
                  let cbClose := findMatchingDelimiter tokens cbOpen "{" "}" bound
                  let lbl := sliceTokensText tokens cStart cbOpen
                  catchLabel := some (if lbl.isEmpty then "catch" else lbl)
                  catchSpan := some (makeSpan cfg.filePath tokens cStart cbClose)
                  catchBody := catchBody ++ parseBraceStatements tokens (cbOpen + 1) cbClose cfg (depthFuel - 1)
                  cur := cbClose + 1
              | none => break
            if cur < bound && tokens[cur]!.kind == .ident && tokens[cur]!.value == "finally" then
              let fStart := cur
              match findNextBrace tokens (cur + 1) bound cfg.allowBracelessControl with
              | some fOpen =>
                  let fClose := findMatchingDelimiter tokens fOpen "{" "}" bound
                  finallySpan := some (makeSpan cfg.filePath tokens fStart fClose)
                  finallyBody := parseBraceStatements tokens (fOpen + 1) fClose cfg (depthFuel - 1)
                  cur := fClose + 1
              | none => pure ()
            stmts := stmts.push (.tryStmt (makeSpan cfg.filePath tokens i (max i (cur - 1)))
              tryBody catchLabel catchSpan catchBody finallySpan finallyBody)
            i := max (i + 1) cur
        | none =>
            let e := findStatementEnd tokens i bound
            i := max (i + 1) e
      -- `return`
      else if tok.kind == .ident && tok.value == "return" then
        let e := findStatementEnd tokens i bound
        let resolved := cfg.resolveCall tokens (i + 1) e
        stmts := stmts.push (.ret (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))) resolved.call)
        i := max (i + 1) e
      -- `throw` / `panic`
      else if tok.kind == .ident && cfg.throwKeywords.contains tok.value then
        let e := findStatementEnd tokens i bound
        stmts := stmts.push (.thrw (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))))
        i := max (i + 1) e
      -- `break` / `continue`
      else if tok.kind == .ident && tok.value == "break" then
        let e := findStatementEnd tokens i bound
        stmts := stmts.push (.brk (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))))
        i := max (i + 1) e
      else if tok.kind == .ident && tok.value == "continue" then
        let e := findStatementEnd tokens i bound
        stmts := stmts.push (.cont (sliceTokensText tokens i e) (makeSpan cfg.filePath tokens i (max i (e - 1))))
        i := max (i + 1) e
      -- Simple statement
      else
        let e := findStatementEnd tokens i bound
        let text := sliceTokensText tokens i e
        let resolved := cfg.resolveCall tokens i e
        let hasAwait := resolved.isAwait || (cfg.awaitKeywords.any fun kw => (text.splitOn kw).length > 1)
        if !text.isEmpty then
          stmts := stmts.push (.simple text (makeSpan cfg.filePath tokens i (max i (e - 1))) resolved.call hasAwait)
        i := max (i + 1) e
    return stmts.toList

-- ============================================================================
-- Deterministic GenericStmt -> CfgGraph Builder
-- ============================================================================

private structure CfgBuilderState where
  symbolId : String
  nodes : Array CfgNode := #[]
  edges : Array CfgEdge := #[]
  exitId : String := ""

private def addNode (st : CfgBuilderState) (kind label : String)
    (span : Option SourceSpan := none) (detail : Option String := none)
    (call : Option SimpleCallRef := none) : String × CfgBuilderState :=
  let idx := st.nodes.size
  let id := "cfg:" ++ fnv1a64Hex (st.symbolId ++ ":" ++ toString idx ++ ":" ++ kind)
  let node : CfgNode :=
    { id, kind, label := compactText label 52
    , detail := detail.orElse (fun _ => some label)
    , calleeSymbolId := call.bind (·.symbolId)
    , calleeName := call.map (·.name)
    , span }
  (id, { st with nodes := st.nodes.push node })

private def addEdge (st : CfgBuilderState) (fromId toId : String)
    (label : Option String := none) (style : String := "solid") : CfgBuilderState :=
  let id := fromId ++ "->" ++ toId ++ ":" ++ toString st.edges.size
  let edge : CfgEdge := { id, fromId, toId, label := label.map (fun l => compactText l 24), style }
  { st with edges := st.edges.push edge }

private def connectLabeled (st : CfgBuilderState) (fromIds : List (String × Option String × String))
    (toId : String) : CfgBuilderState :=
  fromIds.foldl (fun acc (fid, lbl, sty) => addEdge acc fid toId lbl sty) st

private partial def lowerStmts (st : CfgBuilderState) (stmts : List GenericStmt)
    (incoming : List (String × Option String × String)) (loopHead? : Option String) :
    List (String × Option String × String) × CfgBuilderState :=
  stmts.foldl (fun (curIn, s) stmt =>
    match stmt with
      | .simple text sp call isAwait =>
          let kind := if isAwait then "await" else if call.isSome then "call" else "process"
          let (nid, s1) := addNode s kind text (some sp) (some text) call
          let s2 := connectLabeled s1 curIn nid
          (if curIn.isEmpty then [] else [(nid, none, "solid")], s2)
      | .ret text sp call =>
          let (nid, s1) := addNode s "return" text (some sp) (some text) call
          let s2 := connectLabeled s1 curIn nid
          let s3 := if curIn.isEmpty then s2 else addEdge s2 nid s2.exitId
          ([], s3)
      | .thrw text sp =>
          let (nid, s1) := addNode s "throw" text (some sp) (some text)
          let s2 := connectLabeled s1 curIn nid
          let s3 := if curIn.isEmpty then s2 else addEdge s2 nid s2.exitId (some "throw") "dashed"
          ([], s3)
      | .brk text sp =>
          let (nid, s1) := addNode s "process" text (some sp) (some text)
          let s2 := connectLabeled s1 curIn nid
          (if curIn.isEmpty then [] else [(nid, some "break", "solid")], s2)
      | .cont text sp =>
          let (nid, s1) := addNode s "process" text (some sp) (some text)
          let s2 := connectLabeled s1 curIn nid
          if curIn.isEmpty then ([], s2)
          else match loopHead? with
            | some lh => ([], addEdge s2 nid lh (some "continue") "dashed")
            | none => ([(nid, none, "solid")], s2)
      | .ifStmt cond sp thenB elseB =>
          let (cid, s1) := addNode s "decision" (cond ++ "?") (some sp) (some cond)
          let s2 := connectLabeled s1 curIn cid
          if curIn.isEmpty then
            let (_, s3) := lowerStmts s2 thenB [] loopHead?
            let (_, s4) := lowerStmts s3 elseB [] loopHead?
            ([], s4)
          else
            let (tExits, s3) :=
              if thenB.isEmpty then ([(cid, some "true", "solid")], s2)
              else lowerStmts s2 thenB [(cid, some "true", "solid")] loopHead?
            let (eExits, s4) :=
              if elseB.isEmpty then ([(cid, some "false", "solid")], s3)
              else lowerStmts s3 elseB [(cid, some "false", "solid")] loopHead?
            (tExits ++ eExits, s4)
      | .switchStmt expr sp cases =>
          let (sid, s1) := addNode s "switch" ("switch " ++ expr) (some sp) (some expr)
          let s2 := connectLabeled s1 curIn sid
          if curIn.isEmpty then
            let s3 := cases.foldl (fun st' (_, _, body) => (lowerStmts st' body [] loopHead?).2) s2
            ([], s3)
          else
            let (allExits, hasDef, s3) := cases.foldl (fun (exAcc, seenDef, st') (lbl, isDef, body) =>
              let caseLbl := if isDef then "default" else lbl
              let (ce, st'') :=
                if body.isEmpty then ([(sid, some caseLbl, "solid")], st')
                else lowerStmts st' body [(sid, some caseLbl, "solid")] loopHead?
              (exAcc ++ ce, seenDef || isDef, st'')) ([], false, s2)
            (if hasDef then allExits else (sid, some "default", "solid") :: allExits, s3)
      | .loopStmt header sp body =>
          let (lid, s1) := addNode s "loop" header (some sp) (some header)
          let s2 := connectLabeled s1 curIn lid
          if curIn.isEmpty then
            let (_, s3) := lowerStmts s2 body [] (some lid)
            ([], s3)
          else
            let (bExits, s3) := lowerStmts s2 body [(lid, some "loop", "solid")] (some lid)
            let s4 := bExits.foldl (fun acc (fid, _, _) => addEdge acc fid lid (some "next") "dashed") s3
            ([(lid, some "done", "solid")], s4)
      | .tryStmt sp tryB catchLbl catchSp catchB finSp finB =>
          let (tid, s1) := addNode s "try" "try" (some sp)
          let s2 := connectLabeled s1 curIn tid
          if curIn.isEmpty then
            let (_, s3) := lowerStmts s2 tryB [] loopHead?
            let (_, s4) := lowerStmts s3 catchB [] loopHead?
            let (_, s5) := lowerStmts s4 finB [] loopHead?
            ([], s5)
          else
            let (tryExits, s3) := lowerStmts s2 tryB [(tid, none, "solid")] loopHead?
            let (catchExits, s4) :=
              if catchB.isEmpty && catchLbl.isNone then ([], s3)
              else
                let (cid, st1) := addNode s3 "catch" (catchLbl.getD "catch") catchSp
                let st2 := addEdge st1 tid cid (some "error") "dashed"
                lowerStmts st2 catchB [(cid, none, "solid")] loopHead?
            let combined := tryExits ++ catchExits
            if finB.isEmpty then (combined, s4)
            else
              let (fid, st1) := addNode s4 "finally" "finally" finSp
              -- `finally` always executes even when all `try`/`catch` branches return or throw
              let finIncoming := if combined.isEmpty then [(tid, some "finally", "dashed")] else combined
              let st2 := connectLabeled st1 finIncoming fid
              let (finExits, st3) := lowerStmts st2 finB [(fid, none, "solid")] loopHead?
              (if combined.isEmpty then [] else finExits, st3)) (incoming, st)

/-- Build a complete deterministic `CfgGraph` from parsed `GenericStmt`s. -/
def buildGenericCfg (symbolId qualifiedName : String) (parameters : List String)
    (statements : List GenericStmt) (span : SourceSpan) : CfgGraph :=
  let paramSig := if parameters.isEmpty then "()" else "(" ++ String.intercalate ", " parameters ++ ")"
  let exitId := "cfg:" ++ fnv1a64Hex (symbolId ++ ":exit")
  let initSt : CfgBuilderState := { symbolId, exitId }
  let (entryId, st1) := addNode initSt "entry" ("Start " ++ qualifiedName ++ paramSig) (some span)
  let (dangling, st2) := lowerStmts st1 statements [(entryId, none, "solid")] none
  let exitNode : CfgNode := { id := exitId, kind := "exit", label := "End", span := some span }
  let st3 := { st2 with nodes := st2.nodes.push exitNode }
  let st4 := connectLabeled st3 dangling exitId
  { entryNodeId := entryId, exitNodeId := exitId, nodes := st4.nodes.toList, edges := st4.edges.toList }

end Flowshot.Codeflow.Cfg
