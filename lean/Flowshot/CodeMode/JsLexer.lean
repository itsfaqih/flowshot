/-
Tokenizer for the Flowshot Code Mode JavaScript subset.

Produces an array of tokens with 1-based line/column positions and a
"newline before" flag used for automatic semicolon insertion.
Template literals are scanned here: literal chunks are escape-decoded and
`${...}` holes keep their raw source (and start line/col), which the parser
re-lexes and parses recursively.
-/

namespace Flowshot.CodeMode.JsLexer

/-- A chunk of a template literal: literal text or a raw `${...}` hole. -/
inductive TplPart where
  | lit (s : String)
  | hole (src : String) (line : Nat) (col : Nat)
  deriving Repr, Inhabited

/-- Token kinds. `text` holds the decoded value for strings, raw spelling
for numbers, and the operator spelling for punctuation. -/
inductive TokKind where
  | ident
  | num
  | str
  | template
  | punct
  | eof
  deriving Repr, Inhabited, BEq

/-- A source token with 1-based position information. -/
structure Tok where
  kind : TokKind
  text : String
  line : Nat := 1
  col : Nat := 1
  nl : Bool := false
  parts : Array TplPart := #[]
  deriving Repr, Inhabited

def isIdentStart (c : Char) : Bool :=
  c.isAlpha || c == '_' || c == '$'

def isIdentCont (c : Char) : Bool :=
  c.isAlpha || c.isDigit || c == '_' || c == '$'

def isDigit (c : Char) : Bool := '0' ≤ c && c ≤ '9'

def isHexDigit (c : Char) : Bool :=
  isDigit c || ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F')

def isOctDigit (c : Char) : Bool := '0' ≤ c && c ≤ '7'

def isBinDigit (c : Char) : Bool := c == '0' || c == '1'

def digitVal (c : Char) : Nat :=
  if isDigit c then c.toNat - '0'.toNat
  else if 'a' ≤ c && c ≤ 'f' then c.toNat - 'a'.toNat + 10
  else if 'A' ≤ c && c ≤ 'F' then c.toNat - 'A'.toNat + 10
  else 0

/-- Advance `(line, col)` over a single character. -/
private def stepPos (line col : Nat) (c : Char) : Nat × Nat :=
  if c == '\n' then (line + 1, 1) else (line, col + 1)

/-- Advance `(line, col)` over a slice `arr[start..stop)`. -/
private def advancePosRange (arr : Array Char) (start stop line col : Nat) : Nat × Nat × Bool :=
  Id.run do
    let mut ln := line
    let mut cl := col
    let mut sawNl := false
    let bound := min stop arr.size
    for k in [start:bound] do
      let c := arr[k]!
      if c == '\n' then
        ln := ln + 1
        cl := 1
        sawNl := true
      else
        cl := cl + 1
    return (ln, cl, sawNl)

/-- Multi-character operator spellings, longest first. Bitwise and shift
spellings are included so they lex as single tokens and the parser can
reject them with a clear diagnostic. -/
private def multiPuncts : Array String :=
  #[">>>=", ">>>", "<<=", ">>=", "??=", "&&=", "||=", "...", "===", "!==", "**=",
    "?.", "=>", "++", "--", "**", "&&", "||", "??", "==", "!=", "<=", ">=",
    "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "<<", ">>",
    "+", "-", "*", "/", "%", "<", ">", "=", "!", "?", ":", ";", ",", ".",
    "(", ")", "[", "]", "{", "}", "&", "|", "^", "~"]

private def matchPunct (arr : Array Char) (i n : Nat) : Option String :=
  multiPuncts.find? fun p =>
    let cs := p.toList
    if i + cs.length > n then false
    else
      let rec go (j : Nat) (rest : List Char) : Bool :=
        match rest with
        | [] => true
        | c :: tl => arr[i + j]? == some c && go (j + 1) tl
      go 0 cs

/-- Result of decoding one escape sequence: a character to append, or
nothing (line continuation). -/
private inductive EscRes where
  | ch (c : Char)
  | skip

private def natToSafeChar (v : Nat) : Except String Char :=
  if v ≤ 0x10FFFF && !(0xD800 ≤ v && v ≤ 0xDFFF) then
    .ok (Char.ofNat v)
  else
    .error s!"invalid Unicode escape code point U+{String.ofList (Nat.toDigits 16 v)}"

/-- Decode the escape sequence whose backslash is at `i`. Returns the
result and the index just after the sequence. -/
private partial def decodeEscape (arr : Array Char) (i : Nat) : Except String (EscRes × Nat) :=
  match arr[i + 1]? with
  | none => .error "unterminated escape sequence"
  | some 'n' => .ok (.ch '\n', i + 2)
  | some 'r' => .ok (.ch '\r', i + 2)
  | some 't' => .ok (.ch '\t', i + 2)
  | some 'b' => .ok (.ch (Char.ofNat 8), i + 2)
  | some 'f' => .ok (.ch (Char.ofNat 12), i + 2)
  | some 'v' => .ok (.ch (Char.ofNat 11), i + 2)
  | some '0' => .ok (.ch (Char.ofNat 0), i + 2)
  | some '\\' => .ok (.ch '\\', i + 2)
  | some '\'' => .ok (.ch '\'', i + 2)
  | some '"' => .ok (.ch '"', i + 2)
  | some '`' => .ok (.ch '`', i + 2)
  | some '$' => .ok (.ch '$', i + 2)
  | some '\n' => .ok (.skip, i + 2)
  | some '\r' => .ok (.skip, if arr[i + 2]? == some '\n' then i + 3 else i + 2)
  | some 'u' =>
      if arr[i + 2]? == some '{' then
        let rec scanBrace (j acc count : Nat) : Except String (Nat × Nat) :=
          match arr[j]? with
          | none => .error "unterminated \\u{...} escape"
          | some '}' =>
              if count == 0 then .error "empty \\u{} escape"
              else .ok (acc, j + 1)
          | some c =>
              if isHexDigit c then
                let nextAcc := acc * 16 + digitVal c
                if nextAcc > 0x10FFFF then .error "\\u{...} escape out of range"
                else scanBrace (j + 1) nextAcc (count + 1)
              else .error "invalid \\u{...} escape: expected hex digit"
        match scanBrace (i + 3) 0 0 with
        | .error e => .error e
        | .ok (v, j') => (natToSafeChar v).map fun c => (.ch c, j')
      else
        let rec hex4 (j acc : Nat) : Except String Nat :=
          if j = 4 then .ok acc
          else
            match arr[i + 2 + j]? with
            | none => .error "unterminated \\u escape"
            | some c =>
                if isHexDigit c then hex4 (j + 1) (acc * 16 + digitVal c)
                else .error "invalid \\u escape: expected 4 hex digits"
        match hex4 0 0 with
        | .error e => .error e
        | .ok v => (natToSafeChar v).map fun c => (.ch c, i + 6)
  | some 'x' =>
      let rec hex2 (j acc : Nat) : Except String Nat :=
        if j = 2 then .ok acc
        else
          match arr[i + 2 + j]? with
          | none => .error "unterminated \\x escape"
          | some c =>
              if isHexDigit c then hex2 (j + 1) (acc * 16 + digitVal c)
              else .error "invalid \\x escape: expected 2 hex digits"
      hex2 0 0 |>.map fun v => (.ch (Char.ofNat v), i + 4)
  | some c => .ok (.ch c, i + 2)

/-- Scan a quoted string starting at the opening quote at `i`. Returns the
decoded text, the next index, and the updated `(line, col)`. -/
private partial def scanString (arr : Array Char) (i line col : Nat) :
    Except String (String × Nat × Nat × Nat) :=
  let quote := arr.getD i '"'
  let rec go (j ln cl : Nat) (acc : String) : Except String (String × Nat × Nat × Nat) :=
    match arr[j]? with
    | none => .error s!"{line}:{col}: unterminated string literal"
    | some c =>
        if c == quote then .ok (acc, j + 1, ln, cl + 1)
        else if c == '\\' then
          match decodeEscape arr j with
          | .error e => .error s!"{ln}:{cl}: {e}"
          | .ok (.ch ch, j') =>
              let (ln', cl', _) := advancePosRange arr j j' ln cl
              go j' ln' cl' (acc.push ch)
          | .ok (.skip, j') =>
              let (ln', cl', _) := advancePosRange arr j j' ln cl
              go j' ln' cl' acc
        else if c == '\n' || c == '\r' then
          .error s!"{line}:{col}: unterminated string literal (newline in string)"
        else
          go (j + 1) ln (cl + 1) (acc.push c)
  go (i + 1) line (col + 1) ""

private partial def skipToNlFast (arr : Array Char) (i : Nat) : Nat :=
  match arr[i]? with
  | none => i
  | some '\n' => i
  | some _ => skipToNlFast arr (i + 1)

private partial def skipBlockFast (arr : Array Char) (i line col : Nat) :
    Except String Nat :=
  match arr[i]? with
  | none => .error s!"{line}:{col}: unterminated block comment"
  | some '*' =>
      if arr[i + 1]? == some '/' then .ok (i + 2)
      else skipBlockFast arr (i + 1) line col
  | some _ => skipBlockFast arr (i + 1) line col

mutual
  /-- Scan a template literal after its opening backtick at `i - 1`.
  Returns the decoded parts, the index just after the closing backtick,
  and updated `(line, col)`. -/
  private partial def scanTemplate (arr : Array Char) (i line col startLine startCol : Nat) :
      Except String (Array TplPart × Nat × Nat × Nat) :=
    go i line col "" #[]
  where go (j ln cl : Nat) (acc : String) (parts : Array TplPart) :
      Except String (Array TplPart × Nat × Nat × Nat) :=
    match arr[j]? with
    | none => .error s!"{startLine}:{startCol}: unterminated template literal"
    | some '`' => .ok (parts.push (.lit acc), j + 1, ln, cl + 1)
    | some '\\' =>
        match decodeEscape arr j with
        | .error e => .error s!"{ln}:{cl}: {e}"
        | .ok (.ch c, j') =>
            let (ln', cl', _) := advancePosRange arr j j' ln cl
            go j' ln' cl' (acc.push c) parts
        | .ok (.skip, j') =>
            let (ln', cl', _) := advancePosRange arr j j' ln cl
            go j' ln' cl' acc parts
    | some '$' =>
        if arr[j + 1]? == some '{' then
          let hs := j + 2
          let hLine := ln
          let hCol := cl + 2
          match skipHole arr hs hLine hCol 1 with
          | .error e => .error e
          | .ok (close, cLine, cCol) =>
              let hole := String.ofList (arr.extract hs close).toList
              let (nl', nc') := (cLine, cCol + 1)
              go (close + 1) nl' nc' "" ((parts.push (.lit acc)).push (.hole hole hLine hCol))
        else
          go (j + 1) ln (cl + 1) (acc.push '$') parts
    | some c =>
        let (ln', cl') := stepPos ln cl c
        go (j + 1) ln' cl' (acc.push c) parts

  /-- Skip a `${...}` hole, returning `(closeIdx, line, col)` of the matching `}`. -/
  private partial def skipHole (arr : Array Char) (i line col depth : Nat) :
      Except String (Nat × Nat × Nat) :=
    match arr[i]? with
    | none => .error s!"{line}:{col}: unterminated template literal (unclosed $\{)"
    | some '`' =>
        scanTemplate arr (i + 1) line (col + 1) line col >>= fun (_, j, ln, cl) =>
          skipHole arr j ln cl depth
    | some '\\' =>
        match arr[i + 1]? with
        | none => .error s!"{line}:{col}: unterminated template literal"
        | some c =>
            let (ln', cl') := stepPos line (col + 1) c
            skipHole arr (i + 2) ln' cl' depth
    | some '{' => skipHole arr (i + 1) line (col + 1) (depth + 1)
    | some '}' =>
        if depth = 1 then .ok (i, line, col)
        else skipHole arr (i + 1) line (col + 1) (depth - 1)
    | some '\'' => skipQuoted arr '\'' (i + 1) line (col + 1) line col >>= fun (j, ln, cl) =>
        skipHole arr j ln cl depth
    | some '"' => skipQuoted arr '"' (i + 1) line (col + 1) line col >>= fun (j, ln, cl) =>
        skipHole arr j ln cl depth
    | some '/' =>
        if arr[i + 1]? == some '/' then
          let j := skipToNlFast arr (i + 2)
          let (ln, cl, _) := advancePosRange arr i j line col
          skipHole arr j ln cl depth
        else if arr[i + 1]? == some '*' then
          skipBlockFast arr (i + 2) line col >>= fun j =>
            let (ln, cl, _) := advancePosRange arr i j line col
            skipHole arr j ln cl depth
        else
          skipHole arr (i + 1) line (col + 1) depth
    | some c =>
        let (ln', cl') := stepPos line col c
        skipHole arr (i + 1) ln' cl' depth

  private partial def skipQuoted (arr : Array Char) (q : Char) (i line col startLine startCol : Nat) :
      Except String (Nat × Nat × Nat) :=
    match arr[i]? with
    | none => .error s!"{startLine}:{startCol}: unterminated string literal"
    | some '\\' =>
        match arr[i + 1]? with
        | none => .error s!"{startLine}:{startCol}: unterminated string literal"
        | some c =>
            let (ln', cl') := stepPos line (col + 1) c
            skipQuoted arr q (i + 2) ln' cl' startLine startCol
    | some c =>
        if c == q then .ok (i + 1, line, col + 1)
        else
          let (ln', cl') := stepPos line col c
          skipQuoted arr q (i + 1) ln' cl' startLine startCol
end

/-- Whether a `/` immediately after `prev` begins a regex literal rather than division. -/
private def slashStartsRegex (prev : Option Tok) : Bool :=
  match prev with
  | none => true
  | some t =>
      match t.kind with
      | .num | .str | .template | .eof => false
      | .ident =>
          t.text == "return" || t.text == "throw" || t.text == "case" ||
          t.text == "in" || t.text == "instanceof" || t.text == "typeof" ||
          t.text == "void" || t.text == "new" || t.text == "delete" ||
          t.text == "else" || t.text == "do" || t.text == "of" ||
          t.text == "await" || t.text == "yield"
      | .punct =>
          t.text != ")" && t.text != "]" && t.text != "}" &&
          t.text != "++" && t.text != "--"

/-- Parse a JavaScript numeric literal (hex/octal/binary/decimal/scientific,
ignoring `_` separators) into a `Float`. -/
def parseNumber (raw : String) : Float :=
  let cleaned := raw.replace "_" ""
  let cs := cleaned.toList
  match cs with
  | '0' :: 'x' :: rest | '0' :: 'X' :: rest =>
      let n := rest.foldl (fun acc c => if isHexDigit c then acc * 16 + digitVal c else acc) 0
      n.toFloat
  | '0' :: 'o' :: rest | '0' :: 'O' :: rest =>
      let n := rest.foldl (fun acc c => if isOctDigit c then acc * 8 + digitVal c else acc) 0
      n.toFloat
  | '0' :: 'b' :: rest | '0' :: 'B' :: rest =>
      let n := rest.foldl (fun acc c => if isBinDigit c then acc * 2 + digitVal c else acc) 0
      n.toFloat
  | _ =>
      Id.run do
        let arr := cs.toArray
        let n := arr.size
        let mut i := 0
        let mut neg := false
        if i < n && arr[i]! == '-' then neg := true; i := i + 1
        else if i < n && arr[i]! == '+' then i := i + 1
        let mut mant : Nat := 0
        let mut fracDigits : Nat := 0
        let mut sawDot := false
        let mut sawDigit := false
        while i < n && (isDigit arr[i]! || (!sawDot && arr[i]! == '.')) do
          let c := arr[i]!
          if c == '.' then
            sawDot := true
          else
            sawDigit := true
            mant := mant * 10 + digitVal c
            if sawDot then fracDigits := fracDigits + 1
          i := i + 1
        if !sawDigit then return (0.0 / 0.0 : Float)
        let mut exp : Int := 0
        if i < n && (arr[i]! == 'e' || arr[i]! == 'E') then
          i := i + 1
          let mut expNeg := false
          if i < n && arr[i]! == '-' then expNeg := true; i := i + 1
          else if i < n && arr[i]! == '+' then i := i + 1
          let mut expMag : Nat := 0
          while i < n && isDigit arr[i]! do
            expMag := expMag * 10 + digitVal arr[i]!
            i := i + 1
          exp := if expNeg then -Int.ofNat expMag else Int.ofNat expMag
        let netExp : Int := exp - Int.ofNat fracDigits
        let f :=
          if netExp ≥ 0 then Float.ofScientific mant false netExp.toNat
          else Float.ofScientific mant true (-netExp).toNat
        return if neg then -f else f

/-- Tokenize a script starting at `(startLine, startCol)`.
Returns tokens terminated by an `eof` token. -/
def lexFrom (src : String) (startLine : Nat := 1) (startCol : Nat := 1) :
    Except String (Array Tok) := do
  let arr := src.toList.toArray
  let n := arr.size
  let mut toks : Array Tok := #[]
  let mut i : Nat := 0
  let mut line : Nat := startLine
  let mut col : Nat := startCol
  let mut nl : Bool := false
  while i < n do
    let ch := arr[i]!
    -- whitespace
    if ch == ' ' || ch == '\t' || ch == '\r' then
      i := i + 1; col := col + 1
    else if ch == '\n' then
      i := i + 1; line := line + 1; col := 1; nl := true
    -- comments
    else if ch == '/' && arr[i + 1]? == some '/' then
      i := skipToNlFast arr (i + 2)
    else if ch == '/' && arr[i + 1]? == some '*' then
      let j ← skipBlockFast arr (i + 2) line col
      let (ln', cl', sawNl) := advancePosRange arr i j line col
      line := ln'; col := cl'
      if sawNl then nl := true
      i := j
    -- reject regex literals explicitly when `/` cannot be division
    else if ch == '/' && arr[i + 1]? != some '=' && slashStartsRegex toks.back? then
      throw s!"{line}:{col}: unsupported syntax: regular expression literal"
    -- strings
    else if ch == '\'' || ch == '"' then
      let (s, j, ln', cl') ← scanString arr i line col
      toks := toks.push { kind := .str, text := s, line, col, nl }
      nl := false; line := ln'; col := cl'; i := j
    -- template literals
    else if ch == '`' then
      let (parts, j, ln', cl') ← scanTemplate arr (i + 1) line (col + 1) line col
      toks := toks.push { kind := .template, text := "", line, col, nl, parts }
      nl := false; line := ln'; col := cl'; i := j
    -- numbers
    else if isDigit ch || (ch == '.' && isDigit (arr[i + 1]?.getD 'x')) then
      let start := i
      let mut j := i
      if ch == '0' && (arr[i + 1]? == some 'x' || arr[i + 1]? == some 'X') then
        j := i + 2
        let mut digits := 0
        while j < n && (isHexDigit arr[j]! || arr[j]! == '_') do
          if isHexDigit arr[j]! then digits := digits + 1
          j := j + 1
        if digits == 0 then
          throw s!"{line}:{col}: invalid hexadecimal numeric literal"
      else if ch == '0' && (arr[i + 1]? == some 'o' || arr[i + 1]? == some 'O') then
        j := i + 2
        let mut digits := 0
        while j < n && (isOctDigit arr[j]! || arr[j]! == '_') do
          if isOctDigit arr[j]! then digits := digits + 1
          j := j + 1
        if digits == 0 then
          throw s!"{line}:{col}: invalid octal numeric literal"
      else if ch == '0' && (arr[i + 1]? == some 'b' || arr[i + 1]? == some 'B') then
        j := i + 2
        let mut digits := 0
        while j < n && (isBinDigit arr[j]! || arr[j]! == '_') do
          if isBinDigit arr[j]! then digits := digits + 1
          j := j + 1
        if digits == 0 then
          throw s!"{line}:{col}: invalid binary numeric literal"
      else
        while j < n && (isDigit arr[j]! || arr[j]! == '_') do j := j + 1
        if j < n && arr[j]! == '.' && arr[j + 1]? != some '.' then
          j := j + 1
          while j < n && (isDigit arr[j]! || arr[j]! == '_') do j := j + 1
        if j < n && (arr[j]! == 'e' || arr[j]! == 'E') then
          let mut k := j + 1
          if k < n && (arr[k]! == '+' || arr[k]! == '-') then k := k + 1
          let mut expDigits := 0
          while k < n && (isDigit arr[k]! || arr[k]! == '_') do
            if isDigit arr[k]! then expDigits := expDigits + 1
            k := k + 1
          if expDigits == 0 then
            throw s!"{line}:{col}: invalid exponent in numeric literal"
          j := k
      let text := String.ofList (arr.extract start j).toList
      toks := toks.push { kind := .num, text, line, col, nl }
      nl := false
      col := col + (j - i)
      i := j
    -- identifiers and keywords
    else if isIdentStart ch then
      let mut j := i
      while j < n && isIdentCont arr[j]! do j := j + 1
      let text := String.ofList (arr.extract i j).toList
      toks := toks.push { kind := .ident, text, line, col, nl }
      nl := false
      col := col + (j - i)
      i := j
    -- punctuation
    else
      match matchPunct arr i n with
      | none => throw s!"{line}:{col}: unexpected character '{ch}'"
      | some p =>
          toks := toks.push { kind := .punct, text := p, line, col, nl }
          nl := false
          let len := p.length
          col := col + len
          i := i + len
  toks := toks.push { kind := .eof, text := "", line, col, nl }
  return toks

/-- Tokenize a script from line 1, column 1. -/
def lex (src : String) : Except String (Array Tok) :=
  lexFrom src 1 1

end Flowshot.CodeMode.JsLexer
