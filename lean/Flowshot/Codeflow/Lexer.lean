import Flowshot.Codeflow.Types

namespace Flowshot.Codeflow.Lexer

open Flowshot.Codeflow.Types

inductive TokenKind where
  | ident
  | str
  | num
  | punct
  | eof
  deriving Repr, BEq, Inhabited

structure SourceToken where
  kind : TokenKind
  value : String
  line : Nat
  col : Nat
  offset : Nat
  deriving Repr, BEq, Inhabited

structure LexerOptions where
  lineComments : List String := ["//"]
  blockComments : Bool := true
  nestedBlockComments : Bool := false
  allowHashComment : Bool := false
  dollarIdent : Bool := false
  rustRawStrings : Bool := false
  singleQuoteStrings : Bool := false
  backtickStrings : Bool := false
  tripleQuoteStrings : Bool := false
  tripleQuoteNoEscape : Bool := false
  deriving Repr, BEq, Inhabited

private def isIdentStart (c : Char) (dollarIdent : Bool) : Bool :=
  c.isAlpha || c == '_' || (dollarIdent && c == '$')

private def isIdentCont (c : Char) : Bool :=
  c.isAlpha || c.isDigit || c == '_'

private def isNumCont (c : Char) : Bool :=
  c.isDigit || c == '_' || c == '.' ||
  ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F') ||
  c == 'x' || c == 'X' || c == 'o' || c == 'O' || c == 'b' || c == 'B'

private def charsMatchAt (arr : Array Char) (idx : Nat) (pat : List Char) : Bool :=
  let rec go (i : Nat) : List Char → Bool
    | [] => true
    | c :: rest =>
        if h : i < arr.size then
          arr[i] == c && go (i + 1) rest
        else false
  go idx pat

private def sliceChars (arr : Array Char) (startIdx endIdx : Nat) : String :=
  Id.run do
    let bound := min endIdx arr.size
    let mut cs : Array Char := Array.mkEmpty (bound - startIdx)
    for k in [startIdx:bound] do
      if h : k < arr.size then
        cs := cs.push arr[k]
    return String.ofList cs.toList

/-- Deterministic, comment- and string-safe lexer for brace-based languages
    (TypeScript, JavaScript, Go, Java, Kotlin, Swift, Rust, PHP). -/
def lexBraceLanguage (source : String) (opts : LexerOptions := {}) : Array SourceToken :=
  Id.run do
    let arr := source.toList.toArray
    let len := arr.size
    let mut tokens : Array SourceToken := #[]
    let mut i : Nat := 0
    let mut line : Nat := 1
    let mut col : Nat := 1
    let advance := fun (idx ln cl : Nat) =>
      if h : idx < len then
        if arr[idx] == '\n' then (idx + 1, ln + 1, 1)
        else (idx + 1, ln, cl + 1)
      else (idx, ln, cl)
    let hasSlashSlash := opts.lineComments.contains "//"
    while i < len do
      let ch := arr[i]!
      -- Whitespace
      if ch == ' ' || ch == '\t' || ch == '\r' || ch == '\n' then
        let (ni, nl, nc) := advance i line col
        i := ni; line := nl; col := nc
      -- Line comment `//`
      else if hasSlashSlash && charsMatchAt arr i ['/', '/'] then
        while i < len && arr[i]! != '\n' do
          let (ni, nl, nc) := advance i line col
          i := ni; line := nl; col := nc
      -- Hash line comment `#` (PHP)
      else if opts.allowHashComment && ch == '#' then
        while i < len && arr[i]! != '\n' do
          let (ni, nl, nc) := advance i line col
          i := ni; line := nl; col := nc
      -- Block comment `/* ... */` (optionally nested for Rust/Kotlin/Swift)
      else if opts.blockComments && charsMatchAt arr i ['/', '*'] then
        let (i1, l1, c1) := advance i line col
        let (i2, l2, c2) := advance i1 l1 c1
        i := i2; line := l2; col := c2
        let mut depth : Nat := 1
        while i < len && depth > 0 do
          if opts.nestedBlockComments && charsMatchAt arr i ['/', '*'] then
            let (a1, b1, d1) := advance i line col
            let (a2, b2, d2) := advance a1 b1 d1
            i := a2; line := b2; col := d2
            depth := depth + 1
          else if charsMatchAt arr i ['*', '/'] then
            let (a1, b1, d1) := advance i line col
            let (a2, b2, d2) := advance a1 b1 d1
            i := a2; line := b2; col := d2
            depth := depth - 1
          else
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
      else
        let startLine := line
        let startCol := col
        let startOffset := i
        -- Triple-quoted strings `""" ... """` (Swift, Kotlin, Java)
        if opts.tripleQuoteStrings && charsMatchAt arr i ['"', '"', '"'] then
          for _ in [0:3] do
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          while i < len && !charsMatchAt arr i ['"', '"', '"'] do
            if !opts.tripleQuoteNoEscape && arr[i]! == '\\' then
              let (a1, b1, d1) := advance i line col
              let (a2, b2, d2) := advance a1 b1 d1
              i := a2; line := b2; col := d2
            else
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
          for _ in [0:3] do
            if i < len then
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Backtick strings (Go raw strings / JS template strings)
        else if opts.backtickStrings && ch == '`' then
          let (i1, l1, c1) := advance i line col
          i := i1; line := l1; col := c1
          while i < len && arr[i]! != '`' do
            if !opts.tripleQuoteNoEscape && arr[i]! == '\\' then
              let (a1, b1, d1) := advance i line col
              let (a2, b2, d2) := advance a1 b1 d1
              i := a2; line := b2; col := d2
            else
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
          if i < len then
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Rust raw string `r#"..."#`
        else if opts.rustRawStrings && ch == 'r' && i + 1 < len && (arr[i + 1]! == '#' || arr[i + 1]! == '"') then
          let mut probe := i + 1
          let mut hashes : Nat := 0
          while probe < len && arr[probe]! == '#' do
            hashes := hashes + 1
            probe := probe + 1
          if probe < len && arr[probe]! == '"' then
            let advanceTo := probe + 1
            while i < advanceTo do
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
            let closePat := '"' :: List.replicate hashes '#'
            while i < len && !charsMatchAt arr i closePat do
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
            for _ in [0:closePat.length] do
              if i < len then
                let (ni, nl, nc) := advance i line col
                i := ni; line := nl; col := nc
            tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
          else
            -- Regular identifier starting with `r`
            let (i1, l1, c1) := advance i line col
            i := i1; line := l1; col := c1
            while i < len && isIdentCont arr[i]! do
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
            tokens := tokens.push { kind := .ident, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Double-quoted strings
        else if ch == '"' then
          let (i1, l1, c1) := advance i line col
          i := i1; line := l1; col := c1
          while i < len && arr[i]! != '"' do
            if arr[i]! == '\\' then
              let (a1, b1, d1) := advance i line col
              let (a2, b2, d2) := advance a1 b1 d1
              i := a2; line := b2; col := d2
            else
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
          if i < len then
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Single-quoted strings (JS/TS/PHP) or char literals
        else if ch == '\'' && opts.singleQuoteStrings then
          let (i1, l1, c1) := advance i line col
          i := i1; line := l1; col := c1
          while i < len && arr[i]! != '\'' do
            if arr[i]! == '\\' then
              let (a1, b1, d1) := advance i line col
              let (a2, b2, d2) := advance a1 b1 d1
              i := a2; line := b2; col := d2
            else
              let (ni, nl, nc) := advance i line col
              i := ni; line := nl; col := nc
          if i < len then
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        else if ch == '\'' && i + 3 < len && arr[i + 1]! == '\\' && arr[i + 3]! == '\'' then
          for _ in [0:4] do
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        else if ch == '\'' && i + 2 < len && arr[i + 2]! == '\'' then
          for _ in [0:3] do
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .str, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Identifiers
        else if isIdentStart ch opts.dollarIdent then
          let (i1, l1, c1) := advance i line col
          i := i1; line := l1; col := c1
          while i < len && isIdentCont arr[i]! do
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .ident, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Numbers
        else if ch.isDigit then
          let (i1, l1, c1) := advance i line col
          i := i1; line := l1; col := c1
          while i < len && isNumCont arr[i]! do
            let (ni, nl, nc) := advance i line col
            i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .num, value := sliceChars arr startOffset i, line := startLine, col := startCol, offset := startOffset }
        -- Two-char operators
        else if i + 1 < len && (
            let two := sliceChars arr i (i + 2)
            two == "::" || two == "->" || two == "=>" || two == ":=" || two == "<-" ||
            two == "?." || two == "?:" || two == "==" || two == "!=" || two == "<=" ||
            two == ">=" || two == "&&" || two == "||" || two == "??" || two == "..") then
          let two := sliceChars arr i (i + 2)
          let (a1, b1, d1) := advance i line col
          let (a2, b2, d2) := advance a1 b1 d1
          i := a2; line := b2; col := d2
          tokens := tokens.push { kind := .punct, value := two, line := startLine, col := startCol, offset := startOffset }
        -- Single punctuation
        else
          let (ni, nl, nc) := advance i line col
          i := ni; line := nl; col := nc
          tokens := tokens.push { kind := .punct, value := String.singleton ch, line := startLine, col := startCol, offset := startOffset }
    tokens := tokens.push { kind := .eof, value := "", line, col, offset := len }
    return tokens

/-- Find the matching closing delimiter bounded by `limit` (clamped on unclosed input). -/
def findMatchingDelimiter (tokens : Array SourceToken) (openIndex : Nat)
    (openVal closeVal : String) (limit : Nat := tokens.size) : Nat :=
  Id.run do
    let bound := min limit tokens.size
    let mut depth : Nat := 0
    for i in [openIndex:bound] do
      let t := tokens[i]!
      if t.kind == .punct && t.value == openVal then
        depth := depth + 1
      else if t.kind == .punct && t.value == closeVal then
        depth := depth - 1
        if depth == 0 then
          return i
    return if bound > openIndex then bound - 1 else openIndex

/-- Skip a balanced generic `<...>` argument list, returning index after closing `>`. -/
def skipAngleBrackets (tokens : Array SourceToken) (openIndex : Nat)
    (limit : Nat := tokens.size) : Nat :=
  Id.run do
    let bound := min limit tokens.size
    if openIndex >= bound || tokens[openIndex]!.value != "<" then
      return openIndex
    let mut depth : Nat := 0
    for i in [openIndex:bound] do
      let v := tokens[i]!.value
      if v == "<" then depth := depth + 1
      else if v == ">" then
        depth := depth - 1
        if depth == 0 then return i + 1
    return openIndex + 1

def sliceTokensText (tokens : Array SourceToken) (startIdx endExclusive : Nat) : String :=
  Id.run do
    let bound := min endExclusive tokens.size
    let mut acc := ""
    let mut hasPrev := false
    let mut prevVal := ""
    for i in [startIdx:bound] do
      let tok := tokens[i]!
      if tok.kind == .eof then break
      let noSpace :=
        !hasPrev ||
        tok.value == "(" || tok.value == ")" || tok.value == "[" || tok.value == "]" ||
        tok.value == "," || tok.value == ";" || tok.value == "." || tok.value == "::" ||
        tok.value == "->" || tok.value == "?" ||
        prevVal == "(" || prevVal == "[" || prevVal == "." || prevVal == "::" ||
        prevVal == "->" || prevVal == "!" || prevVal == "&"
      acc := if noSpace then acc ++ tok.value else acc ++ " " ++ tok.value
      hasPrev := true
      prevVal := tok.value
    return acc.trimAscii.toString

def makeSpan (file : String) (tokens : Array SourceToken) (startIdx endIdx : Nat) : SourceSpan :=
  if tokens.isEmpty then
    { file, startLine := 1, startCol := 1, endLine := 1, endCol := 1 }
  else
    let sIdx := min startIdx (tokens.size - 1)
    let eIdx := min endIdx (tokens.size - 1)
    let first := tokens[sIdx]!
    let last := tokens[eIdx]!
    { file
    , startLine := first.line
    , startCol := first.col
    , endLine := max first.line last.line
    , endCol := last.col + last.value.length
    }

def stripStringQuotes (raw : String) : String :=
  if raw.length >= 2 &&
     ((raw.startsWith "\"" && raw.endsWith "\"") ||
      (raw.startsWith "'" && raw.endsWith "'") ||
      (raw.startsWith "`" && raw.endsWith "`")) then
    ((raw.drop 1).dropEnd 1).toString
  else raw

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

theorem lexBraceLanguage_deterministic {s₁ s₂ : String} {o₁ o₂ : LexerOptions}
    (hs : s₁ = s₂) (ho : o₁ = o₂) :
    lexBraceLanguage s₁ o₁ = lexBraceLanguage s₂ o₂ := by
  subst hs; subst ho; rfl

end Flowshot.Codeflow.Lexer
