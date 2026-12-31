import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Lexer
import Flowshot.Codeflow.Cfg

namespace Flowshot.Codeflow.Analyzers.Systems

open Flowshot.Tree (dedupSorted)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Lexer
open Flowshot.Codeflow.Cfg

-- ============================================================================
-- Go Analyzer (`.go`)
-- ============================================================================

private def goStdlibRoots : List String :=
  [ "bufio", "bytes", "context", "crypto", "database", "embed", "encoding", "errors"
  , "expvar", "flag", "fmt", "hash", "html", "http", "image", "io", "iter", "log"
  , "maps", "math", "mime", "net", "os", "path", "plugin", "reflect", "regexp"
  , "runtime", "slices", "sort", "strconv", "strings", "sync", "syscall", "testing"
  , "text", "time", "unicode", "unsafe" ]

private def isGoExported (name : String) : Bool :=
  match name.toList with
  | c :: _ => c.isUpper
  | [] => false

private structure GoDraft where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  parentSymbolId : Option String
  receiverType : Option String
  parameters : List String
  returnType : Option String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool

private structure ParsedGoFile where
  path : String
  dir : String
  moduleId : String
  lineCount : Nat
  tokens : Array SourceToken
  imports : List ModuleImport
  exports : List ModuleExport
  drafts : List GoDraft
  typeMethods : Std.HashMap String (Std.HashMap String String)
  aliasToDir : Std.HashMap String String

private def parseGoReceiver (tokens : Array SourceToken) (openP closeP : Nat) : Option String :=
  Id.run do
    let mut lastIdent : Option String := none
    for k in [(openP + 1):min closeP tokens.size] do
      if tokens[k]!.kind == .ident then lastIdent := some tokens[k]!.value
    return lastIdent

def analyzeGoFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut filesByDir : Std.HashMap String (List String) := {}
    for f in sorted do
      let d := getDirectory f.path
      filesByDir := filesByDir.insert d ((filesByDir.getD d []) ++ [f.path])

    let resolveImport := fun (impPath : String) =>
      let clean := String.ofList (impPath.toList.reverse.dropWhile (· == '/') |>.reverse)
      let firstSeg := (clean.splitOn "/").headD ""
      if goStdlibRoots.contains firstSeg then ([] : List String)
      else Id.run do
        let mut bestLen : Nat := 0
        let mut hasBest := false
        let mut matched : List String := []
        for (dir, paths) in filesByDir.toList do
          if dir != "." && (clean == dir || clean.endsWith ("/" ++ dir)) then
            if !hasBest || dir.length > bestLen then
              hasBest := true; bestLen := dir.length; matched := paths
            else if dir.length == bestLen then
              matched := matched ++ paths
        return dedupSorted matched

    let mut parsed : Array ParsedGoFile := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut modEdgeDedup : Std.HashSet String := {}

    for f in sorted do
      let filePath := f.path
      let dir := getDirectory filePath
      let moduleId := makeModuleId filePath
      let lineCount := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, backtickStrings := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut drafts : Array GoDraft := #[]
      let mut typeMethods : Std.HashMap String (Std.HashMap String String) := {}
      let mut typeIds : Std.HashMap String String := {}
      let mut aliasToDir : Std.HashMap String String := {}
      let mut seenIds : Std.HashMap String Nat := {}

      let mut i : Nat := 0
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break

        -- `import "..."` or `import ( ... )`
        if tok.kind == .ident && tok.value == "import" then
          let mut cur := i + 1
          let entries : List (Option String × String × SourceSpan) :=
            if cur < n && tokens[cur]!.value == "(" then
              let closeP := findMatchingDelimiter tokens cur "(" ")" n
              Id.run do
                let mut res : Array (Option String × String × SourceSpan) := #[]
                let mut k := cur + 1
                while k < closeP do
                  if tokens[k]!.kind == .str then
                    res := res.push (none, stripStringQuotes tokens[k]!.value, makeSpan filePath tokens k k)
                    k := k + 1
                  else if (tokens[k]!.kind == .ident || tokens[k]!.value == ".") && k + 1 < closeP && tokens[k + 1]!.kind == .str then
                    res := res.push (some tokens[k]!.value, stripStringQuotes tokens[k + 1]!.value, makeSpan filePath tokens k (k + 1))
                    k := k + 2
                  else k := k + 1
                return res.toList
            else if cur < n && tokens[cur]!.kind == .str then
              [(none, stripStringQuotes tokens[cur]!.value, makeSpan filePath tokens i cur)]
            else if cur + 1 < n && tokens[cur]!.kind == .ident && tokens[cur + 1]!.kind == .str then
              [(some tokens[cur]!.value, stripStringQuotes tokens[cur + 1]!.value, makeSpan filePath tokens i (cur + 1))]
            else []
          for (alias?, spec, sp) in entries do
            let targets := resolveImport spec
            let aliasName := alias?.getD ((spec.splitOn "/").reverse.headD spec)
            let resolvedMod := targets.head?.map makeModuleId
            if let some firstTarget := targets.head? then
              aliasToDir := aliasToDir.insert aliasName (getDirectory firstTarget)
            imports := imports.push {
              specifier := spec, resolvedModuleId := resolvedMod,
              isExternal := targets.isEmpty, isTypeOnly := false,
              specifiers := [{ imported := aliasName, localName := aliasName, kind := "namespace", isTypeOnly := false }],
              span := sp
            }
            for tp in targets do
              let tm := makeModuleId tp
              let eid := makeModuleEdgeId moduleId tm "import"
              if tm != moduleId && !modEdgeDedup.contains eid then
                modEdgeDedup := modEdgeDedup.insert eid
                modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [aliasName], line := sp.startLine }
          if cur < n && tokens[cur]!.value == "(" then
            i := findMatchingDelimiter tokens cur "(" ")" n + 1
          else i := cur + 1
          continue

        -- `type Name struct/interface`
        if tok.kind == .ident && tok.value == "type" && i + 2 < n &&
           tokens[i + 1]!.kind == .ident && (tokens[i + 2]!.value == "struct" || tokens[i + 2]!.value == "interface") then
          let tName := tokens[i + 1]!.value
          let skind := tokens[i + 2]!.value
          let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath tName)
          seenIds := s'
          let endIdx := if i + 3 < n && tokens[i + 3]!.value == "{" then findMatchingDelimiter tokens (i + 3) "{" "}" n else i + 2
          let sp := makeSpan filePath tokens i endIdx
          let exp := isGoExported tName
          typeIds := typeIds.insert tName sid
          drafts := drafts.push {
            id := sid, moduleId, name := tName, qualifiedName := tName, kind := skind,
            exported := exp, parentSymbolId := none, receiverType := none,
            parameters := [], returnType := none, span := sp, bodyStart := 0, bodyEnd := 0, hasBody := false
          }
          if exp then
            exports := exports.push { name := tName, localName := tName, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
          i := endIdx + 1
          continue

        -- `func [(recv)] Name(...) ... { ... }` (handling forward decls & `struct{}` return types)
        if tok.kind == .ident && tok.value == "func" then
          let mut cur := i + 1
          let mut recv : Option String := none
          if cur < n && tokens[cur]!.value == "(" then
            let cp := findMatchingDelimiter tokens cur "(" ")" n
            recv := parseGoReceiver tokens cur cp
            cur := cp + 1
          if cur < n && tokens[cur]!.kind == .ident then
            let fname := tokens[cur]!.value
            cur := cur + 1
            if cur < n && tokens[cur]!.value == "[" then cur := findMatchingDelimiter tokens cur "[" "]" n + 1
            if cur < n && tokens[cur]!.value == "(" then
              let cp := findMatchingDelimiter tokens cur "(" ")" n
              let rawParams := sliceTokensText tokens (cur + 1) cp
              let params := if rawParams.isEmpty then [] else (rawParams.splitOn ",").map (·.trimAscii.toString)
              let mut ob := cp + 1
              let mut foundBody := false
              while ob < n do
                let v := tokens[ob]!.value
                if v == "{" then foundBody := true; break
                if v == ";" || v == "func" || v == "type" || v == "var" || v == "const" then break
                if (v == "struct" || v == "interface") && ob + 1 < n && tokens[ob + 1]!.value == "{" then
                  ob := findMatchingDelimiter tokens (ob + 1) "{" "}" n + 1
                  continue
                ob := ob + 1
              if foundBody then
                let cb := findMatchingDelimiter tokens ob "{" "}" n
                let qual := match recv with | some r => r ++ "." ++ fname | none => fname
                let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath qual)
                seenIds := s'
                let sp := makeSpan filePath tokens i cb
                let exp := isGoExported fname
                if let some r := recv then
                  let m := (typeMethods.getD r {}).insert fname sid
                  typeMethods := typeMethods.insert r m
                drafts := drafts.push {
                  id := sid, moduleId, name := fname, qualifiedName := qual,
                  kind := if recv.isSome then "method" else "function",
                  exported := exp, parentSymbolId := recv.bind (typeIds.get?),
                  receiverType := recv, parameters := params,
                  returnType := let rt := sliceTokensText tokens (cp + 1) ob; if rt.isEmpty then none else some rt,
                  span := sp, bodyStart := ob + 1, bodyEnd := cb, hasBody := true
                }
                if exp then
                  exports := exports.push { name := fname, localName := qual, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
                i := cb + 1
                continue
              else
                i := cp + 1
                continue
        i := i + 1

      parsed := parsed.push {
        path := filePath, dir, moduleId, lineCount, tokens,
        imports := imports.toList, exports := exports.toList, drafts := drafts.toList,
        typeMethods, aliasToDir
      }

    -- Package-level symbol index for intra- & cross-package call resolution
    let mut pkgSyms : Std.HashMap String (Std.HashMap String (String × String)) := {}
    for pf in parsed do
      let mut m := pkgSyms.getD pf.dir {}
      for d in pf.drafts do
        if d.kind == "function" && !m.contains d.name then
          m := m.insert d.name (d.id, pf.moduleId)
      pkgSyms := pkgSyms.insert pf.dir m

    let mut modules : Array ModuleNode := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut callDedup : Std.HashSet String := {}

    for pf in parsed do
      let ownPkg := pkgSyms.getD pf.dir {}
      for d in pf.drafts do
        if !d.hasBody then
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := false,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := false, cfg := none
          }
        else
          let bound := min d.bodyEnd pf.tokens.size
          for k in [d.bodyStart:bound] do
            let tk := pf.tokens[k]!
            if tk.kind == .ident && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
              let target? : Option (String × String) :=
                if k >= d.bodyStart + 2 && pf.tokens[k - 1]!.value == "." && pf.tokens[k - 2]!.kind == .ident then
                  let qualifier := pf.tokens[k - 2]!.value
                  match pf.aliasToDir.get? qualifier with
                  | some idir => pkgSyms.get? idir |>.bind (·.get? tk.value)
                  | none =>
                      d.receiverType.bind (fun r => pf.typeMethods.get? r |>.bind (·.get? tk.value))
                        |>.map (fun mid => (mid, pf.moduleId))
                else ownPkg.get? tk.value
              if let some (tid, tmod) := target? then
                if tid != d.id then
                  let eid := makeCallEdgeId d.id tid tk.line tk.value
                  if !callDedup.contains eid then
                    callDedup := callDedup.insert eid
                    let isGo := k > d.bodyStart && pf.tokens[k - 1]!.value == "go"
                    callEdges := callEdges.push {
                      id := eid, fromSymbolId := d.id, toSymbolId := tid,
                      fromModuleId := pf.moduleId, toModuleId := tmod,
                      callSiteName := tk.value, isCrossFile := tmod != pf.moduleId,
                      isAsync := isGo, line := tk.line
                    }
          let resolveGoCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun toks s e =>
            Id.run do
              let bnd := min e toks.size
              let mut best : Option SimpleCallRef := none
              let mut isGo := false
              for k in [s:bnd] do
                let tk := toks[k]!
                if tk.kind == .ident && tk.value == "go" then isGo := true
                else if tk.kind == .ident && k + 1 < bnd && toks[k + 1]!.value == "(" then
                  let target? : Option (String × String) :=
                    if k >= s + 2 && toks[k - 1]!.value == "." && toks[k - 2]!.kind == .ident then
                      let qualifier := toks[k - 2]!.value
                      match pf.aliasToDir.get? qualifier with
                      | some idir => pkgSyms.get? idir |>.bind (·.get? tk.value)
                      | none =>
                          d.receiverType.bind (fun r => pf.typeMethods.get? r |>.bind (·.get? tk.value))
                            |>.map (fun mid => (mid, pf.moduleId))
                    else ownPkg.get? tk.value
                  if best.isNone then
                    best := some { symbolId := target?.map (·.1), name := tk.value }
              return { call := best, isAwait := isGo }
          let stmts := parseBraceStatements pf.tokens d.bodyStart d.bodyEnd {
            filePath := pf.path, switchKeywords := ["switch", "select"], loopKeywords := ["for"],
            tryKeywords := [], catchKeywords := [], throwKeywords := ["panic"],
            awaitKeywords := ["go"], allowBracelessControl := false,
            resolveCall := resolveGoCall
          }
          let cfg := buildGenericCfg d.id d.qualifiedName d.parameters stmts d.span
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := false,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := true, cfg := some cfg
          }
      modules := modules.push {
        id := pf.moduleId, path := pf.path, directory := pf.dir, name := getBaseName pf.path,
        language := "go", lineCount := pf.lineCount, imports := pf.imports, exports := pf.exports,
        symbolIds := pf.drafts.map (·.id)
      }

    return {
      languages := ["go"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
    }

-- ============================================================================
-- Rust Analyzer (`.rs`)
-- ============================================================================

def analyzeRustFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut known : Std.HashSet String := {}
    for f in sorted do known := known.insert f.path
    let mut modules : Array ModuleNode := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let mut symbols : Array SymbolNode := #[]
    let mut fnByName : Std.HashMap String (String × String) := {}
    let mut parsedBodies : Array (String × String × String × Array SourceToken × Nat × Nat) := #[]

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let dir := getDirectory filePath
      let lc := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, nestedBlockComments := true, rustRawStrings := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut symIds : Array String := #[]
      let mut seenIds : Std.HashMap String Nat := {}
      let mut i : Nat := 0
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break
        -- `mod foo;`
        if tok.kind == .ident && tok.value == "mod" && i + 2 < n && tokens[i + 1]!.kind == .ident && tokens[i + 2]!.value == ";" then
          let modName := tokens[i + 1]!.value
          let cands := [normalizePath (dir ++ "/" ++ modName ++ ".rs"), normalizePath (dir ++ "/" ++ modName ++ "/mod.rs")]
          let target? := cands.find? (fun c => known.contains c)
          let rMod := target?.map makeModuleId
          let sp := makeSpan filePath tokens i (i + 2)
          imports := imports.push { specifier := modName, resolvedModuleId := rMod, isExternal := rMod.isNone, isTypeOnly := false, specifiers := [], span := sp }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [modName], line := sp.startLine }
          i := i + 3
          continue
        -- `struct/enum/trait Name`
        if tok.kind == .ident && (tok.value == "struct" || tok.value == "enum" || tok.value == "trait") &&
           i + 1 < n && tokens[i + 1]!.kind == .ident then
          let isPub := i > 0 && tokens[i - 1]!.value == "pub"
          let name := tokens[i + 1]!.value
          let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath name)
          seenIds := s'
          let sp := makeSpan filePath tokens i (i + 1)
          symbols := symbols.push {
            id := sid, moduleId, name, qualifiedName := name, kind := tok.value,
            exported := isPub, isDefaultExport := false, isAsync := false,
            parentSymbolId := none, parameters := [], returnType := none,
            span := sp, hasControlFlow := false, cfg := none
          }
          symIds := symIds.push sid
          if isPub then exports := exports.push { name, localName := name, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
          i := i + 2
          continue
        -- `[pub] [async] fn name(...) { ... }`
        if tok.kind == .ident && tok.value == "fn" && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let isAsync := i > 0 && tokens[i - 1]!.value == "async"
          let isPub := (i > 0 && tokens[i - 1]!.value == "pub") || (isAsync && i > 1 && tokens[i - 2]!.value == "pub")
          let fname := tokens[i + 1]!.value
          let mut cur := i + 2
          if cur < n && tokens[cur]!.value == "<" then cur := skipAngleBrackets tokens cur n
          if cur < n && tokens[cur]!.value == "(" then
            let cp := findMatchingDelimiter tokens cur "(" ")" n
            let mut ob := cp + 1
            while ob < n && tokens[ob]!.value != "{" && tokens[ob]!.value != ";" do ob := ob + 1
            if ob < n && tokens[ob]!.value == "{" then
              let cb := findMatchingDelimiter tokens ob "{" "}" n
              let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath fname)
              seenIds := s'
              let sp := makeSpan filePath tokens i cb
              symbols := symbols.push {
                id := sid, moduleId, name := fname, qualifiedName := fname, kind := "function",
                exported := isPub, isDefaultExport := false, isAsync,
                parentSymbolId := none, parameters := [], returnType := none,
                span := sp, hasControlFlow := true, cfg := none
              }
              symIds := symIds.push sid
              if !fnByName.contains fname then fnByName := fnByName.insert fname (sid, moduleId)
              parsedBodies := parsedBodies.push (sid, moduleId, filePath, tokens, ob + 1, cb)
              if isPub then exports := exports.push { name := fname, localName := fname, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
              i := cb + 1
              continue
        i := i + 1
      modules := modules.push {
        id := moduleId, path := filePath, directory := dir, name := getBaseName filePath,
        language := "rust", lineCount := lc, imports := imports.toList, exports := exports.toList,
        symbolIds := symIds.toList
      }

    let mut symById : Std.HashMap String SymbolNode := {}
    for s in symbols do symById := symById.insert s.id s
    let mut callEdges : Array CallEdge := #[]
    let mut callDedup : Std.HashSet String := {}
    let mut symCfgUpdates : Std.HashMap String CfgGraph := {}
    for (sid, modId, fp, toks, bs, be) in parsedBodies do
      let bound := min be toks.size
      for k in [bs:bound] do
        let tk := toks[k]!
        if tk.kind == .ident && k + 1 < bound && toks[k + 1]!.value == "(" then
          if let some (tid, tmod) := fnByName.get? tk.value then
            if tid != sid then
              let eid := makeCallEdgeId sid tid tk.line tk.value
              if !callDedup.contains eid then
                callDedup := callDedup.insert eid
                callEdges := callEdges.push {
                  id := eid, fromSymbolId := sid, toSymbolId := tid,
                  fromModuleId := modId, toModuleId := tmod,
                  callSiteName := tk.value, isCrossFile := tmod != modId,
                  isAsync := false, line := tk.line
                }
      let resolveRustCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun rtoks s e =>
        Id.run do
          let bnd := min e rtoks.size
          let mut best : Option SimpleCallRef := none
          let mut hasAwait := false
          for k in [s:bnd] do
            let tk := rtoks[k]!
            if tk.kind == .ident && tk.value == "await" then hasAwait := true
            else if tk.kind == .ident && k + 1 < bnd && rtoks[k + 1]!.value == "(" then
              let target? := fnByName.get? tk.value
              if best.isNone then
                best := some { symbolId := target?.map (·.1), name := tk.value }
          return { call := best, isAwait := hasAwait }
      if let some sym := symById.get? sid then
        let stmts := parseBraceStatements toks bs be {
          filePath := fp, switchKeywords := ["match"], loopKeywords := ["for", "while", "loop"],
          tryKeywords := [], catchKeywords := [], throwKeywords := ["panic"],
          awaitKeywords := ["await"], allowBracelessControl := false,
          resolveCall := resolveRustCall
        }
        symCfgUpdates := symCfgUpdates.insert sid (buildGenericCfg sid sym.qualifiedName sym.parameters stmts sym.span)
    let finalSymbols := symbols.toList.map fun s =>
      match symCfgUpdates.get? s.id with
      | some c => { s with cfg := some c, hasControlFlow := true }
      | none => s

    return {
      languages := ["rust"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := finalSymbols
      callEdges := callEdges.toList
    }

-- ============================================================================
-- PHP Analyzer (`.php`)
-- ============================================================================

def analyzePhpFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut pathByClass : Std.HashMap String String := {}
    for f in sorted do
      let base := getBaseName f.path
      let stem := if base.toLower.endsWith ".php" then (base.dropEnd 4).toString else base
      pathByClass := pathByClass.insert stem f.path
    let mut modules : Array ModuleNode := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let mut symbols : Array SymbolNode := #[]

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let lc := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, allowHashComment := true,
        dollarIdent := true, singleQuoteStrings := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut symIds : Array String := #[]
      let mut seenIds : Std.HashMap String Nat := {}
      let mut i : Nat := 0
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break
        if tok.kind == .ident && tok.value == "use" then
          let mut e := i + 1
          while e < n && tokens[e]!.value != ";" do e := e + 1
          let spec := sliceTokensText tokens (i + 1) e
          let simple := (spec.splitOn "\\").reverse.headD spec |>.trimAscii.toString
          let target? := pathByClass.get? simple
          let rMod := target?.map makeModuleId
          let sp := makeSpan filePath tokens i e
          imports := imports.push { specifier := spec, resolvedModuleId := rMod, isExternal := rMod.isNone, isTypeOnly := false, specifiers := [], span := sp }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [simple], line := sp.startLine }
          i := e + 1
          continue
        if tok.kind == .ident && (tok.value == "class" || tok.value == "interface" || tok.value == "trait" || tok.value == "enum") &&
           i + 1 < n && tokens[i + 1]!.kind == .ident then
          let cname := tokens[i + 1]!.value
          let (cid, s') := allocUniqueId seenIds (makeSymbolId filePath cname)
          seenIds := s'
          let sp := makeSpan filePath tokens i (i + 1)
          symbols := symbols.push {
            id := cid, moduleId, name := cname, qualifiedName := cname, kind := tok.value,
            exported := true, isDefaultExport := false, isAsync := false,
            parentSymbolId := none, parameters := [], returnType := none,
            span := sp, hasControlFlow := false, cfg := none
          }
          symIds := symIds.push cid
          exports := exports.push { name := cname, localName := cname, symbolId := some cid, kind := "named", fromSpecifier := none, span := sp }
          i := i + 2
          continue
        if tok.kind == .ident && tok.value == "function" && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let fname := tokens[i + 1]!.value
          let mut cur := i + 2
          if cur < n && tokens[cur]!.value == "(" then
            let cp := findMatchingDelimiter tokens cur "(" ")" n
            let mut ob := cp + 1
            while ob < n && tokens[ob]!.value != "{" && tokens[ob]!.value != ";" do ob := ob + 1
            if ob < n && tokens[ob]!.value == "{" then
              let cb := findMatchingDelimiter tokens ob "{" "}" n
              let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath fname)
              seenIds := s'
              let sp := makeSpan filePath tokens i cb
              let stmts := parseBraceStatements tokens (ob + 1) cb {
                filePath, switchKeywords := ["switch", "match"], loopKeywords := ["for", "foreach", "while"],
                tryKeywords := ["try"], catchKeywords := ["catch"], throwKeywords := ["throw"],
                awaitKeywords := [], allowBracelessControl := true,
                resolveCall := fun _ _ _ => { call := none, isAwait := false }
              }
              let cfg := buildGenericCfg sid fname [] stmts sp
              symbols := symbols.push {
                id := sid, moduleId, name := fname, qualifiedName := fname, kind := "function",
                exported := true, isDefaultExport := false, isAsync := false,
                parentSymbolId := none, parameters := [], returnType := none,
                span := sp, hasControlFlow := true, cfg := some cfg
              }
              symIds := symIds.push sid
              i := cb + 1
              continue
        i := i + 1
      modules := modules.push {
        id := moduleId, path := filePath, directory := getDirectory filePath, name := getBaseName filePath,
        language := "php", lineCount := lc, imports := imports.toList, exports := exports.toList,
        symbolIds := symIds.toList
      }

    return {
      languages := ["php"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
    }

end Flowshot.Codeflow.Analyzers.Systems
