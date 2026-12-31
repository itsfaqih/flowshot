import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Lexer
import Flowshot.Codeflow.Cfg

namespace Flowshot.Codeflow.Analyzers.MobileJvm

open Flowshot.Tree (dedupSorted)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Lexer
open Flowshot.Codeflow.Cfg

-- ============================================================================
-- Java Analyzer (`.java`)
-- ============================================================================

private def javaTypeKeywords : List String := ["class", "interface", "enum", "record"]
private def javaModifiers : List String :=
  ["public", "protected", "private", "static", "final", "abstract", "synchronized", "native", "default", "sealed", "non"]
private def javaControlKeywords : List String := ["if", "for", "while", "switch", "catch", "synchronized"]

private structure JavaDraft where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  parentSymbolId : Option String
  ownerType : Option String
  parameters : List String
  returnType : Option String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool

private structure ParsedJavaFile where
  path : String
  moduleId : String
  lineCount : Nat
  tokens : Array SourceToken
  imports : List ModuleImport
  exports : List ModuleExport
  drafts : List JavaDraft
  typeMethods : Std.HashMap String (Std.HashMap String String)

def analyzeJavaFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut pathByClass : Std.HashMap String String := {}
    for f in sorted do
      let base := getBaseName f.path
      let stem := if base.toLower.endsWith ".java" then (base.dropEnd 5).toString else base
      pathByClass := pathByClass.insert stem f.path

    let mut parsed : Array ParsedJavaFile := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut modEdgeDedup : Std.HashSet String := {}

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let lineCount := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, tripleQuoteStrings := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut drafts : Array JavaDraft := #[]
      let mut typeMethods : Std.HashMap String (Std.HashMap String String) := {}
      let mut seenIds : Std.HashMap String Nat := {}

      let mut i : Nat := 0
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break
        if tok.kind == .ident && tok.value == "package" then
          let mut e := i + 1
          while e < n && tokens[e]!.value != ";" do e := e + 1
          i := e + 1
          continue
        if tok.kind == .ident && tok.value == "import" then
          let mut cur := i + 1
          if cur < n && tokens[cur]!.value == "static" then cur := cur + 1
          let mut e := cur
          while e < n && tokens[e]!.value != ";" do e := e + 1
          let spec := sliceTokensText tokens cur e
          let simple := (spec.splitOn ".").reverse.headD spec
          let target? := pathByClass.get? simple
          let rMod := target?.map makeModuleId
          let sp := makeSpan filePath tokens i e
          imports := imports.push {
            specifier := spec, resolvedModuleId := rMod, isExternal := rMod.isNone,
            isTypeOnly := false, specifiers := [{ imported := simple, localName := simple, kind := "named", isTypeOnly := false }],
            span := sp
          }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !modEdgeDedup.contains eid then
              modEdgeDedup := modEdgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [simple], line := sp.startLine }
          i := e + 1
          continue
        if tok.kind == .punct && tok.value == "@" then
          i := i + 1
          if i < n && tokens[i]!.kind == .ident then i := i + 1
          if i < n && tokens[i]!.value == "(" then i := findMatchingDelimiter tokens i "(" ")" n + 1
          continue
        if tok.kind == .ident && javaTypeKeywords.contains tok.value && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let typeName := tokens[i + 1]!.value
          -- Walk backward across modifiers (`public final`, `public non-sealed`, `@Annotations(...)`)
          let mut isPublic := false
          let mut modIdx := i
          while modIdx > 0 do
            let prevTok := tokens[modIdx - 1]!
            if (prevTok.kind == .ident && javaModifiers.contains prevTok.value) || prevTok.value == "-" then
              if prevTok.value == "public" then isPublic := true
              modIdx := modIdx - 1
            else if prevTok.value == ")" then
              let mut depth : Nat := 1
              modIdx := modIdx - 1
              while modIdx > 0 && depth > 0 do
                let pt := tokens[modIdx - 1]!.value
                if pt == ")" then depth := depth + 1
                else if pt == "(" then depth := depth - 1
                modIdx := modIdx - 1
            else if (prevTok.kind == .ident && modIdx >= 2 && tokens[modIdx - 2]!.value == "@") || prevTok.value == "@" then
              modIdx := modIdx - 1
            else break
          let symKind := if tok.value == "interface" then "interface" else if tok.value == "enum" then "enum" else "class"
          let (typeId, s') := allocUniqueId seenIds (makeSymbolId filePath typeName)
          seenIds := s'
          let mut openB := i + 2
          while openB < n && tokens[openB]!.value != "{" do openB := openB + 1
          let closeB := if openB < n then findMatchingDelimiter tokens openB "{" "}" n else i + 1
          let typeSpan := makeSpan filePath tokens i closeB
          drafts := drafts.push {
            id := typeId, moduleId, name := typeName, qualifiedName := typeName, kind := symKind,
            exported := isPublic, parentSymbolId := none, ownerType := none,
            parameters := [], returnType := none, span := typeSpan, bodyStart := 0, bodyEnd := 0, hasBody := false
          }
          if isPublic then
            exports := exports.push { name := typeName, localName := typeName, symbolId := some typeId, kind := "named", fromSpecifier := none, span := typeSpan }
          let mut mMap := typeMethods.getD typeName {}
          let mut m := openB + 1
          while m < closeB do
            let mt := tokens[m]!
            if mt.value == "@" then
              m := m + 1
              if m < closeB && tokens[m]!.kind == .ident then m := m + 1
              if m < closeB && tokens[m]!.value == "(" then m := findMatchingDelimiter tokens m "(" ")" closeB + 1
              continue
            if mt.kind == .ident && !javaControlKeywords.contains mt.value &&
               (m == 0 || tokens[m - 1]!.value != "new") &&
               m + 1 < closeB && tokens[m + 1]!.value == "(" then
              let cp := findMatchingDelimiter tokens (m + 1) "(" ")" closeB
              let mut afterP := cp + 1
              if afterP < closeB && tokens[afterP]!.value == "throws" then
                while afterP < closeB && tokens[afterP]!.value != "{" && tokens[afterP]!.value != ";" do afterP := afterP + 1
              if afterP < closeB && tokens[afterP]!.value == "{" then
                let bodyClose := findMatchingDelimiter tokens afterP "{" "}" closeB
                -- Reject field initializers (`= new Runnable() { ... }`), ignoring `=` inside `@Anno(value = ...)`
                let mut declStart := m
                let mut hasTopAssign := false
                let mut pDepth : Nat := 0
                while declStart > openB + 1 do
                  let pv := tokens[declStart - 1]!.value
                  if pv == ";" || pv == "}" || pv == "{" then break
                  if pv == ")" then pDepth := pDepth + 1
                  else if pv == "(" then pDepth := pDepth - 1
                  else if pv == "=" && pDepth == 0 then hasTopAssign := true
                  declStart := declStart - 1
                if hasTopAssign then
                  m := bodyClose + 1
                  continue
                let isCtor := mt.value == typeName
                let qual := typeName ++ "." ++ mt.value
                let (mId, s2) := allocUniqueId seenIds (makeSymbolId filePath qual)
                seenIds := s2
                let headerText := sliceTokensText tokens declStart m
                let exported := (headerText.splitOn "public").length > 1 || (headerText.splitOn "protected").length > 1
                let rawParams := sliceTokensText tokens (m + 2) cp
                let params := if rawParams.isEmpty then [] else (rawParams.splitOn ",").map (·.trimAscii.toString)
                mMap := mMap.insert mt.value mId
                drafts := drafts.push {
                  id := mId, moduleId, name := mt.value, qualifiedName := qual,
                  kind := if isCtor then "constructor" else "method", exported,
                  parentSymbolId := some typeId, ownerType := some typeName,
                  parameters := params, returnType := none,
                  span := makeSpan filePath tokens declStart bodyClose,
                  bodyStart := afterP + 1, bodyEnd := bodyClose, hasBody := true
                }
                m := bodyClose + 1
                continue
            if mt.value == "{" then
              m := findMatchingDelimiter tokens m "{" "}" closeB + 1
              continue
            m := m + 1
          typeMethods := typeMethods.insert typeName mMap
          i := closeB + 1
          continue
        i := i + 1
      parsed := parsed.push {
        path := filePath, moduleId, lineCount, tokens,
        imports := imports.toList, exports := exports.toList, drafts := drafts.toList, typeMethods
      }

    let mut methodGlobal : Std.HashMap String (String × String) := {}
    for pf in parsed do
      for d in pf.drafts do
        if d.kind == "method" && !methodGlobal.contains d.name then
          methodGlobal := methodGlobal.insert d.name (d.id, pf.moduleId)

    let mut modules : Array ModuleNode := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut callDedup : Std.HashSet String := {}

    for pf in parsed do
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
            if tk.kind == .ident && !javaControlKeywords.contains tk.value && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
              let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
              let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => methodGlobal.get? tk.value
              if let some (tid, tmod) := target? then
                if tid != d.id then
                  let eid := makeCallEdgeId d.id tid tk.line tk.value
                  if !callDedup.contains eid then
                    callDedup := callDedup.insert eid
                    callEdges := callEdges.push {
                      id := eid, fromSymbolId := d.id, toSymbolId := tid,
                      fromModuleId := pf.moduleId, toModuleId := tmod,
                      callSiteName := tk.value, isCrossFile := tmod != pf.moduleId,
                      isAsync := false, line := tk.line
                    }
          let resolveJavaCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun toks s e =>
            Id.run do
              let bnd := min e toks.size
              let mut best : Option SimpleCallRef := none
              for k in [s:bnd] do
                let tk := toks[k]!
                if tk.kind == .ident && !javaControlKeywords.contains tk.value && k + 1 < bnd && toks[k + 1]!.value == "(" then
                  let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
                  let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => methodGlobal.get? tk.value
                  if best.isNone then
                    best := some { symbolId := target?.map (·.1), name := tk.value }
              return { call := best, isAwait := false }
          let stmts := parseBraceStatements pf.tokens d.bodyStart d.bodyEnd {
            filePath := pf.path, switchKeywords := ["switch"], loopKeywords := ["for", "while"],
            tryKeywords := ["try"], catchKeywords := ["catch"], throwKeywords := ["throw"],
            awaitKeywords := [], allowBracelessControl := true,
            resolveCall := resolveJavaCall
          }
          let cfg := buildGenericCfg d.id d.qualifiedName d.parameters stmts d.span
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := false,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := true, cfg := some cfg
          }
      modules := modules.push {
        id := pf.moduleId, path := pf.path, directory := getDirectory pf.path, name := getBaseName pf.path,
        language := "java", lineCount := pf.lineCount, imports := pf.imports, exports := pf.exports,
        symbolIds := pf.drafts.map (·.id)
      }

    return {
      languages := ["java"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
    }

-- ============================================================================
-- Kotlin + Jetpack Compose Analyzer (`.kt`, `.kts`)
-- ============================================================================

private def kotlinTypeKeywords : List String := ["class", "interface", "object"]
private def composeHooks : List String :=
  ["remember", "rememberSaveable", "mutableStateOf", "derivedStateOf", "LaunchedEffect", "DisposableEffect", "SideEffect", "collectAsState", "collectAsStateWithLifecycle"]
private def composePrimitives : List String :=
  ["Column", "Row", "Box", "Text", "Spacer", "Surface", "Scaffold", "Button", "Icon", "Image", "Card", "Modifier", "PaddingValues", "LazyColumn", "LazyRow", "BoxWithConstraints"]

private def isUpperStart (s : String) : Bool :=
  match s.toList with
  | c :: _ => c.isUpper
  | [] => false

private structure KotlinDraft where
  id : String
  componentId : Option String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  isAsync : Bool
  isComposable : Bool
  parentSymbolId : Option String
  ownerType : Option String
  parameters : List String
  returnType : Option String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool
  exprStart : Nat
  exprEnd : Nat

private structure ParsedKotlinFile where
  path : String
  moduleId : String
  lineCount : Nat
  tokens : Array SourceToken
  imports : List ModuleImport
  exports : List ModuleExport
  drafts : List KotlinDraft
  typeMethods : Std.HashMap String (Std.HashMap String String)

def analyzeKotlinFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut pathByName : Std.HashMap String String := {}
    for f in sorted do
      let base := getBaseName f.path
      let stem := if base.toLower.endsWith ".kts" then (base.dropEnd 4).toString
        else if base.toLower.endsWith ".kt" then (base.dropEnd 3).toString else base
      pathByName := pathByName.insert stem f.path

    let mut parsed : Array ParsedKotlinFile := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut modEdgeDedup : Std.HashSet String := {}

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let lineCount := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, nestedBlockComments := true,
        tripleQuoteStrings := true, tripleQuoteNoEscape := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut drafts : Array KotlinDraft := #[]
      let mut typeMethods : Std.HashMap String (Std.HashMap String String) := {}
      let mut seenSymIds : Std.HashMap String Nat := {}
      let mut seenCompIds : Std.HashMap String Nat := {}

      let parseFun := fun (funIdx endLimit : Nat) (ownerType parentSymId : Option String)
          (isComp isSusp isPriv : Bool)
          (curDrafts : Array KotlinDraft) (curExports : Array ModuleExport)
          (curMethods : Std.HashMap String (Std.HashMap String String))
          (sSym sComp : Std.HashMap String Nat) =>
        Id.run do
          let mut cur := funIdx + 1
          if cur < endLimit && tokens[cur]!.value == "<" then cur := skipAngleBrackets tokens cur endLimit
          let mut recv : Option String := none
          if cur < endLimit && tokens[cur]!.kind == .ident then
            let mut probe := cur + 1
            if probe < endLimit && tokens[probe]!.value == "<" then probe := skipAngleBrackets tokens probe endLimit
            if probe < endLimit && tokens[probe]!.value == "?" then probe := probe + 1
            if probe + 1 < endLimit && tokens[probe]!.value == "." && tokens[probe + 1]!.kind == .ident then
              recv := some tokens[cur]!.value
              cur := probe + 1
          if cur >= endLimit || tokens[cur]!.kind != .ident then
            return (funIdx + 1, curDrafts, curExports, curMethods, sSym, sComp)
          let fname := tokens[cur]!.value
          cur := cur + 1
          if cur >= endLimit || tokens[cur]!.value != "(" then
            return (cur, curDrafts, curExports, curMethods, sSym, sComp)
          let cp := findMatchingDelimiter tokens cur "(" ")" endLimit
          let rawParams := sliceTokensText tokens (cur + 1) cp
          let params := if rawParams.isEmpty then [] else (rawParams.splitOn ",").map (·.trimAscii.toString)
          let mut afterP := cp + 1
          let cpLine := tokens[cp]!.line
          while afterP < endLimit && tokens[afterP]!.value != "{" && tokens[afterP]!.value != "=" && tokens[afterP]!.line == cpLine do
            afterP := afterP + 1
          if afterP < endLimit && tokens[afterP]!.value != "{" && tokens[afterP]!.value != "=" then
            let mut probe := afterP
            while probe < endLimit && tokens[probe]!.value != "{" && tokens[probe]!.value != "=" do
              let v := tokens[probe]!.value
              if v == "fun" || v == "class" || v == "interface" || v == "object" || v == "@" then
                probe := endLimit; break
              probe := probe + 1
            if probe < endLimit && (tokens[probe]!.value == "{" || tokens[probe]!.value == "=") then afterP := probe
          let mut bodyStart : Nat := 0
          let mut bodyEnd : Nat := 0
          let mut hasBody := false
          let mut exprStart : Nat := 0
          let mut exprEnd : Nat := 0
          let mut endIdx := max cp (afterP - 1)
          if afterP < endLimit && tokens[afterP]!.value == "{" then
            let cb := findMatchingDelimiter tokens afterP "{" "}" endLimit
            bodyStart := afterP + 1; bodyEnd := cb; hasBody := true; endIdx := cb
          else if afterP < endLimit && tokens[afterP]!.value == "=" then
            exprStart := afterP + 1
            let mut se := exprStart
            let mut pd : Nat := 0; let mut bd : Nat := 0; let mut brd : Nat := 0
            let eqLine := tokens[afterP]!.line
            while se < endLimit do
              let et := tokens[se]!
              if et.kind == .eof then break
              if et.value == "(" then pd := pd + 1
              else if et.value == ")" then pd := pd - 1
              else if et.value == "[" then bd := bd + 1
              else if et.value == "]" then bd := bd - 1
              else if et.value == "{" then brd := brd + 1
              else if et.value == "}" then
                if brd == 0 then break
                brd := brd - 1
              if pd == 0 && bd == 0 && brd == 0 && se + 1 < endLimit then
                let nt := tokens[se + 1]!
                if nt.line > et.line && et.line >= eqLine && et.value != "=" && et.value != "." && nt.value != "." && nt.value != "{" then
                  se := se + 1; break
              se := se + 1
            exprEnd := se; endIdx := max afterP (se - 1)
          let qual := match ownerType, recv with
            | some ot, _ => ot ++ "." ++ fname
            | none, some rv => rv ++ "." ++ fname
            | none, none => fname
          let (sid, sSym') := allocUniqueId sSym (makeSymbolId filePath qual)
          let (cid?, sComp') :=
            if isComp then
              let (c, sc) := allocUniqueId sComp (makeComponentId filePath fname)
              (some c, sc)
            else (none, sComp)
          let sp := makeSpan filePath tokens funIdx endIdx
          let exp := !isPriv
          let kind := if isComp then "component" else if ownerType.isSome then "method" else "function"
          let nextMethods := match ownerType with
            | some ot => curMethods.insert ot ((curMethods.getD ot {}).insert fname sid)
            | none => curMethods
          let nextDrafts := curDrafts.push {
            id := sid, componentId := cid?, moduleId, name := fname, qualifiedName := qual,
            kind, exported := exp, isAsync := isSusp, isComposable := isComp,
            parentSymbolId := parentSymId, ownerType, parameters := params, returnType := none,
            span := sp, bodyStart, bodyEnd, hasBody, exprStart, exprEnd
          }
          let nextExports := if exp && ownerType.isNone then
            curExports.push { name := fname, localName := qual, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
          else curExports
          return (endIdx + 1, nextDrafts, nextExports, nextMethods, sSym', sComp')

      let mut i : Nat := 0
      let mut pComp := false
      let mut pSusp := false
      let mut pPriv := false
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break
        if tok.kind == .ident && tok.value == "import" then
          let mut e := i + 1
          while e < n && tokens[e]!.line == tok.line do e := e + 1
          let spec := sliceTokensText tokens (i + 1) e
          let simple := (spec.splitOn ".").reverse.headD spec
          let target? := pathByName.get? simple
          let rMod := target?.map makeModuleId
          let sp := makeSpan filePath tokens i (max i (e - 1))
          imports := imports.push { specifier := spec, resolvedModuleId := rMod, isExternal := rMod.isNone, isTypeOnly := false, specifiers := [], span := sp }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !modEdgeDedup.contains eid then
              modEdgeDedup := modEdgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [simple], line := sp.startLine }
          i := e; continue
        if tok.value == "@" then
          if i + 1 < n && tokens[i + 1]!.value == "Composable" then pComp := true
          i := i + 2
          if i < n && tokens[i]!.value == "(" then i := findMatchingDelimiter tokens i "(" ")" n + 1
          continue
        if tok.kind == .ident && tok.value == "suspend" then pSusp := true; i := i + 1; continue
        if tok.kind == .ident && (tok.value == "private" || tok.value == "internal") then pPriv := true; i := i + 1; continue
        if tok.kind == .ident && tok.value == "fun" then
          let (ni, d', ex', tm', ss', sc') := parseFun i n none none pComp pSusp pPriv drafts exports typeMethods seenSymIds seenCompIds
          i := ni; drafts := d'; exports := ex'; typeMethods := tm'; seenSymIds := ss'; seenCompIds := sc'
          pComp := false; pSusp := false; pPriv := false; continue
        if tok.kind == .ident && kotlinTypeKeywords.contains tok.value && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let typeName := tokens[i + 1]!.value
          let isEnum := i > 0 && tokens[i - 1]!.value == "enum"
          let symKind := if tok.value == "interface" then "interface" else if isEnum then "enum" else "class"
          let (typeId, s') := allocUniqueId seenSymIds (makeSymbolId filePath typeName)
          seenSymIds := s'
          let mut scan := i + 2
          if scan < n && tokens[scan]!.value == "<" then scan := skipAngleBrackets tokens scan n
          let mut cm := scan
          while cm < n && tokens[cm]!.kind == .ident &&
                (tokens[cm]!.value == "private" || tokens[cm]!.value == "internal" ||
                 tokens[cm]!.value == "protected" || tokens[cm]!.value == "public" ||
                 tokens[cm]!.value == "constructor") do cm := cm + 1
          if cm < n && tokens[cm]!.value == "(" then scan := findMatchingDelimiter tokens cm "(" ")" n + 1
          if scan < n && tokens[scan]!.value == ":" then
            scan := scan + 1
            while scan < n do
              let st := tokens[scan]!
              if st.kind == .eof || st.value == "{" then break
              if st.value == "(" then scan := findMatchingDelimiter tokens scan "(" ")" n + 1; continue
              if st.value == "<" then scan := skipAngleBrackets tokens scan n; continue
              if scan > 0 then
                let pt := tokens[scan - 1]!
                if st.line > pt.line && pt.value != ":" && pt.value != "," && st.value != "," then break
              scan := scan + 1
          let hasBody := scan < n && tokens[scan]!.value == "{"
          let closeB := if hasBody then findMatchingDelimiter tokens scan "{" "}" n else max (i + 1) (scan - 1)
          let sp := makeSpan filePath tokens i closeB
          let exp := !pPriv
          drafts := drafts.push {
            id := typeId, componentId := none, moduleId, name := typeName, qualifiedName := typeName,
            kind := symKind, exported := exp, isAsync := false, isComposable := false,
            parentSymbolId := none, ownerType := none, parameters := [], returnType := none,
            span := sp, bodyStart := 0, bodyEnd := 0, hasBody := false, exprStart := 0, exprEnd := 0
          }
          if exp then exports := exports.push { name := typeName, localName := typeName, symbolId := some typeId, kind := "named", fromSpecifier := none, span := sp }
          if hasBody then
            let mut m := scan + 1
            let mut mComp := false; let mut mSusp := false; let mut mPriv := false
            while m < closeB do
              let mt := tokens[m]!
              if mt.value == "@" then
                if m + 1 < closeB && tokens[m + 1]!.value == "Composable" then mComp := true
                m := m + 2
                if m < closeB && tokens[m]!.value == "(" then m := findMatchingDelimiter tokens m "(" ")" closeB + 1
                continue
              if mt.value == "suspend" then mSusp := true; m := m + 1; continue
              if mt.value == "private" || mt.value == "internal" then mPriv := true; m := m + 1; continue
              if mt.value == "fun" then
                let (nm, d', ex', tm', ss', sc') := parseFun m closeB (some typeName) (some typeId) mComp mSusp mPriv drafts exports typeMethods seenSymIds seenCompIds
                m := nm; drafts := d'; exports := ex'; typeMethods := tm'; seenSymIds := ss'; seenCompIds := sc'
                mComp := false; mSusp := false; mPriv := false; continue
              m := m + 1
          pComp := false; pSusp := false; pPriv := false
          i := if hasBody then closeB + 1 else max (i + 2) scan
          continue
        if tok.value == "{" || tok.value == ";" then pComp := false; pSusp := false; pPriv := false
        i := i + 1

      parsed := parsed.push {
        path := filePath, moduleId, lineCount, tokens,
        imports := imports.toList, exports := exports.toList, drafts := drafts.toList, typeMethods
      }

    let mut fnGlobal : Std.HashMap String (String × String) := {}
    let mut compByName : Std.HashMap String (String × String) := {}
    for pf in parsed do
      for d in pf.drafts do
        if (d.kind == "function" || d.kind == "method" || d.kind == "component") && !fnGlobal.contains d.name then
          fnGlobal := fnGlobal.insert d.name (d.id, pf.moduleId)
        if d.isComposable then
          if let some cid := d.componentId then
            if !compByName.contains d.name then compByName := compByName.insert d.name (cid, pf.moduleId)

    let mut modules : Array ModuleNode := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut components : Array ComponentNode := #[]
    let mut compEdges : Array ComponentEdge := #[]
    let mut callDedup : Std.HashSet String := {}
    let mut compEdgeDedup : Std.HashSet String := {}

    for pf in parsed do
      for d in pf.drafts do
        if d.hasBody then
          let bound := min d.bodyEnd pf.tokens.size
          for k in [d.bodyStart:bound] do
            let tk := pf.tokens[k]!
            if tk.kind == .ident && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
              let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
              let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => fnGlobal.get? tk.value
              if let some (tid, tmod) := target? then
                if tid != d.id then
                  let eid := makeCallEdgeId d.id tid tk.line tk.value
                  if !callDedup.contains eid then
                    callDedup := callDedup.insert eid
                    callEdges := callEdges.push {
                      id := eid, fromSymbolId := d.id, toSymbolId := tid,
                      fromModuleId := pf.moduleId, toModuleId := tmod,
                      callSiteName := tk.value, isCrossFile := tmod != pf.moduleId,
                      isAsync := d.isAsync, line := tk.line
                    }
          let resolveKotlinCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun toks s e =>
            Id.run do
              let bnd := min e toks.size
              let mut best : Option SimpleCallRef := none
              let mut hasAwait := false
              for k in [s:bnd] do
                let tk := toks[k]!
                if tk.kind == .ident && tk.value == "await" then hasAwait := true
                else if tk.kind == .ident && k + 1 < bnd && toks[k + 1]!.value == "(" then
                  let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
                  let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => fnGlobal.get? tk.value
                  if best.isNone then
                    best := some { symbolId := target?.map (·.1), name := tk.value }
              return { call := best, isAwait := hasAwait }
          let stmts := parseBraceStatements pf.tokens d.bodyStart d.bodyEnd {
            filePath := pf.path, switchKeywords := ["when"], loopKeywords := ["for", "while"],
            tryKeywords := ["try"], catchKeywords := ["catch"], throwKeywords := ["throw"],
            awaitKeywords := ["await"], allowBracelessControl := true,
            resolveCall := resolveKotlinCall
          }
          let cfg := buildGenericCfg d.id d.qualifiedName d.parameters stmts d.span
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := true, cfg := some cfg
          }
        else
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := false, cfg := none
          }

        if d.isComposable then
          let cid := d.componentId.getD (makeComponentId pf.path d.name)
          let scanStart := if d.hasBody then d.bodyStart else d.exprStart
          let scanEnd := if d.hasBody then d.bodyEnd else d.exprEnd
          let mut hooks : Std.HashSet String := {}
          let mut rNodes : Array ComponentRenderNode := #[]
          let mut rEdges : Array ComponentRenderEdge := #[]
          let rootId := makeComponentRenderNodeId cid 0 "root"
          rNodes := rNodes.push {
            id := rootId, kind := "root", label := "@Composable " ++ d.name,
            targetComponentId := some cid, targetComponentName := some d.name, span := some d.span
          }
          if scanEnd > scanStart then
            let bound := min scanEnd pf.tokens.size
            for k in [scanStart:bound] do
              let tk := pf.tokens[k]!
              if tk.kind == .ident && composeHooks.contains tk.value then hooks := hooks.insert tk.value
              if tk.kind == .ident && isUpperStart tk.value && !composePrimitives.contains tk.value &&
                 k + 1 < bound && (pf.tokens[k + 1]!.value == "(" || pf.tokens[k + 1]!.value == "{") then
                let target? := compByName.get? tk.value
                let tCid := target?.map (·.1)
                if tCid != some cid then
                  let childRid := makeComponentRenderNodeId cid rNodes.size "child"
                  rNodes := rNodes.push {
                    id := childRid, kind := "child", label := "<" ++ tk.value ++ " />",
                    targetComponentId := tCid, targetComponentName := some tk.value,
                    span := some (makeSpan pf.path pf.tokens k k)
                  }
                  rEdges := rEdges.push { id := rootId ++ "->" ++ childRid ++ ":" ++ toString rEdges.size, fromId := rootId, toId := childRid }
                  let eid := makeComponentEdgeId cid (tCid.getD tk.value) tk.line "direct"
                  if !compEdgeDedup.contains eid then
                    compEdgeDedup := compEdgeDedup.insert eid
                    compEdges := compEdges.push {
                      id := eid, fromComponentId := cid, toComponentId := tCid, toComponentName := tk.value,
                      kind := "direct", condition := none, propsPassed := [], line := tk.line, isExternal := tCid.isNone
                    }
                  if let some (_, tMod) := target? then
                    if tMod != pf.moduleId then
                      let meid := makeModuleEdgeId pf.moduleId tMod "import"
                      if !modEdgeDedup.contains meid then
                        modEdgeDedup := modEdgeDedup.insert meid
                        modEdges := modEdges.push { id := meid, fromModuleId := pf.moduleId, toModuleId := tMod, kind := "import", specifiers := [tk.value], line := tk.line }
          components := components.push {
            id := cid, moduleId := pf.moduleId, name := d.name, framework := "compose",
            props := d.parameters.map fun p => (p.splitOn ":").headD p |>.trimAscii.toString,
            emits := [], slots := [], hooks := dedupSorted hooks.toList,
            symbolId := some d.id, exported := d.exported, isDefaultExport := false,
            span := d.span, renderNodes := rNodes.toList, renderEdges := rEdges.toList
          }

      modules := modules.push {
        id := pf.moduleId, path := pf.path, directory := getDirectory pf.path, name := getBaseName pf.path,
        language := "kotlin", lineCount := pf.lineCount, imports := pf.imports, exports := pf.exports,
        symbolIds := pf.drafts.map (·.id)
      }

    return {
      languages := if components.isEmpty then ["kotlin"] else ["compose", "kotlin"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
      components := components.toList
      componentEdges := compEdges.toList
    }

-- ============================================================================
-- Swift + SwiftUI Analyzer (`.swift`)
-- ============================================================================

private def swiftTypeKeywords : List String := ["struct", "class", "enum", "protocol", "actor", "extension"]
private def swiftUiHooks : List String :=
  ["State", "Binding", "ObservedObject", "StateObject", "Environment", "EnvironmentObject", "FocusState", "AppStorage", "Bindable"]
private def swiftUiPrimitives : List String :=
  ["VStack", "HStack", "ZStack", "LazyVStack", "LazyHStack", "Text", "Image", "Button", "Spacer", "Divider", "List", "ScrollView", "NavigationStack", "NavigationView", "NavigationLink", "Group", "Section", "Form", "ForEach", "Color", "EmptyView", "ProgressView", "Toggle", "Picker", "TextField", "SecureField", "Label", "GeometryReader"]

private structure SwiftDraft where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  isAsync : Bool
  parentSymbolId : Option String
  ownerType : Option String
  parameters : List String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool

private structure SwiftViewDraft where
  id : String
  moduleId : String
  filePath : String
  name : String
  symbolId : String
  exported : Bool
  props : List String
  hooks : List String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool

private structure ParsedSwiftFile where
  path : String
  moduleId : String
  lineCount : Nat
  tokens : Array SourceToken
  imports : List ModuleImport
  exports : List ModuleExport
  drafts : List SwiftDraft
  views : List SwiftViewDraft
  typeMethods : Std.HashMap String (Std.HashMap String String)

def analyzeSwiftFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut parsed : Array ParsedSwiftFile := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut modEdgeDedup : Std.HashSet String := {}

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let lineCount := countLines f.content
      let tokens := lexBraceLanguage f.content {
        lineComments := ["//"], blockComments := true, nestedBlockComments := true, tripleQuoteStrings := true
      }
      let n := tokens.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut drafts : Array SwiftDraft := #[]
      let mut views : Array SwiftViewDraft := #[]
      let mut typeMethods : Std.HashMap String (Std.HashMap String String) := {}
      let mut seenSymIds : Std.HashMap String Nat := {}
      let mut seenCompIds : Std.HashMap String Nat := {}
      let mut typeIdsByName : Std.HashMap String String := {}

      let parseSwiftFunc := fun (funcIdx endLimit : Nat) (ownerType parentSymId : Option String) (isPriv : Bool)
          (curDrafts : Array SwiftDraft) (curExports : Array ModuleExport)
          (curMethods : Std.HashMap String (Std.HashMap String String))
          (sSym : Std.HashMap String Nat) =>
        Id.run do
          let isInit := tokens[funcIdx]!.value == "init"
          let mut cur := funcIdx + 1
          let fname := if isInit then "init" else if cur < endLimit then tokens[cur]!.value else ""
          if !isInit then
            if cur >= endLimit || tokens[cur]!.kind != .ident then
              return (funcIdx + 1, curDrafts, curExports, curMethods, sSym)
            cur := cur + 1
          if cur < endLimit && tokens[cur]!.value == "?" then cur := cur + 1
          if cur < endLimit && tokens[cur]!.value == "<" then cur := skipAngleBrackets tokens cur endLimit
          if cur >= endLimit || tokens[cur]!.value != "(" then
            return (cur, curDrafts, curExports, curMethods, sSym)
          let cp := findMatchingDelimiter tokens cur "(" ")" endLimit
          let rawParams := sliceTokensText tokens (cur + 1) cp
          let params := if rawParams.isEmpty then [] else (rawParams.splitOn ",").map (·.trimAscii.toString)
          let mut ob := cp + 1
          let mut isAsync := false
          let mut foundBody := false
          while ob < endLimit do
            let v := tokens[ob]!.value
            if v == "{" then foundBody := true; break
            if v == "async" then isAsync := true
            if v == "func" || v == "var" || v == "let" then break
            ob := ob + 1
          if !foundBody then
            return (cp + 1, curDrafts, curExports, curMethods, sSym)
          let cb := findMatchingDelimiter tokens ob "{" "}" endLimit
          let qual := match ownerType with | some ot => ot ++ "." ++ fname | none => fname
          let (sid, sSym') := allocUniqueId sSym (makeSymbolId filePath qual)
          let sp := makeSpan filePath tokens funcIdx cb
          let exp := !isPriv
          let nextMethods := match ownerType with
            | some ot => curMethods.insert ot ((curMethods.getD ot {}).insert fname sid)
            | none => curMethods
          let nextDrafts := curDrafts.push {
            id := sid, moduleId, name := fname, qualifiedName := qual,
            kind := if isInit then "constructor" else if ownerType.isSome then "method" else "function",
            exported := exp, isAsync, parentSymbolId := parentSymId, ownerType,
            parameters := params, span := sp, bodyStart := ob + 1, bodyEnd := cb, hasBody := true
          }
          let nextExports := if exp && ownerType.isNone then
            curExports.push { name := fname, localName := qual, symbolId := some sid, kind := "named", fromSpecifier := none, span := sp }
          else curExports
          return (cb + 1, nextDrafts, nextExports, nextMethods, sSym')

      let mut i : Nat := 0
      let mut pPriv := false
      while i < n do
        let tok := tokens[i]!
        if tok.kind == .eof then break
        if tok.kind == .ident && tok.value == "import" && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let modName := tokens[i + 1]!.value
          imports := imports.push { specifier := modName, resolvedModuleId := none, isExternal := true, isTypeOnly := false, specifiers := [], span := makeSpan filePath tokens i (i + 1) }
          i := i + 2; continue
        if tok.kind == .ident && (tok.value == "private" || tok.value == "fileprivate") then pPriv := true; i := i + 1; continue
        if tok.kind == .ident && tok.value == "func" then
          let (ni, d', ex', tm', ss') := parseSwiftFunc i n none none pPriv drafts exports typeMethods seenSymIds
          i := ni; drafts := d'; exports := ex'; typeMethods := tm'; seenSymIds := ss'; pPriv := false; continue
        if tok.kind == .ident && swiftTypeKeywords.contains tok.value && i + 1 < n && tokens[i + 1]!.kind == .ident then
          let typeName := tokens[i + 1]!.value
          let mut openB := i + 2
          while openB < n && tokens[openB]!.value != "{" do openB := openB + 1
          if openB >= n then i := i + 2; pPriv := false; continue
          let closeB := findMatchingDelimiter tokens openB "{" "}" n
          let headerText := sliceTokensText tokens (i + 2) openB
          let isSwiftUiView := tok.value == "struct" && (headerText.splitOn ":").length > 1 &&
            ((headerText.splitOn "View").length > 1)
          let symKind :=
            if isSwiftUiView then "component"
            else if tok.value == "protocol" then "interface"
            else if tok.value == "enum" then "enum"
            else if tok.value == "struct" then "struct"
            else "class"
          let (typeId?, s') :=
            if tok.value == "extension" then (typeIdsByName.get? typeName, seenSymIds)
            else
              let (tid, ss) := allocUniqueId seenSymIds (makeSymbolId filePath typeName)
              (some tid, ss)
          seenSymIds := s'
          let sp := makeSpan filePath tokens i closeB
          let exp := !pPriv
          if tok.value != "extension" then
            if let some tid := typeId? then
              typeIdsByName := typeIdsByName.insert typeName tid
              drafts := drafts.push {
                id := tid, moduleId, name := typeName, qualifiedName := typeName, kind := symKind,
                exported := exp, isAsync := false, parentSymbolId := none, ownerType := none,
                parameters := [], span := sp, bodyStart := 0, bodyEnd := 0, hasBody := false
              }
              if exp then exports := exports.push { name := typeName, localName := typeName, symbolId := some tid, kind := "named", fromSpecifier := none, span := sp }
          let mut vProps : Array String := #[]
          let mut vHooks : Std.HashSet String := {}
          let mut vBodyStart : Nat := 0
          let mut vBodyEnd : Nat := 0
          let mut vHasBody := false
          let mut m := openB + 1
          let mut mPriv := false
          let mut lastAttr := ""
          while m < closeB do
            let mt := tokens[m]!
            if mt.value == "@" then
              lastAttr := if m + 1 < closeB then tokens[m + 1]!.value else ""
              if swiftUiHooks.contains lastAttr then vHooks := vHooks.insert ("@" ++ lastAttr)
              m := m + 2
              if m < closeB && tokens[m]!.value == "(" then m := findMatchingDelimiter tokens m "(" ")" closeB + 1
              continue
            if mt.value == "private" || mt.value == "fileprivate" then mPriv := true; m := m + 1; continue
            if mt.value == "func" || mt.value == "init" then
              let (nm, d', ex', tm', ss') := parseSwiftFunc m closeB (some typeName) typeId? mPriv drafts exports typeMethods seenSymIds
              m := nm; drafts := d'; exports := ex'; typeMethods := tm'; seenSymIds := ss'
              mPriv := false; lastAttr := ""; continue
            if isSwiftUiView && (mt.value == "var" || mt.value == "let") && m + 1 < closeB && tokens[m + 1]!.kind == .ident then
              let pname := tokens[m + 1]!.value
              if pname == "body" then
                let mut bo := m + 2
                while bo < closeB && tokens[bo]!.value != "{" do bo := bo + 1
                if bo < closeB && tokens[bo]!.value == "{" then
                  let bc := findMatchingDelimiter tokens bo "{" "}" closeB
                  vBodyStart := bo + 1; vBodyEnd := bc; vHasBody := true
                  m := bc + 1; mPriv := false; lastAttr := ""; continue
              else if !mPriv && !swiftUiHooks.contains lastAttr then
                vProps := vProps.push pname
              mPriv := false; lastAttr := ""
            if mt.value == "{" then m := findMatchingDelimiter tokens m "{" "}" closeB + 1; continue
            m := m + 1
          if isSwiftUiView then
            if let some tid := typeId? then
              let (vid, sc) := allocUniqueId seenCompIds (makeComponentId filePath typeName)
              seenCompIds := sc
              views := views.push {
                id := vid, moduleId, filePath, name := typeName, symbolId := tid, exported := exp,
                props := vProps.toList, hooks := dedupSorted vHooks.toList, span := sp,
                bodyStart := vBodyStart, bodyEnd := vBodyEnd, hasBody := vHasBody
              }
          pPriv := false
          i := closeB + 1
          continue
        i := i + 1

      parsed := parsed.push {
        path := filePath, moduleId, lineCount, tokens,
        imports := imports.toList, exports := exports.toList,
        drafts := drafts.toList, views := views.toList, typeMethods
      }

    let mut symGlobal : Std.HashMap String (String × String) := {}
    let mut viewByName : Std.HashMap String (String × String) := {}
    for pf in parsed do
      for d in pf.drafts do
        if (d.kind == "function" || d.kind == "method") && d.name != "init" && !symGlobal.contains d.name then
          symGlobal := symGlobal.insert d.name (d.id, pf.moduleId)
      for v in pf.views do
        if !viewByName.contains v.name then viewByName := viewByName.insert v.name (v.id, pf.moduleId)

    let mut modules : Array ModuleNode := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut components : Array ComponentNode := #[]
    let mut compEdges : Array ComponentEdge := #[]
    let mut callDedup : Std.HashSet String := {}
    let mut compEdgeDedup : Std.HashSet String := {}

    for pf in parsed do
      for d in pf.drafts do
        if !d.hasBody then
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := none,
            span := d.span, hasControlFlow := false, cfg := none
          }
        else
          let bound := min d.bodyEnd pf.tokens.size
          for k in [d.bodyStart:bound] do
            let tk := pf.tokens[k]!
            if tk.kind == .ident && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
              let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
              let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => symGlobal.get? tk.value
              if let some (tid, tmod) := target? then
                if tid != d.id then
                  let eid := makeCallEdgeId d.id tid tk.line tk.value
                  if !callDedup.contains eid then
                    callDedup := callDedup.insert eid
                    let isAw := k > d.bodyStart && pf.tokens[k - 1]!.value == "await"
                    callEdges := callEdges.push {
                      id := eid, fromSymbolId := d.id, toSymbolId := tid,
                      fromModuleId := pf.moduleId, toModuleId := tmod,
                      callSiteName := tk.value, isCrossFile := tmod != pf.moduleId,
                      isAsync := isAw, line := tk.line
                    }
          let resolveSwiftCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun toks s e =>
            Id.run do
              let bnd := min e toks.size
              let mut best : Option SimpleCallRef := none
              let mut hasAwait := false
              for k in [s:bnd] do
                let tk := toks[k]!
                if tk.kind == .ident && tk.value == "await" then hasAwait := true
                else if tk.kind == .ident && k + 1 < bnd && toks[k + 1]!.value == "(" then
                  let ownHit := d.ownerType.bind (fun ot => pf.typeMethods.get? ot |>.bind (·.get? tk.value))
                  let target? := match ownHit with | some mid => some (mid, pf.moduleId) | none => symGlobal.get? tk.value
                  if best.isNone then
                    best := some { symbolId := target?.map (·.1), name := tk.value }
              return { call := best, isAwait := hasAwait }
          let stmts := parseBraceStatements pf.tokens d.bodyStart d.bodyEnd {
            filePath := pf.path, switchKeywords := ["switch"], loopKeywords := ["for", "while", "repeat"],
            tryKeywords := ["do"], catchKeywords := ["catch"], throwKeywords := ["throw"],
            awaitKeywords := ["await"], guardKeyword := some "guard", allowBracelessControl := false,
            resolveCall := resolveSwiftCall
          }
          let cfg := buildGenericCfg d.id d.qualifiedName d.parameters stmts d.span
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := false, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := none,
            span := d.span, hasControlFlow := true, cfg := some cfg
          }

      for v in pf.views do
        let mut rNodes : Array ComponentRenderNode := #[]
        let mut rEdges : Array ComponentRenderEdge := #[]
        let rootId := makeComponentRenderNodeId v.id 0 "root"
        rNodes := rNodes.push {
          id := rootId, kind := "root", label := "struct " ++ v.name ++ ": View",
          targetComponentId := some v.id, targetComponentName := some v.name, span := some v.span
        }
        if v.hasBody then
          let bound := min v.bodyEnd pf.tokens.size
          for k in [v.bodyStart:bound] do
            let tk := pf.tokens[k]!
            if tk.kind == .ident && isUpperStart tk.value && !swiftUiPrimitives.contains tk.value &&
               k + 1 < bound && (pf.tokens[k + 1]!.value == "(" || pf.tokens[k + 1]!.value == "{") then
              let target? := viewByName.get? tk.value
              let tCid := target?.map (·.1)
              if tCid != some v.id then
                let childRid := makeComponentRenderNodeId v.id rNodes.size "child"
                rNodes := rNodes.push {
                  id := childRid, kind := "child", label := "<" ++ tk.value ++ " />",
                  targetComponentId := tCid, targetComponentName := some tk.value,
                  span := some (makeSpan pf.path pf.tokens k k)
                }
                rEdges := rEdges.push { id := rootId ++ "->" ++ childRid ++ ":" ++ toString rEdges.size, fromId := rootId, toId := childRid }
                let eid := makeComponentEdgeId v.id (tCid.getD tk.value) tk.line "direct"
                if !compEdgeDedup.contains eid then
                  compEdgeDedup := compEdgeDedup.insert eid
                  compEdges := compEdges.push {
                    id := eid, fromComponentId := v.id, toComponentId := tCid, toComponentName := tk.value,
                    kind := "direct", condition := none, propsPassed := [], line := tk.line, isExternal := tCid.isNone
                  }
                if let some (_, tMod) := target? then
                  if tMod != pf.moduleId then
                    let meid := makeModuleEdgeId pf.moduleId tMod "import"
                    if !modEdgeDedup.contains meid then
                      modEdgeDedup := modEdgeDedup.insert meid
                      modEdges := modEdges.push { id := meid, fromModuleId := pf.moduleId, toModuleId := tMod, kind := "import", specifiers := [tk.value], line := tk.line }
        components := components.push {
          id := v.id, moduleId := pf.moduleId, name := v.name, framework := "swiftui",
          props := v.props, emits := [], slots := [], hooks := v.hooks,
          symbolId := some v.symbolId, exported := v.exported, isDefaultExport := false,
          span := v.span, renderNodes := rNodes.toList, renderEdges := rEdges.toList
        }

      modules := modules.push {
        id := pf.moduleId, path := pf.path, directory := getDirectory pf.path, name := getBaseName pf.path,
        language := "swift", lineCount := pf.lineCount, imports := pf.imports, exports := pf.exports,
        symbolIds := pf.drafts.map (·.id)
      }

    return {
      languages := if components.isEmpty then ["swift"] else ["swift", "swiftui"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
      components := components.toList
      componentEdges := compEdges.toList
    }

end Flowshot.Codeflow.Analyzers.MobileJvm
