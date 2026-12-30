import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Lexer
import Flowshot.Codeflow.Cfg

namespace Flowshot.Codeflow.Analyzers.TypeScript

open Flowshot.Tree (dedupSorted)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Lexer
open Flowshot.Codeflow.Cfg

private def tsExtensions : List String :=
  [".ts", ".tsx", ".mts", ".cts", ".js", ".jsx", ".mjs", ".cjs", ".d.ts"]

private def tsControlKeywords : List String :=
  ["if", "for", "while", "switch", "catch", "return", "throw", "new", "typeof", "await", "super", "import"]

private def isJsFile (path : String) : Bool :=
  let l := path.toLower
  l.endsWith ".js" || l.endsWith ".jsx" || l.endsWith ".mjs" || l.endsWith ".cjs"

private def isJsxFile (path : String) : Bool :=
  let l := path.toLower
  l.endsWith ".tsx" || l.endsWith ".jsx"

private def isPascalCase (s : String) : Bool :=
  match s.toList with
  | c :: _ => c.isUpper
  | [] => false

private def stripJsExt (p : String) : String :=
  let exts := [".mjs", ".cjs", ".jsx", ".js"]
  match exts.find? (fun e => p.toLower.endsWith e) with
  | some e => (p.dropEnd e.length).toString
  | none => p

private def resolveTsRelative (fromPath spec : String) (known : Std.HashSet String) : Option String :=
  if !spec.startsWith "." then none
  else
    let dir := getDirectory fromPath
    let joined := if dir == "." then spec else dir ++ "/" ++ spec
    let norm := normalizePath joined
    if known.contains norm then some norm
    else
      let stripped := stripJsExt norm
      let cands :=
        tsExtensions.flatMap (fun e => [normalizePath (stripped ++ e), normalizePath (norm ++ e)]) ++
        tsExtensions.map (fun e => normalizePath (stripped ++ "/index" ++ e))
      cands.find? (fun c => known.contains c)

private def parseParamList (tokens : Array SourceToken) (openP closeP : Nat) : List String :=
  let raw := sliceTokensText tokens (openP + 1) closeP
  if raw.isEmpty then []
  else (raw.splitOn ",").filterMap fun part =>
    let t := part.trimAscii.toString
    if t.isEmpty then none else some t

private structure TsSymbolDraft where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String
  exported : Bool
  isDefault : Bool
  isAsync : Bool
  parentSymbolId : Option String
  ownerClass : Option String
  parameters : List String
  returnType : Option String
  span : SourceSpan
  bodyStart : Nat
  bodyEnd : Nat
  hasBody : Bool

private structure ParsedTsFile where
  path : String
  moduleId : String
  lang : String
  lineCount : Nat
  tokens : Array SourceToken
  imports : List ModuleImport
  exports : List ModuleExport
  drafts : List TsSymbolDraft
  localByName : Std.HashMap String String
  classMethods : Std.HashMap String (Std.HashMap String String)
  importedModByLocal : Std.HashMap String String
  framework : String -- "react" | "react-native" | "solid"

private def detectJsxFramework (imports : List ModuleImport) : String :=
  if imports.any (fun i => i.specifier == "react-native" || i.specifier == "expo" ||
      i.specifier == "expo-router" || i.specifier.startsWith "@react-navigation/") then
    "react-native"
  else if imports.any (fun i => i.specifier == "solid-js" || i.specifier.startsWith "solid-js/") then
    "solid"
  else
    "react"

private def parseTsFile (file : VirtualFile) (known : Std.HashSet String) :
    ParsedTsFile × List ModuleEdge :=
  Id.run do
    let filePath := file.path
    let moduleId := makeModuleId filePath
    let lang := if isJsFile filePath then "javascript" else "typescript"
    let lineCount := countLines file.content
    let tokens := lexBraceLanguage file.content {
      lineComments := ["//"], blockComments := true, singleQuoteStrings := true,
      backtickStrings := true, dollarIdent := true
    }
    let mut imports : Array ModuleImport := #[]
    let mut exports : Array ModuleExport := #[]
    let mut drafts : Array TsSymbolDraft := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let mut localByName : Std.HashMap String String := {}
    let mut classMethods : Std.HashMap String (Std.HashMap String String) := {}
    let mut importedModByLocal : Std.HashMap String String := {}
    let mut seenIds : Std.HashMap String Nat := {}
    let n := tokens.size

    let addModEdge := fun (toModId kind : String) (specs : List String) (line : Nat)
        (edges : Array ModuleEdge) (dedup : Std.HashSet String) =>
      if toModId == moduleId then (edges, dedup)
      else
        let eid := makeModuleEdgeId moduleId toModId kind
        if dedup.contains eid then (edges, dedup)
        else
          (edges.push { id := eid, fromModuleId := moduleId, toModuleId := toModId, kind, specifiers := specs, line },
           dedup.insert eid)

    let mut i : Nat := 0
    while i < n do
      let tok := tokens[i]!
      if tok.kind == .eof then break

      -- Dynamic `import("./...")` anywhere
      if tok.kind == .ident && tok.value == "import" && i + 2 < n &&
         tokens[i + 1]!.value == "(" && tokens[i + 2]!.kind == .str then
        let spec := stripStringQuotes tokens[i + 2]!.value
        let resolved := resolveTsRelative filePath spec known
        let resolvedModId := resolved.map makeModuleId
        let sp := makeSpan filePath tokens i (min (i + 3) (n - 1))
        imports := imports.push {
          specifier := spec, resolvedModuleId := resolvedModId,
          isExternal := !spec.startsWith ".", isTypeOnly := false,
          specifiers := [], span := sp
        }
        if let some tm := resolvedModId then
          let (e', d') := addModEdge tm "dynamic-import" [] sp.startLine modEdges edgeDedup
          modEdges := e'; edgeDedup := d'
        i := i + 3
        continue

      -- Static `import ... from "..."` or `import "..."` (skip `import.meta`)
      if tok.kind == .ident && tok.value == "import" && !(i + 1 < n && tokens[i + 1]!.value == ".") then
        let startIdx := i
        let mut cur := i + 1
        let mut isTypeOnly := false
        if cur < n && tokens[cur]!.value == "type" then
          isTypeOnly := true
          cur := cur + 1
        if cur < n && tokens[cur]!.kind == .str then
          let spec := stripStringQuotes tokens[cur]!.value
          let resolved := resolveTsRelative filePath spec known
          let resolvedModId := resolved.map makeModuleId
          let sp := makeSpan filePath tokens startIdx cur
          imports := imports.push {
            specifier := spec, resolvedModuleId := resolvedModId,
            isExternal := !spec.startsWith ".", isTypeOnly, specifiers := [], span := sp
          }
          if let some tm := resolvedModId then
            let (e', d') := addModEdge tm (if isTypeOnly then "type-import" else "import") [] sp.startLine modEdges edgeDedup
            modEdges := e'; edgeDedup := d'
          i := cur + 1
          continue
        let mut specs : Array ImportSpecifier := #[]
        while cur < n && tokens[cur]!.value != "from" && tokens[cur]!.value != ";" && tokens[cur]!.kind != .eof do
          if tokens[cur]!.value == "{" then
            let closeB := findMatchingDelimiter tokens cur "{" "}" n
            let mut k := cur + 1
            while k < closeB do
              let mut itemType := isTypeOnly
              if tokens[k]!.value == "type" && k + 1 < closeB && tokens[k + 1]!.kind == .ident then
                itemType := true; k := k + 1
              if k < closeB && tokens[k]!.kind == .ident then
                let impName := tokens[k]!.value
                let mut locName := impName
                if k + 2 < closeB && tokens[k + 1]!.value == "as" && tokens[k + 2]!.kind == .ident then
                  locName := tokens[k + 2]!.value; k := k + 3
                else k := k + 1
                specs := specs.push { imported := impName, localName := locName, kind := "named", isTypeOnly := itemType }
              else k := k + 1
            cur := closeB + 1
          else if tokens[cur]!.value == "*" && cur + 2 < n && tokens[cur + 1]!.value == "as" && tokens[cur + 2]!.kind == .ident then
            specs := specs.push { imported := "*", localName := tokens[cur + 2]!.value, kind := "namespace", isTypeOnly }
            cur := cur + 3
          else if tokens[cur]!.kind == .ident && tokens[cur]!.value != "as" then
            specs := specs.push { imported := "default", localName := tokens[cur]!.value, kind := "default", isTypeOnly }
            cur := cur + 1
          else cur := cur + 1
        if cur + 1 < n && tokens[cur]!.value == "from" && tokens[cur + 1]!.kind == .str then
          let spec := stripStringQuotes tokens[cur + 1]!.value
          let resolved := resolveTsRelative filePath spec known
          let resolvedModId := resolved.map makeModuleId
          let sp := makeSpan filePath tokens startIdx (cur + 1)
          let allType := isTypeOnly || (!specs.isEmpty && specs.toList.all (·.isTypeOnly))
          if let some tm := resolvedModId then
            for s in specs do
              importedModByLocal := importedModByLocal.insert s.localName tm
            let (e', d') := addModEdge tm (if allType then "type-import" else "import") (specs.toList.map (·.localName)) sp.startLine modEdges edgeDedup
            modEdges := e'; edgeDedup := d'
          imports := imports.push {
            specifier := spec, resolvedModuleId := resolvedModId,
            isExternal := !spec.startsWith ".", isTypeOnly := allType,
            specifiers := specs.toList, span := sp
          }
          i := cur + 2
          continue
        i := max (i + 1) cur
        continue

      -- Re-exports `export { ... } from "..."` or `export * from "..."`
      if tok.kind == .ident && tok.value == "export" then
        let startIdx := i
        let mut cur := i + 1
        let mut isDefault := false
        let mut isAsync := false
        if cur < n && tokens[cur]!.value == "type" then
          i := cur + 1
          continue
        if cur < n && (tokens[cur]!.value == "{" || tokens[cur]!.value == "*") then
          let mut scan := cur
          while scan < n && tokens[scan]!.value != "from" && tokens[scan]!.value != ";" && tokens[scan]!.line <= tokens[cur]!.line + 6 do
            if tokens[scan]!.value == "{" then
              scan := findMatchingDelimiter tokens scan "{" "}" n + 1
            else scan := scan + 1
          if scan + 1 < n && tokens[scan]!.value == "from" && tokens[scan + 1]!.kind == .str then
            let spec := stripStringQuotes tokens[scan + 1]!.value
            let resolved := resolveTsRelative filePath spec known
            let resolvedModId := resolved.map makeModuleId
            let sp := makeSpan filePath tokens startIdx (scan + 1)
            imports := imports.push {
              specifier := spec, resolvedModuleId := resolvedModId,
              isExternal := !spec.startsWith ".", isTypeOnly := false,
              specifiers := [], span := sp
            }
            if let some tm := resolvedModId then
              let (e', d') := addModEdge tm "reexport" [] sp.startLine modEdges edgeDedup
              modEdges := e'; edgeDedup := d'
            exports := exports.push {
              name := if tokens[cur]!.value == "*" then "*" else "reexport",
              localName := "*", symbolId := none, kind := "reexport",
              fromSpecifier := some spec, span := sp
            }
            i := scan + 2
            continue
        if cur < n && tokens[cur]!.value == "default" then
          isDefault := true; cur := cur + 1
        if cur < n && tokens[cur]!.value == "async" then
          isAsync := true; cur := cur + 1
        -- `export [default] [async] function Name(...) { ... }`
        if cur < n && tokens[cur]!.value == "function" then
          let mut fcur := cur + 1
          if fcur < n && tokens[fcur]!.value == "*" then fcur := fcur + 1
          let mut fnName := "defaultExport"
          if fcur < n && tokens[fcur]!.kind == .ident then
            fnName := tokens[fcur]!.value
            fcur := fcur + 1
          if fcur < n && tokens[fcur]!.value == "<" then fcur := skipAngleBrackets tokens fcur n
          if fcur < n && tokens[fcur]!.value == "(" then
            let closeP := findMatchingDelimiter tokens fcur "(" ")" n
            let params := parseParamList tokens fcur closeP
            let mut openB := closeP + 1
            while openB < n && tokens[openB]!.value != "{" && tokens[openB]!.value != ";" do openB := openB + 1
            if openB < n && tokens[openB]!.value == "{" then
              let closeB := findMatchingDelimiter tokens openB "{" "}" n
              let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath fnName)
              seenIds := s'
              let sp := makeSpan filePath tokens startIdx closeB
              let retType :=
                let rt := sliceTokensText tokens (closeP + 1) openB
                if rt.startsWith ":" then some ((rt.drop 1).toString.trimAscii.toString) else none
              drafts := drafts.push {
                id := sid, moduleId, name := fnName, qualifiedName := fnName,
                kind := "function", exported := true, isDefault, isAsync,
                parentSymbolId := none, ownerClass := none, parameters := params,
                returnType := retType, span := sp, bodyStart := openB + 1, bodyEnd := closeB, hasBody := true
              }
              localByName := localByName.insert fnName sid
              exports := exports.push {
                name := if isDefault then "default" else fnName, localName := fnName,
                symbolId := some sid, kind := if isDefault then "default" else "named",
                fromSpecifier := none, span := sp
              }
              i := closeB + 1
              continue
        i := i + 1
        continue

      -- Non-exported `[async] function Name(...) { ... }`
      if tok.kind == .ident && (tok.value == "function" || (tok.value == "async" && i + 1 < n && tokens[i + 1]!.value == "function")) then
        let startIdx := i
        let isAsync := tok.value == "async"
        let mut fcur := if isAsync then i + 2 else i + 1
        if fcur < n && tokens[fcur]!.value == "*" then fcur := fcur + 1
        if fcur < n && tokens[fcur]!.kind == .ident then
          let fnName := tokens[fcur]!.value
          fcur := fcur + 1
          if fcur < n && tokens[fcur]!.value == "<" then fcur := skipAngleBrackets tokens fcur n
          if fcur < n && tokens[fcur]!.value == "(" then
            let closeP := findMatchingDelimiter tokens fcur "(" ")" n
            let params := parseParamList tokens fcur closeP
            let mut openB := closeP + 1
            while openB < n && tokens[openB]!.value != "{" && tokens[openB]!.value != ";" do openB := openB + 1
            if openB < n && tokens[openB]!.value == "{" then
              let closeB := findMatchingDelimiter tokens openB "{" "}" n
              let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath fnName)
              seenIds := s'
              let sp := makeSpan filePath tokens startIdx closeB
              drafts := drafts.push {
                id := sid, moduleId, name := fnName, qualifiedName := fnName,
                kind := "function", exported := false, isDefault := false, isAsync,
                parentSymbolId := none, ownerClass := none, parameters := params,
                returnType := none, span := sp, bodyStart := openB + 1, bodyEnd := closeB, hasBody := true
              }
              localByName := localByName.insert fnName sid
              i := closeB + 1
              continue
        i := i + 1
        continue

      -- Top-level `const/let Name = [async] (...) => ...` or `require("./...")`
      if tok.kind == .ident && (tok.value == "const" || tok.value == "let" || tok.value == "var") then
        let isExp := i > 0 && tokens[i - 1]!.value == "export"
        let startIdx := if isExp then i - 1 else i
        if i + 1 < n && tokens[i + 1]!.kind == .ident then
          let varName := tokens[i + 1]!.value
          let mut eqIdx := i + 2
          while eqIdx < n && tokens[eqIdx]!.value != "=" && tokens[eqIdx]!.value != ";" && tokens[eqIdx]!.line == tok.line do
            eqIdx := eqIdx + 1
          if eqIdx + 1 < n && tokens[eqIdx]!.value == "=" then
            let mut rhs := eqIdx + 1
            -- CommonJS `require("./foo")`
            if tokens[rhs]!.value == "require" && rhs + 2 < n && tokens[rhs + 1]!.value == "(" && tokens[rhs + 2]!.kind == .str then
              let spec := stripStringQuotes tokens[rhs + 2]!.value
              let resolved := resolveTsRelative filePath spec known
              let resolvedModId := resolved.map makeModuleId
              let sp := makeSpan filePath tokens startIdx (rhs + 3)
              imports := imports.push {
                specifier := spec, resolvedModuleId := resolvedModId,
                isExternal := !spec.startsWith ".", isTypeOnly := false,
                specifiers := [{ imported := "default", localName := varName, kind := "namespace", isTypeOnly := false }],
                span := sp
              }
              if let some tm := resolvedModId then
                importedModByLocal := importedModByLocal.insert varName tm
                let (e', d') := addModEdge tm "import" [varName] sp.startLine modEdges edgeDedup
                modEdges := e'; edgeDedup := d'
              i := rhs + 3
              continue
            let mut isAsync := false
            if tokens[rhs]!.value == "async" then
              isAsync := true
              rhs := rhs + 1
            if rhs < n && tokens[rhs]!.value == "<" then rhs := skipAngleBrackets tokens rhs n
            if rhs < n && tokens[rhs]!.value == "(" then
              let closeP := findMatchingDelimiter tokens rhs "(" ")" n
              let mut arrowIdx := closeP + 1
              while arrowIdx < n && tokens[arrowIdx]!.value != "=>" && tokens[arrowIdx]!.value != ";" &&
                    tokens[arrowIdx]!.value != "{" && arrowIdx < closeP + 20 do
                arrowIdx := arrowIdx + 1
              if arrowIdx < n && tokens[arrowIdx]!.value == "=>" then
                let params := parseParamList tokens rhs closeP
                let afterArrow := arrowIdx + 1
                let (bodyStart, bodyEnd, endIdx, hasBody) :=
                  if afterArrow < n && tokens[afterArrow]!.value == "{" then
                    let cb := findMatchingDelimiter tokens afterArrow "{" "}" n
                    (afterArrow + 1, cb, cb, true)
                  else Id.run do
                    let mut se := afterArrow
                    let mut pDepth : Nat := 0
                    while se < n do
                      let v := tokens[se]!.value
                      if v == "(" || v == "{" || v == "[" then pDepth := pDepth + 1
                      else if v == ")" || v == "}" || v == "]" then
                        if pDepth == 0 then break
                        pDepth := pDepth - 1
                      else if v == ";" && pDepth == 0 then break
                      se := se + 1
                    return (afterArrow, se, max afterArrow (se - 1), false)
                let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath varName)
                seenIds := s'
                let sp := makeSpan filePath tokens startIdx endIdx
                drafts := drafts.push {
                  id := sid, moduleId, name := varName, qualifiedName := varName,
                  kind := "arrow-function", exported := isExp, isDefault := false, isAsync,
                  parentSymbolId := none, ownerClass := none, parameters := params,
                  returnType := none, span := sp, bodyStart, bodyEnd, hasBody
                }
                localByName := localByName.insert varName sid
                if isExp then
                  exports := exports.push {
                    name := varName, localName := varName, symbolId := some sid,
                    kind := "named", fromSpecifier := none, span := sp
                  }
                i := endIdx + 1
                continue
        i := i + 1
        continue

      -- `class Name { ... }`
      if tok.kind == .ident && tok.value == "class" && i + 1 < n && tokens[i + 1]!.kind == .ident then
        let isExp := (i > 0 && tokens[i - 1]!.value == "export") ||
                     (i > 1 && tokens[i - 2]!.value == "export" && tokens[i - 1]!.value == "default")
        let isDef := i > 0 && tokens[i - 1]!.value == "default"
        let className := tokens[i + 1]!.value
        let mut openB := i + 2
        while openB < n && tokens[openB]!.value != "{" do openB := openB + 1
        if openB < n && tokens[openB]!.value == "{" then
          let closeB := findMatchingDelimiter tokens openB "{" "}" n
          let (cid, s') := allocUniqueId seenIds (makeSymbolId filePath className)
          seenIds := s'
          let sp := makeSpan filePath tokens i closeB
          drafts := drafts.push {
            id := cid, moduleId, name := className, qualifiedName := className,
            kind := "class", exported := isExp, isDefault := isDef, isAsync := false,
            parentSymbolId := none, ownerClass := none, parameters := [],
            returnType := none, span := sp, bodyStart := 0, bodyEnd := 0, hasBody := false
          }
          localByName := localByName.insert className cid
          if isExp then
            exports := exports.push {
              name := if isDef then "default" else className, localName := className,
              symbolId := some cid, kind := if isDef then "default" else "named",
              fromSpecifier := none, span := sp
            }
          let mut mMap : Std.HashMap String String := {}
          let mut m := openB + 1
          while m < closeB do
            let mt := tokens[m]!
            if mt.kind == .ident && !tsControlKeywords.contains mt.value &&
               m + 1 < closeB && tokens[m + 1]!.value == "(" then
              let cp := findMatchingDelimiter tokens (m + 1) "(" ")" closeB
              let mut mb := cp + 1
              while mb < closeB && tokens[mb]!.value != "{" && tokens[mb]!.value != ";" do mb := mb + 1
              if mb < closeB && tokens[mb]!.value == "{" then
                let mClose := findMatchingDelimiter tokens mb "{" "}" closeB
                let qual := className ++ "." ++ mt.value
                let (mid, s2) := allocUniqueId seenIds (makeSymbolId filePath qual)
                seenIds := s2
                let isCtor := mt.value == "constructor"
                let mAsync := m > openB + 1 && tokens[m - 1]!.value == "async"
                mMap := mMap.insert mt.value mid
                drafts := drafts.push {
                  id := mid, moduleId, name := mt.value, qualifiedName := qual,
                  kind := if isCtor then "constructor" else "method",
                  exported := isExp, isDefault := false, isAsync := mAsync,
                  parentSymbolId := some cid, ownerClass := some className,
                  parameters := parseParamList tokens (m + 1) cp,
                  returnType := none, span := makeSpan filePath tokens m mClose,
                  bodyStart := mb + 1, bodyEnd := mClose, hasBody := true
                }
                m := mClose + 1
                continue
            m := m + 1
          classMethods := classMethods.insert className mMap
          i := closeB + 1
          continue

      i := i + 1

    let fw := detectJsxFramework imports.toList
    return ({
      path := filePath, moduleId, lang, lineCount, tokens,
      imports := imports.toList, exports := exports.toList, drafts := drafts.toList,
      localByName, classMethods, importedModByLocal, framework := fw
    }, modEdges.toList)

/-- Extract React / React Native / Solid JSX components from parsed `.tsx`/`.jsx` files. -/
private def extractJsxComponents (parsedFiles : List ParsedTsFile) :
    List ComponentNode × List ComponentEdge :=
  Id.run do
    -- Index candidate PascalCase function components across all files
    let mut compByModAndName : Std.HashMap String String := {}
    let mut compByNameGlobal : Std.HashMap String String := {}
    let mut candidates : Array (ParsedTsFile × TsSymbolDraft × String) := #[]
    for pf in parsedFiles do
      if !isJsxFile pf.path && pf.framework != "react-native" then continue
      let mut seenComp : Std.HashMap String Nat := {}
      for d in pf.drafts do
        if (d.kind == "function" || d.kind == "arrow-function") && isPascalCase d.name && d.bodyEnd > d.bodyStart then
          -- Verify body contains JSX tag `<Tag`
          let mut hasJsx := false
          for k in [d.bodyStart:min d.bodyEnd pf.tokens.size] do
            if pf.tokens[k]!.value == "<" && k + 1 < pf.tokens.size && pf.tokens[k + 1]!.kind == .ident then
              hasJsx := true; break
          if hasJsx then
            let (cid, sc) := allocUniqueId seenComp (makeComponentId pf.path d.name)
            seenComp := sc
            compByModAndName := compByModAndName.insert (pf.moduleId ++ "::" ++ d.name) cid
            if !compByNameGlobal.contains d.name then
              compByNameGlobal := compByNameGlobal.insert d.name cid
            candidates := candidates.push (pf, d, cid)

    let mut comps : Array ComponentNode := #[]
    let mut compEdges : Array ComponentEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}

    for (pf, d, cid) in candidates do
      let mut hooks : Std.HashSet String := {}
      let mut rNodes : Array ComponentRenderNode := #[]
      let mut rEdges : Array ComponentRenderEdge := #[]
      let rootId := makeComponentRenderNodeId cid 0 "root"
      rNodes := rNodes.push {
        id := rootId, kind := "root", label := "<" ++ d.name ++ " />",
        targetComponentId := some cid, targetComponentName := some d.name,
        span := some d.span
      }
      let bound := min d.bodyEnd pf.tokens.size
      for k in [d.bodyStart:bound] do
        let tok := pf.tokens[k]!
        -- Hooks (`useState`, `useEffect`, `createSignal`, `createMemo`, `createEffect`)
        if tok.kind == .ident && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
          if (tok.value.startsWith "use" && tok.value.length > 3) ||
             tok.value == "createSignal" || tok.value == "createMemo" || tok.value == "createEffect" then
            hooks := hooks.insert tok.value
        -- Rendered child JSX `<ChildName ...>`
        if tok.value == "<" && k + 1 < bound && pf.tokens[k + 1]!.kind == .ident then
          let tag := pf.tokens[k + 1]!.value
          if isPascalCase tag then
            let targetCid :=
              match pf.importedModByLocal.get? tag with
              | some tm => compByModAndName.get? (tm ++ "::" ++ tag)
              | none => compByModAndName.get? (pf.moduleId ++ "::" ++ tag) |>.orElse fun _ => compByNameGlobal.get? tag
            if targetCid != some cid then
              let childRid := makeComponentRenderNodeId cid rNodes.size "child"
              rNodes := rNodes.push {
                id := childRid, kind := "child", label := "<" ++ tag ++ " />",
                targetComponentId := targetCid, targetComponentName := some tag,
                span := some (makeSpan pf.path pf.tokens k (k + 1))
              }
              rEdges := rEdges.push {
                id := rootId ++ "->" ++ childRid ++ ":" ++ toString rEdges.size,
                fromId := rootId, toId := childRid
              }
              let eid := makeComponentEdgeId cid (targetCid.getD ("ext:" ++ tag)) tok.line "direct"
              if !edgeDedup.contains eid then
                edgeDedup := edgeDedup.insert eid
                compEdges := compEdges.push {
                  id := eid, fromComponentId := cid, toComponentId := targetCid,
                  toComponentName := tag, kind := "direct", condition := none,
                  propsPassed := [], line := tok.line, isExternal := targetCid.isNone
                }
      let props := d.parameters.map fun p => (p.splitOn ":").headD p |>.trimAscii.toString
      comps := comps.push {
        id := cid, moduleId := pf.moduleId, name := d.name, framework := pf.framework,
        props, emits := [], slots := [], hooks := dedupSorted hooks.toList,
        symbolId := some d.id, exported := d.exported, isDefaultExport := d.isDefault,
        span := d.span, renderNodes := rNodes.toList, renderEdges := rEdges.toList
      }
    return (comps.toList, compEdges.toList)

/-- Deterministic Lean 4 analyzer for TypeScript, JavaScript, React, React Native, and Solid. -/
def analyzeTypeScriptFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut known : Std.HashSet String := {}
    for f in sorted do known := known.insert f.path

    let mut parsed : Array ParsedTsFile := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut langs : Std.HashSet String := {}

    for f in sorted do
      let (pf, edges) := parseTsFile f known
      langs := langs.insert pf.lang
      parsed := parsed.push pf
      for e in edges do modEdges := modEdges.push e

    -- Build global exported symbol lookup by moduleId -> name -> symbolId
    let mut exportedByMod : Std.HashMap String (Std.HashMap String String) := {}
    for pf in parsed do
      let mut m : Std.HashMap String String := {}
      for d in pf.drafts do
        if d.exported then m := m.insert d.name d.id
      exportedByMod := exportedByMod.insert pf.moduleId m

    let mut modules : Array ModuleNode := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut callDedup : Std.HashSet String := {}

    for pf in parsed do
      for d in pf.drafts do
        if !d.hasBody then
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := d.isDefault, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := false, cfg := none
          }
        else
          -- Collect call edges & CFG
          let resolveCall : Array SourceToken → Nat → Nat → ResolvedBraceCall := fun toks s e =>
            Id.run do
              let bound := min e toks.size
              let mut best : Option SimpleCallRef := none
              let mut hasAwait := false
              for k in [s:bound] do
                let tk := toks[k]!
                if tk.kind == .ident && tk.value == "await" then hasAwait := true
                else if tk.kind == .ident && !tsControlKeywords.contains tk.value && k + 1 < bound && toks[k + 1]!.value == "(" then
                  let target? : Option (String × String) :=
                    match d.ownerClass.bind (fun oc => pf.classMethods.get? oc |>.bind (·.get? tk.value)) with
                    | some mid => some (mid, pf.moduleId)
                    | none =>
                        match pf.localByName.get? tk.value with
                        | some lid => some (lid, pf.moduleId)
                        | none =>
                            pf.importedModByLocal.get? tk.value |>.bind fun tm =>
                              exportedByMod.get? tm |>.bind (·.get? tk.value) |>.map fun tid => (tid, tm)
                  if best.isNone then
                    best := some { symbolId := target?.map (·.1), name := tk.value }
              return { call := best, isAwait := hasAwait }

          -- Scan body tokens directly for callEdges so we record every resolved call site deterministically
          let bound := min d.bodyEnd pf.tokens.size
          for k in [d.bodyStart:bound] do
            let tk := pf.tokens[k]!
            if tk.kind == .ident && !tsControlKeywords.contains tk.value && k + 1 < bound && pf.tokens[k + 1]!.value == "(" then
              let target? : Option (String × String) :=
                match d.ownerClass.bind (fun oc => pf.classMethods.get? oc |>.bind (·.get? tk.value)) with
                | some mid => some (mid, pf.moduleId)
                | none =>
                    match pf.localByName.get? tk.value with
                    | some lid => some (lid, pf.moduleId)
                    | none =>
                        pf.importedModByLocal.get? tk.value |>.bind fun tm =>
                          exportedByMod.get? tm |>.bind (·.get? tk.value) |>.map fun tid => (tid, tm)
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

          let stmts := parseBraceStatements pf.tokens d.bodyStart d.bodyEnd {
            filePath := pf.path, switchKeywords := ["switch"], loopKeywords := ["for", "while"],
            tryKeywords := ["try"], catchKeywords := ["catch"], throwKeywords := ["throw"],
            awaitKeywords := ["await"], allowBracelessControl := true, resolveCall
          }
          let cfg := buildGenericCfg d.id d.qualifiedName d.parameters stmts d.span
          symbols := symbols.push {
            id := d.id, moduleId := pf.moduleId, name := d.name, qualifiedName := d.qualifiedName,
            kind := d.kind, exported := d.exported, isDefaultExport := d.isDefault, isAsync := d.isAsync,
            parentSymbolId := d.parentSymbolId, parameters := d.parameters, returnType := d.returnType,
            span := d.span, hasControlFlow := true, cfg := some cfg
          }

      modules := modules.push {
        id := pf.moduleId, path := pf.path, directory := getDirectory pf.path,
        name := getBaseName pf.path, language := pf.lang, lineCount := pf.lineCount,
        imports := pf.imports, exports := pf.exports, symbolIds := pf.drafts.map (·.id)
      }

    let (components, componentEdges) := extractJsxComponents parsed.toList
    if components.any (fun c => c.framework == "react-native") then
      langs := langs.insert "react-native"

    return {
      languages := dedupSorted langs.toList
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
      components
      componentEdges
    }

end Flowshot.Codeflow.Analyzers.TypeScript
