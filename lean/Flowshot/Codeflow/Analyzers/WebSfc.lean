import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Lexer
import Flowshot.Codeflow.Cfg

namespace Flowshot.Codeflow.Analyzers.WebSfc

open Flowshot.Tree (dedupSorted)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Lexer
open Flowshot.Codeflow.Cfg

private def stemToComponentName (filePath ext : String) : String :=
  let base := getBaseName filePath
  let stripped := if base.toLower.endsWith ext then (base.dropEnd ext.length).toString else base
  let noPlus := if stripped.startsWith "+" then (stripped.drop 1).toString else stripped
  let parts := noPlus.splitOn "-" |>.flatMap (·.splitOn "_") |>.flatMap (·.splitOn ".")
  let mapped := parts.filterMap fun p =>
    match p.toList with
    | [] => none
    | c :: rest => some (String.ofList (c.toUpper :: rest))
  let joined := String.join mapped
  if joined.isEmpty then "Component" else joined

private def extractTagBody (content openTag closeTag : String) : Option (String × Nat) :=
  match content.splitOn openTag with
  | [] | [_] => none
  | before :: afterHead :: afterTail =>
      let rest := String.intercalate openTag (afterHead :: afterTail)
      match rest.splitOn ">" with
      | [] | [_] => none
      | attrs :: bodyParts =>
          let afterOpen := String.intercalate ">" bodyParts
          let body := (afterOpen.splitOn closeTag).headD ""
          let startLine := (before.splitOn "\n").length + (attrs.splitOn "\n").length - 1
          some (body, max 1 startLine)

/-- Keep only the line breaks, so code after this text keeps its line number. -/
private def onlyNewlines (s : String) : String :=
  String.join (List.replicate ((s.splitOn "\n").length - 1) "\n")

/-- The value of `src="…"` in a tag's attributes. -/
private def srcAttribute (attrs : String) : Option String :=
  match attrs.splitOn "src=\"" with
  | _ :: after :: _ => some ((after.splitOn "\"").headD "")
  | _ => none

/-- Every `<script>` body of a markup text, at its own line, with everything else blanked. A script
    that points to a file (`<script src="./x.ts">`) counts as an import of that file. -/
private def scriptsOf (markup : String) : String :=
  match markup.splitOn "<script" with
  | [] => ""
  | before :: pieces =>
      onlyNewlines before ++ String.join (pieces.map fun piece =>
        match piece.splitOn ">" with
        | [] | [_] => onlyNewlines piece
        | attrs :: more =>
            let inner := String.intercalate ">" more
            let parts := inner.splitOn "</script>"
            let linked := match srcAttribute attrs with
              | some src => if src.startsWith "." || src.startsWith "@/" then "import \"" ++ src ++ "\";" else ""
              | none => ""
            onlyNewlines attrs ++ linked ++ parts.headD "" ++ "\n;" ++
              -- the added line break stands for one of the breaks after the script
              ((onlyNewlines (String.intercalate "</script>" (parts.drop 1))).drop 1).toString)

/-- An Astro file as (code, markup): the code between the `---` fences plus every `<script>`, and the
    template under it. Both keep the line numbers of the file. -/
private def splitAstro (content : String) : String × String :=
  if !content.trimAsciiStart.toString.startsWith "---" then (scriptsOf content, content)
  else
    match content.splitOn "---" with
    | before :: code :: rest =>
        let markup := String.intercalate "---" rest
        let front := onlyNewlines before ++ code
        (front ++ ";" ++ scriptsOf markup, onlyNewlines (before ++ code) ++ markup)
    | _ => (scriptsOf content, content)

private def isPascalTag (s : String) : Bool :=
  match s.toList with
  | c :: _ => c.isUpper
  | [] => false

private def parseSfcScript (filePath moduleId compName : String) (scriptBody : String)
    (scriptStartLine : Nat) (known : Std.HashSet String) (isSvelte : Bool) :
    List ModuleImport × List ModuleEdge × List SymbolNode × List String × Std.HashMap String String :=
  Id.run do
    let padded := String.join (List.replicate (scriptStartLine - 1) "\n") ++ scriptBody
    let tokens := lexBraceLanguage padded {
      lineComments := ["//"], blockComments := true, singleQuoteStrings := true,
      backtickStrings := true, dollarIdent := true
    }
    let n := tokens.size
    let mut imports : Array ModuleImport := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let mut symbols : Array SymbolNode := #[]
    let mut hooks : Std.HashSet String := {}
    let mut importedByLocal : Std.HashMap String String := {}
    let mut seenIds : Std.HashMap String Nat := {}

    let resolveSpec := fun (spec : String) =>
      if !spec.startsWith "." && !spec.startsWith "$lib/" && !spec.startsWith "@/" then none
      else
        let raw :=
          if spec.startsWith "$lib/" then "src/lib/" ++ (spec.drop 5).toString
          else if spec.startsWith "@/" then "src/" ++ (spec.drop 2).toString
          else
            let d := getDirectory filePath
            if d == "." then spec else d ++ "/" ++ spec
        let norm := normalizePath raw
        let cands := [norm, norm ++ ".svelte", norm ++ ".vue", norm ++ ".astro", norm ++ ".ts", norm ++ ".js"]
        cands.find? (fun c => known.contains c)

    let mut i : Nat := 0
    while i < n do
      let tok := tokens[i]!
      if tok.kind == .eof then break

      -- Dynamic `import("./...")`
      if tok.kind == .ident && tok.value == "import" && i + 2 < n &&
         tokens[i + 1]!.value == "(" && tokens[i + 2]!.kind == .str then
        let spec := stripStringQuotes tokens[i + 2]!.value
        let resolved := resolveSpec spec
        let rMod := resolved.map makeModuleId
        let sp := makeSpan filePath tokens i (min (i + 3) (n - 1))
        imports := imports.push {
          specifier := spec, resolvedModuleId := rMod,
          isExternal := rMod.isNone && !spec.startsWith ".", isTypeOnly := false,
          specifiers := [], span := sp
        }
        if let some tm := rMod then
          let eid := makeModuleEdgeId moduleId tm "dynamic-import"
          if tm != moduleId && !edgeDedup.contains eid then
            edgeDedup := edgeDedup.insert eid
            modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "dynamic-import", specifiers := [], line := sp.startLine }
        i := i + 3
        continue

      -- Static `import ... from "..."`
      if tok.kind == .ident && tok.value == "import" then
        let startIdx := i
        let mut cur := i + 1
        let mut isTypeOnly := false
        if cur < n && tokens[cur]!.value == "type" then isTypeOnly := true; cur := cur + 1
        -- `import "./x"` has no names and no `from`
        if cur < n && tokens[cur]!.kind == .str then
          let spec := stripStringQuotes tokens[cur]!.value
          let rMod := (resolveSpec spec).map makeModuleId
          let sp := makeSpan filePath tokens startIdx cur
          imports := imports.push {
            specifier := spec, resolvedModuleId := rMod,
            isExternal := rMod.isNone && !spec.startsWith ".", isTypeOnly := false,
            specifiers := [], span := sp
          }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [], line := sp.startLine }
          i := cur + 1
          continue
        let mut specs : Array ImportSpecifier := #[]
        while cur < n && tokens[cur]!.value != "from" && tokens[cur]!.value != ";" && tokens[cur]!.kind != .eof do
          if tokens[cur]!.value == "{" then
            let cb := findMatchingDelimiter tokens cur "{" "}" n
            let mut k := cur + 1
            while k < cb do
              if tokens[k]!.value == "type" && k + 1 < cb && tokens[k + 1]!.kind == .ident then k := k + 1
              if k < cb && tokens[k]!.kind == .ident then
                let imp := tokens[k]!.value
                let mut loc := imp
                if k + 2 < cb && tokens[k + 1]!.value == "as" && tokens[k + 2]!.kind == .ident then
                  loc := tokens[k + 2]!.value; k := k + 3
                else k := k + 1
                specs := specs.push { imported := imp, localName := loc, kind := "named", isTypeOnly }
              else k := k + 1
            cur := cb + 1
          else if tokens[cur]!.kind == .ident && tokens[cur]!.value != "as" then
            specs := specs.push { imported := "default", localName := tokens[cur]!.value, kind := "default", isTypeOnly }
            cur := cur + 1
          else cur := cur + 1
        if cur + 1 < n && tokens[cur]!.value == "from" && tokens[cur + 1]!.kind == .str then
          let spec := stripStringQuotes tokens[cur + 1]!.value
          let resolved := resolveSpec spec
          let rMod := resolved.map makeModuleId
          let sp := makeSpan filePath tokens startIdx (cur + 1)
          if let some tm := rMod then
            for s in specs do importedByLocal := importedByLocal.insert s.localName tm
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := specs.toList.map (·.localName), line := sp.startLine }
          imports := imports.push {
            specifier := spec, resolvedModuleId := rMod,
            isExternal := rMod.isNone && !spec.startsWith ".", isTypeOnly,
            specifiers := specs.toList, span := sp
          }
          i := cur + 2
          continue
        i := max (i + 1) cur
        continue

      -- Svelte runes & Vue composables
      if tok.kind == .ident && i + 1 < n && tokens[i + 1]!.value == "(" then
        if isSvelte && (tok.value == "$state" || tok.value == "$derived" || tok.value == "$effect" ||
            tok.value == "$props" || tok.value == "onMount" || tok.value == "onDestroy") then
          hooks := hooks.insert tok.value
        else if !isSvelte && (tok.value == "ref" || tok.value == "reactive" || tok.value == "computed" ||
            tok.value == "watch" || tok.value == "onMounted" || tok.value == "defineProps" || tok.value == "defineEmits") then
          hooks := hooks.insert tok.value

      -- Script functions `function name(...) { ... }`
      if tok.kind == .ident && tok.value == "function" && i + 1 < n && tokens[i + 1]!.kind == .ident then
        let fnName := tokens[i + 1]!.value
        let isAsync := i > 0 && tokens[i - 1]!.value == "async"
        let mut cur := i + 2
        if cur < n && tokens[cur]!.value == "(" then
          let cp := findMatchingDelimiter tokens cur "(" ")" n
          let mut ob := cp + 1
          while ob < n && tokens[ob]!.value != "{" && tokens[ob]!.value != ";" do ob := ob + 1
          if ob < n && tokens[ob]!.value == "{" then
            let cb := findMatchingDelimiter tokens ob "{" "}" n
            let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath fnName)
            seenIds := s'
            let sp := makeSpan filePath tokens i cb
            let stmts := parseBraceStatements tokens (ob + 1) cb {
              filePath, allowBracelessControl := true,
              resolveCall := fun _ _ _ => { call := none, isAwait := false }
            }
            let cfg := buildGenericCfg sid (compName ++ "." ++ fnName) [] stmts sp
            symbols := symbols.push {
              id := sid, moduleId, name := fnName, qualifiedName := compName ++ "." ++ fnName,
              kind := "function", exported := false, isDefaultExport := false, isAsync,
              parentSymbolId := none, parameters := [], returnType := none,
              span := sp, hasControlFlow := true, cfg := some cfg
            }
            i := cb + 1
            continue

      i := i + 1

    return (imports.toList, modEdges.toList, symbols.toList, dedupSorted hooks.toList, importedByLocal)

private def extractMarkupChildren (filePath cmpId compName markup : String)
    (importedByLocal : Std.HashMap String String) (compByModId : Std.HashMap String (String × String)) :
    List ComponentRenderNode × List ComponentRenderEdge × List ComponentEdge :=
  Id.run do
    let mut rNodes : Array ComponentRenderNode := #[]
    let mut rEdges : Array ComponentRenderEdge := #[]
    let mut cEdges : Array ComponentEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let rootSpan : SourceSpan := { file := filePath, startLine := 1, startCol := 1, endLine := max 1 (countLines markup), endCol := 1 }
    let rootId := makeComponentRenderNodeId cmpId 0 "root"
    rNodes := rNodes.push {
      id := rootId, kind := "root", label := "<" ++ compName ++ " />",
      targetComponentId := some cmpId, targetComponentName := some compName, span := some rootSpan
    }
    let lines := markup.splitOn "\n"
    let mut lineNo : Nat := 1
    for ln in lines do
      let parts := (ln.splitOn "<").drop 1
      for part in parts do
        if part.startsWith "/" || part.startsWith "!" then continue
        let tagChars := part.toList.takeWhile fun c => c.isAlpha || c.isDigit || c == '-' || c == '_' || c == ':'
        let tag := String.ofList tagChars
        if tag.isEmpty then continue
        if isPascalTag tag || importedByLocal.contains tag then
          let target? := importedByLocal.get? tag |>.bind fun tm => compByModId.get? tm
          let targetCid := target?.map (·.1)
          let displayName := (target?.map (·.2)).getD tag
          if targetCid != some cmpId then
            let sp : SourceSpan := { file := filePath, startLine := lineNo, startCol := 1, endLine := lineNo, endCol := 1 }
            let childRid := makeComponentRenderNodeId cmpId rNodes.size "child"
            rNodes := rNodes.push {
              id := childRid, kind := "child", label := "<" ++ displayName ++ " />",
              targetComponentId := targetCid, targetComponentName := some displayName, span := some sp
            }
            rEdges := rEdges.push {
              id := rootId ++ "->" ++ childRid ++ ":" ++ toString rEdges.size,
              fromId := rootId, toId := childRid
            }
            let eid := makeComponentEdgeId cmpId (targetCid.getD ("ext:" ++ displayName)) lineNo "direct"
            if !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              cEdges := cEdges.push {
                id := eid, fromComponentId := cmpId, toComponentId := targetCid,
                toComponentName := displayName, kind := "direct", condition := none,
                propsPassed := [], line := lineNo, isExternal := targetCid.isNone
              }
      lineNo := lineNo + 1
    return (rNodes.toList, rEdges.toList, cEdges.toList)

/-- Deterministic Lean 4 analyzer for Svelte 4/5 (`.svelte`), Vue 3 (`.vue`) and Astro (`.astro`) files. -/
def analyzeSfcFiles (files : List VirtualFile) (framework : String) : LanguageAnalysisResult :=
  Id.run do
    let isSvelte := framework == "svelte"
    let isAstro := framework == "astro"
    let ext := "." ++ framework
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut known : Std.HashSet String := {}
    let mut compByModId : Std.HashMap String (String × String) := {}
    for f in sorted do
      known := known.insert f.path
      let mid := makeModuleId f.path
      let cname := stemToComponentName f.path ext
      compByModId := compByModId.insert mid (makeComponentId f.path cname, cname)

    let mut modules : Array ModuleNode := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut components : Array ComponentNode := #[]
    let mut compEdges : Array ComponentEdge := #[]

    for f in sorted do
      let mid := makeModuleId f.path
      let cname := stemToComponentName f.path ext
      let cid := makeComponentId f.path cname
      let lc := countLines f.content
      let rootSpan : SourceSpan := { file := f.path, startLine := 1, startCol := 1, endLine := max 1 lc, endCol := 1 }
      let (imps, mEdges, syms, hooks, impByLocal) :=
        if isAstro then parseSfcScript f.path mid cname (splitAstro f.content).1 1 known false
        else match extractTagBody f.content "<script" "</script>" with
        | some (body, sl) => parseSfcScript f.path mid cname body sl known isSvelte
        | none => ([], [], [], [], {})
      let markup :=
        if isSvelte then f.content
        else if isAstro then (splitAstro f.content).2
        else match extractTagBody f.content "<template" "</template>" with
             | some (body, _) => body
             | none => ""
      let (rNodes, rEdges, cEdges) := extractMarkupChildren f.path cid cname markup impByLocal compByModId
      for e in mEdges do modEdges := modEdges.push e
      for s in syms do symbols := symbols.push s
      for ce in cEdges do compEdges := compEdges.push ce
      components := components.push {
        id := cid, moduleId := mid, name := cname, framework,
        props := [], emits := [], slots := [], hooks,
        symbolId := syms.head?.map (·.id), exported := true, isDefaultExport := true,
        span := rootSpan, renderNodes := rNodes, renderEdges := rEdges
      }
      modules := modules.push {
        id := mid, path := f.path, directory := getDirectory f.path, name := getBaseName f.path,
        language := framework, lineCount := lc, imports := imps,
        exports := [{ name := "default", localName := cname, symbolId := syms.head?.map (·.id), kind := "default", fromSpecifier := none, span := rootSpan }],
        symbolIds := syms.map (·.id)
      }

    return {
      languages := [framework]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      components := components.toList
      componentEdges := compEdges.toList
    }

end Flowshot.Codeflow.Analyzers.WebSfc
