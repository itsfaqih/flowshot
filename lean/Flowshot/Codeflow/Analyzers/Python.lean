import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Cfg

namespace Flowshot.Codeflow.Analyzers.Python

open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Cfg

private def lineIndent (ln : String) : Nat :=
  let cs := ln.toList.takeWhile fun c => c == ' ' || c == '\t'
  cs.foldl (fun acc c => acc + if c == '\t' then 4 else 1) 0

private def stripPyComment (ln : String) : String :=
  (ln.splitOn "#").headD ln |>.trimAscii.toString

private def pyControlKeywords : List String :=
  ["if", "elif", "else", "for", "while", "try", "except", "finally", "match", "case", "return", "raise", "with", "async", "def", "class", "assert", "yield", "pass", "break", "continue"]

private def extractPyCall (line : String) (symMap : Std.HashMap String (String × String)) : Option SimpleCallRef :=
  Id.run do
    let chars := line.toList.toArray
    let n := chars.size
    let mut i : Nat := 0
    while i < n do
      let c := chars[i]!
      if c.isAlpha || c == '_' then
        let start := i
        while i < n && (chars[i]!.isAlpha || chars[i]!.isDigit || chars[i]! == '_') do i := i + 1
        let name := String.ofList ((chars.extract start i).toList)
        let mut j := i
        while j < n && chars[j]! == ' ' do j := j + 1
        if j < n && chars[j]! == '(' && !pyControlKeywords.contains name then
          let sid := (symMap.get? name).map (·.1)
          return some { symbolId := sid, name }
      else
        i := i + 1
    return none

private def parsePyIndentBlock (filePath : String) (lines : Array String)
    (startIdx endIdx : Nat) (baseIndent : Nat) (symMap : Std.HashMap String (String × String))
    (fuel : Nat := 32) : List GenericStmt :=
  match fuel with
  | 0 => []
  | fuel' + 1 => Id.run do
    let mut stmts : Array GenericStmt := #[]
    let mut i := startIdx
    while i < endIdx do
      let raw := lines[i]!
      let trimmed := stripPyComment raw
      if trimmed.isEmpty then i := i + 1; continue
      let ind := lineIndent raw
      if ind < baseIndent then break
      let sp : SourceSpan := { file := filePath, startLine := i + 1, startCol := ind + 1, endLine := i + 1, endCol := raw.length + 1 }
      let findBlockEnd := fun (hdrIdx hdrInd : Nat) =>
        Id.run do
          let mut j := hdrIdx + 1
          while j < endIdx do
            let tr := stripPyComment lines[j]!
            if !tr.isEmpty && lineIndent lines[j]! <= hdrInd then break
            j := j + 1
          return j
      if trimmed.startsWith "if " then
        let bEnd := findBlockEnd i ind
        let cond := ((trimmed.drop 3).toString.splitOn ":").headD "" |>.trimAscii.toString
        let thenB := parsePyIndentBlock filePath lines (i + 1) bEnd (ind + 1) symMap fuel'
        let mut cur := bEnd
        let mut elseB : List GenericStmt := []
        while cur < endIdx do
          let nt := stripPyComment lines[cur]!
          if nt.isEmpty then cur := cur + 1; continue
          if lineIndent lines[cur]! != ind then break
          if nt.startsWith "elif " then
            let ebEnd := findBlockEnd cur ind
            let eCond := ((nt.drop 5).toString.splitOn ":").headD "" |>.trimAscii.toString
            let eSp : SourceSpan := { file := filePath, startLine := cur + 1, startCol := ind + 1, endLine := ebEnd, endCol := 1 }
            let eBody := parsePyIndentBlock filePath lines (cur + 1) ebEnd (ind + 1) symMap fuel'
            elseB := elseB ++ [.ifStmt (if eCond.isEmpty then "elif" else eCond) eSp eBody []]
            cur := max (cur + 1) ebEnd
          else if nt.startsWith "else:" then
            let ebEnd := findBlockEnd cur ind
            elseB := elseB ++ parsePyIndentBlock filePath lines (cur + 1) ebEnd (ind + 1) symMap fuel'
            cur := max (cur + 1) ebEnd
            break
          else break
        stmts := stmts.push (.ifStmt (if cond.isEmpty then "cond" else cond) sp thenB elseB)
        i := max (i + 1) cur
      else if trimmed.startsWith "match " then
        let bEnd := findBlockEnd i ind
        let expr := ((trimmed.drop 6).toString.splitOn ":").headD "" |>.trimAscii.toString
        let mut cases : Array (String × Bool × List GenericStmt) := #[]
        let mut cur := i + 1
        while cur < bEnd do
          let ct := stripPyComment lines[cur]!
          if ct.isEmpty then cur := cur + 1; continue
          let cInd := lineIndent lines[cur]!
          if ct.startsWith "case " then
            let cbEnd := findBlockEnd cur cInd
            let lbl := ((ct.drop 5).toString.splitOn ":").headD "" |>.trimAscii.toString
            let isDef := lbl == "_"
            let cBody := parsePyIndentBlock filePath lines (cur + 1) cbEnd (cInd + 1) symMap fuel'
            cases := cases.push (if lbl.isEmpty then "case" else lbl, isDef, cBody)
            cur := max (cur + 1) cbEnd
          else cur := cur + 1
        stmts := stmts.push (.switchStmt (if expr.isEmpty then "match" else expr) sp cases.toList)
        i := max (i + 1) bEnd
      else if trimmed.startsWith "for " || trimmed.startsWith "async for " || trimmed.startsWith "while " then
        let bEnd := findBlockEnd i ind
        let hdr := (trimmed.splitOn ":").headD trimmed |>.trimAscii.toString
        let body := parsePyIndentBlock filePath lines (i + 1) bEnd (ind + 1) symMap fuel'
        stmts := stmts.push (.loopStmt hdr sp body)
        i := max (i + 1) bEnd
      else if trimmed.startsWith "try:" then
        let bEnd := findBlockEnd i ind
        let body := parsePyIndentBlock filePath lines (i + 1) bEnd (ind + 1) symMap fuel'
        let mut cur := bEnd
        let mut catchLbl : Option String := none
        let mut catchSp : Option SourceSpan := none
        let mut catchBody : List GenericStmt := []
        let mut finSp : Option SourceSpan := none
        let mut finBody : List GenericStmt := []
        while cur < endIdx do
          let nt := stripPyComment lines[cur]!
          if nt.isEmpty then cur := cur + 1; continue
          if lineIndent lines[cur]! != ind then break
          if nt.startsWith "except" then
            let cbEnd := findBlockEnd cur ind
            catchLbl := some ((nt.splitOn ":").headD "except" |>.trimAscii.toString)
            catchSp := some { file := filePath, startLine := cur + 1, startCol := ind + 1, endLine := cbEnd, endCol := 1 }
            catchBody := catchBody ++ parsePyIndentBlock filePath lines (cur + 1) cbEnd (ind + 1) symMap fuel'
            cur := max (cur + 1) cbEnd
          else if nt.startsWith "finally:" then
            let fbEnd := findBlockEnd cur ind
            finSp := some { file := filePath, startLine := cur + 1, startCol := ind + 1, endLine := fbEnd, endCol := 1 }
            finBody := parsePyIndentBlock filePath lines (cur + 1) fbEnd (ind + 1) symMap fuel'
            cur := max (cur + 1) fbEnd
            break
          else break
        stmts := stmts.push (.tryStmt sp body catchLbl catchSp catchBody finSp finBody)
        i := max (i + 1) cur
      else if trimmed.startsWith "return" then
        stmts := stmts.push (.ret trimmed sp (extractPyCall ((trimmed.drop 6).toString) symMap))
        i := i + 1
      else if trimmed.startsWith "raise" then
        stmts := stmts.push (.thrw trimmed sp)
        i := i + 1
      else
        let isAw := (trimmed.splitOn "await ").length > 1
        stmts := stmts.push (.simple trimmed sp (extractPyCall trimmed symMap) isAw)
        i := i + 1
    return stmts.toList

private structure PyFnDraft where
  sym : SymbolNode
  filePath : String
  lines : Array String
  bodyStart : Nat
  bodyEnd : Nat
  bodyIndent : Nat

/-- Deterministic Lean 4 analyzer for Python (`.py`). -/
def analyzePythonFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut pathByModule : Std.HashMap String String := {}
    for f in sorted do
      let noExt := if f.path.toLower.endsWith ".py" then (f.path.dropEnd 3).toString else f.path
      let dotted := noExt.replace "/" "."
      pathByModule := pathByModule.insert dotted f.path
      let base := getBaseName noExt
      if !pathByModule.contains base then pathByModule := pathByModule.insert base f.path

    let mut modules : Array ModuleNode := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut edgeDedup : Std.HashSet String := {}
    let mut staticSymbols : Array SymbolNode := #[]
    let mut fnDrafts : Array PyFnDraft := #[]
    let mut fnByName : Std.HashMap String (String × String) := {}

    for f in sorted do
      let filePath := f.path
      let moduleId := makeModuleId filePath
      let lines := (f.content.splitOn "\n").toArray
      let n := lines.size
      let mut imports : Array ModuleImport := #[]
      let mut exports : Array ModuleExport := #[]
      let mut symIds : Array String := #[]
      let mut seenIds : Std.HashMap String Nat := {}
      let mut curClass : Option (String × String × Nat) := none

      let mut i : Nat := 0
      while i < n do
        let raw := lines[i]!
        let trimmed := stripPyComment raw
        if trimmed.isEmpty then i := i + 1; continue
        let ind := lineIndent raw
        if let some (_, _, cInd) := curClass then
          if ind <= cInd then curClass := none
        let sp : SourceSpan := { file := filePath, startLine := i + 1, startCol := ind + 1, endLine := i + 1, endCol := raw.length + 1 }

        if trimmed.startsWith "import " || trimmed.startsWith "from " then
          let spec :=
            if trimmed.startsWith "from " then
              ((trimmed.drop 5).toString.splitOn " import ").headD "" |>.trimAscii.toString
            else
              ((trimmed.drop 7).toString.splitOn " as ").headD "" |>.splitOn "," |>.headD "" |>.trimAscii.toString
          let cleanSpec := String.ofList (spec.toList.dropWhile (· == '.'))
          let target? := pathByModule.get? cleanSpec |>.orElse fun _ => pathByModule.get? ((cleanSpec.splitOn ".").reverse.headD cleanSpec)
          let rMod := target?.map makeModuleId
          imports := imports.push { specifier := spec, resolvedModuleId := rMod, isExternal := rMod.isNone, isTypeOnly := false, specifiers := [], span := sp }
          if let some tm := rMod then
            let eid := makeModuleEdgeId moduleId tm "import"
            if tm != moduleId && !edgeDedup.contains eid then
              edgeDedup := edgeDedup.insert eid
              modEdges := modEdges.push { id := eid, fromModuleId := moduleId, toModuleId := tm, kind := "import", specifiers := [cleanSpec], line := i + 1 }
          i := i + 1; continue

        if trimmed.startsWith "class " then
          let rest := (trimmed.drop 6).toString
          let cname := String.ofList (rest.toList.takeWhile fun c => c.isAlpha || c.isDigit || c == '_')
          if !cname.isEmpty then
            let (cid, s') := allocUniqueId seenIds (makeSymbolId filePath cname)
            seenIds := s'
            let exp := !cname.startsWith "_"
            staticSymbols := staticSymbols.push {
              id := cid, moduleId, name := cname, qualifiedName := cname, kind := "class",
              exported := exp, isDefaultExport := false, isAsync := false,
              parentSymbolId := none, parameters := [], returnType := none,
              span := sp, hasControlFlow := false, cfg := none
            }
            symIds := symIds.push cid
            if exp then exports := exports.push { name := cname, localName := cname, symbolId := some cid, kind := "named", fromSpecifier := none, span := sp }
            curClass := some (cname, cid, ind)
          i := i + 1; continue

        if trimmed.startsWith "def " || trimmed.startsWith "async def " then
          let isAsync := trimmed.startsWith "async def "
          let rest := (trimmed.drop (if isAsync then 10 else 4)).toString
          let fname := String.ofList (rest.toList.takeWhile fun c => c.isAlpha || c.isDigit || c == '_')
          let rawParams :=
            match rest.splitOn "(" with
            | _ :: pRest :: _ => (pRest.splitOn ")").headD ""
            | _ => ""
          let params := if rawParams.trimAscii.toString.isEmpty then [] else (rawParams.splitOn ",").map (·.trimAscii.toString)
          let mut bEnd := i + 1
          while bEnd < n do
            let tr := stripPyComment lines[bEnd]!
            if !tr.isEmpty && lineIndent lines[bEnd]! <= ind then break
            bEnd := bEnd + 1
          if !fname.isEmpty then
            let (qual, kind, parentId) := match curClass with
              | some (cn, cid, _) => (cn ++ "." ++ fname, if fname == "__init__" then "constructor" else "method", some cid)
              | none => (fname, "function", none)
            let (sid, s') := allocUniqueId seenIds (makeSymbolId filePath qual)
            seenIds := s'
            let exp := !fname.startsWith "_"
            let fnSpan : SourceSpan := { file := filePath, startLine := i + 1, startCol := ind + 1, endLine := max (i + 1) bEnd, endCol := 1 }
            let baseSym : SymbolNode := {
              id := sid, moduleId, name := fname, qualifiedName := qual, kind,
              exported := exp, isDefaultExport := false, isAsync,
              parentSymbolId := parentId, parameters := params, returnType := none,
              span := fnSpan, hasControlFlow := true, cfg := none
            }
            if !fnByName.contains fname then fnByName := fnByName.insert fname (sid, moduleId)
            fnDrafts := fnDrafts.push { sym := baseSym, filePath, lines, bodyStart := i + 1, bodyEnd := bEnd, bodyIndent := ind + 1 }
            symIds := symIds.push sid
            if exp && parentId.isNone then
              exports := exports.push { name := fname, localName := qual, symbolId := some sid, kind := "named", fromSpecifier := none, span := fnSpan }
          i := max (i + 1) bEnd; continue

        i := i + 1

      modules := modules.push {
        id := moduleId, path := filePath, directory := getDirectory filePath, name := getBaseName filePath,
        language := "python", lineCount := n, imports := imports.toList, exports := exports.toList,
        symbolIds := symIds.toList
      }

    let mut symbols := staticSymbols
    let mut callEdges : Array CallEdge := #[]
    let mut callDedup : Std.HashSet String := {}
    for d in fnDrafts do
      let stmts := parsePyIndentBlock d.filePath d.lines d.bodyStart d.bodyEnd d.bodyIndent fnByName
      let cfg := buildGenericCfg d.sym.id d.sym.qualifiedName d.sym.parameters stmts d.sym.span
      for lnIdx in [d.bodyStart:min d.bodyEnd d.lines.size] do
        let trimmed := stripPyComment d.lines[lnIdx]!
        if let some cref := extractPyCall trimmed fnByName then
          if let some (tid, tmod) := fnByName.get? cref.name then
            if tid != d.sym.id then
              let eid := makeCallEdgeId d.sym.id tid (lnIdx + 1) cref.name
              if !callDedup.contains eid then
                callDedup := callDedup.insert eid
                callEdges := callEdges.push {
                  id := eid, fromSymbolId := d.sym.id, toSymbolId := tid,
                  fromModuleId := d.sym.moduleId, toModuleId := tmod,
                  callSiteName := cref.name, isCrossFile := tmod != d.sym.moduleId,
                  isAsync := (trimmed.splitOn "await ").length > 1, line := lnIdx + 1
                }
      symbols := symbols.push { d.sym with cfg := some cfg }

    return {
      languages := ["python"]
      modules := modules.toList
      moduleEdges := modEdges.toList
      symbols := symbols.toList
      callEdges := callEdges.toList
    }

end Flowshot.Codeflow.Analyzers.Python
