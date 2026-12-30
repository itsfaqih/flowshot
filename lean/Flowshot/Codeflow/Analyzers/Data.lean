import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Codeflow.Types

namespace Flowshot.Codeflow.Analyzers.Data

open Lean (Json)
open Flowshot.Codeflow.Types

private def stripJsonComments (raw : String) : String :=
  let lines := raw.splitOn "\n"
  String.intercalate "\n" (lines.map fun ln =>
    if ln.trimAsciiStart.toString.startsWith "//" then "" else ln)

private partial def collectJsonTree (filePath docId : String) (j : Json)
    (key path : String) (depth : Nat) (parentId : Option String)
    (acc : Array DataTreeNode) : String × Array DataTreeNode :=
  let nid := makeDataNodeId filePath path
  let sp : SourceSpan := { file := filePath, startLine := 1, startCol := 1, endLine := 1, endCol := 1 }
  match j with
  | .obj kvs =>
      let entries := (kvs.toList.toArray.qsort (fun a b => a.1 < b.1)).toList
      let initNode : DataTreeNode := {
        id := nid, documentId := docId, key, path, kind := if depth == 0 then "document" else "object",
        valuePreview := some (toString entries.length ++ " keys"), depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      }
      let idx := acc.size
      let acc1 := acc.push initNode
      let (childIds, acc2) := entries.foldl (fun (cids, a) (k, v) =>
        let childPath := if path == "$" then "$." ++ k else path ++ "." ++ k
        let (cid, a') := collectJsonTree filePath docId v k childPath (depth + 1) (some nid) a
        (cids ++ [cid], a')) ([], acc1)
      (nid, acc2.set! idx { initNode with childIds })
  | .arr items =>
      let initNode : DataTreeNode := {
        id := nid, documentId := docId, key, path, kind := "array",
        valuePreview := some (toString items.size ++ " items"), depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      }
      let idx := acc.size
      let acc1 := acc.push initNode
      let capped := items.toList.take 40
      let (childIds, acc2) := capped.zipIdx.foldl (fun (cids, a) (v, i) =>
        let childPath := path ++ "[" ++ toString i ++ "]"
        let (cid, a') := collectJsonTree filePath docId v ("[" ++ toString i ++ "]") childPath (depth + 1) (some nid) a
        (cids ++ [cid], a')) ([], acc1)
      (nid, acc2.set! idx { initNode with childIds })
  | .str s =>
      (nid, acc.push {
        id := nid, documentId := docId, key, path, kind := "string",
        valuePreview := some (compactText s 40), depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      })
  | .num n =>
      (nid, acc.push {
        id := nid, documentId := docId, key, path, kind := "number",
        valuePreview := some (toString n), depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      })
  | .bool b =>
      (nid, acc.push {
        id := nid, documentId := docId, key, path, kind := "boolean",
        valuePreview := some (if b then "true" else "false"), depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      })
  | .null =>
      (nid, acc.push {
        id := nid, documentId := docId, key, path, kind := "null",
        valuePreview := some "null", depth, parentId, childIds := [],
        anchor := none, aliasTarget := none, span := sp
      })

def analyzeJsonFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut docs : Array DataTreeDocument := #[]
    let mut diags : Array AnalyzerDiagnostic := #[]
    for f in sorted do
      let docId := makeDataDocId f.path
      let parsedJson :=
        match Json.parse f.content with
        | .ok j => Except.ok j
        | .error _ => Json.parse (stripJsonComments f.content)
      match parsedJson with
      | .ok j =>
          let (rootId, nodes) := collectJsonTree f.path docId j (getBaseName f.path) "$" 0 none #[]
          docs := docs.push {
            id := docId, path := f.path, name := getBaseName f.path, format := "json",
            lineCount := countLines f.content, rootNodeId := rootId,
            nodes := nodes.toList, links := []
          }
      | .error err =>
          diags := diags.push { severity := "warning", file := f.path, line := 1, message := err }
    return { languages := ["json"], dataTrees := docs.toList, diagnostics := diags.toList }

private def yamlIndent (ln : String) : Nat :=
  (ln.toList.takeWhile (· == ' ')).length

def analyzeYamlFiles (files : List VirtualFile) : LanguageAnalysisResult :=
  Id.run do
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut docs : Array DataTreeDocument := #[]
    for f in sorted do
      let docId := makeDataDocId f.path
      let rootId := makeDataNodeId f.path "$"
      let lines := (f.content.splitOn "\n").toArray
      let rootSpan : SourceSpan := { file := f.path, startLine := 1, startCol := 1, endLine := max 1 lines.size, endCol := 1 }
      let mut nodes : Array DataTreeNode := #[{
        id := rootId, documentId := docId, key := getBaseName f.path, path := "$", kind := "document",
        valuePreview := some "YAML", depth := 0, parentId := none, childIds := [],
        anchor := none, aliasTarget := none, span := rootSpan
      }]
      -- Stack of `(indent, nodeIdx, path)`
      let mut stack : List (Int × Nat × String) := [(-1, 0, "$")]
      let mut nodeByKey : Std.HashMap String String := {}
      let mut pendingDeps : Array (String × String × String) := #[] -- (fromId, targetKey, label)
      let mut inDependsFor : Option (Nat × String) := none -- (indent, ownerNodeId)

      for lineIdx in [0:lines.size] do
        let raw := lines[lineIdx]!
        let trimmed := (raw.splitOn "#").headD raw |>.trimAscii.toString
        if trimmed.isEmpty || trimmed == "---" || trimmed == "..." then continue
        let ind : Int := Int.ofNat (yamlIndent raw)
        if let some (dInd, _) := inDependsFor then
          if ind <= Int.ofNat dInd then inDependsFor := none
        let sp : SourceSpan := { file := f.path, startLine := lineIdx + 1, startCol := Int.toNat ind + 1, endLine := lineIdx + 1, endCol := raw.length + 1 }

        -- Sequence item `- value`
        if trimmed.startsWith "- " then
          let val := (trimmed.drop 2).toString.trimAscii.toString
          if let some (_, ownerId) := inDependsFor then
            pendingDeps := pendingDeps.push (ownerId, val, "depends_on")
          continue

        -- Mapping `key: value`
        match trimmed.splitOn ":" with
        | kRaw :: vRest :: vTail =>
            let key := kRaw.trimAscii.toString
            if key.isEmpty then continue
            let val := (String.intercalate ":" (vRest :: vTail)).trimAscii.toString
            while !stack.isEmpty do
              match stack with
              | (sInd, _, _) :: rest => if sInd >= ind then stack := rest else break
              | [] => break
            let (parentIdx, parentPath) := match stack with | (_, pi, pp) :: _ => (pi, pp) | [] => (0, "$")
            let parentId := nodes[parentIdx]!.id
            let depth := nodes[parentIdx]!.depth + 1
            let path := if parentPath == "$" then "$." ++ key else parentPath ++ "." ++ key
            let nid := makeDataNodeId f.path path
            let kind := if val.isEmpty then "object" else "string"
            let node : DataTreeNode := {
              id := nid, documentId := docId, key, path, kind,
              valuePreview := if val.isEmpty then some "section" else some (compactText val 40),
              depth, parentId := some parentId, childIds := [],
              anchor := none, aliasTarget := none, span := sp
            }
            let newIdx := nodes.size
            nodes := nodes.push node
            let pNode := nodes[parentIdx]!
            nodes := nodes.set! parentIdx { pNode with childIds := pNode.childIds ++ [nid] }
            if !nodeByKey.contains key then nodeByKey := nodeByKey.insert key nid
            if key == "depends_on" || key == "needs" then
              inDependsFor := some (Int.toNat ind, parentId)
            stack := (ind, newIdx, path) :: stack
        | _ => pure ()

      let mut links : Array DataTreeLink := #[]
      for (fromId, targetKey, lbl) in pendingDeps do
        if let some tid := nodeByKey.get? targetKey then
          if tid != fromId then
            links := links.push {
              id := "dlink:" ++ fromId ++ "->" ++ tid ++ ":" ++ lbl,
              fromNodeId := fromId, toNodeId := tid, kind := "depends-on", label := lbl
            }
      docs := docs.push {
        id := docId, path := f.path, name := getBaseName f.path, format := "yaml",
        lineCount := lines.size, rootNodeId := rootId, nodes := nodes.toList, links := links.toList
      }
    return { languages := ["yaml"], dataTrees := docs.toList }

end Flowshot.Codeflow.Analyzers.Data
