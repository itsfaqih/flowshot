import Lean.Data.Json
import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.FlowDiscovery

namespace Flowshot.Codeflow.Zoom

open Lean (Json ToJson toJson)
open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.FlowDiscovery

structure ZoomTarget where
  level : Nat
  focusId : Option String
  label : String
  deriving Repr, BEq, Inhabited

structure ZoomViewNode where
  id : String
  mermaidId : String
  label : String
  subtitle : String
  kind : String
  glyph : String -- "stadium"|"rounded"|"rectangle"|"diamond"|"hexagon"|"subroutine"
  styleClass : String
  groupId : Option String := none
  drillTarget : Option ZoomTarget := none
  span : Option SourceSpan := none
  detail : Option String := none
  deriving Repr, BEq, Inhabited

structure ZoomViewEdge where
  id : String
  fromId : String
  toId : String
  fromMermaidId : String
  toMermaidId : String
  label : Option String := none
  style : String := "solid"
  deriving Repr, BEq, Inhabited

structure ZoomViewGroup where
  id : String
  mermaidId : String
  label : String
  nodeIds : List String
  deriving Repr, BEq, Inhabited

structure BreadcrumbItem where
  level : Nat
  focusId : Option String
  label : String
  deriving Repr, BEq, Inhabited

structure ZoomView where
  level : Nat
  focusId : Option String
  title : String
  subtitle : String
  groups : List ZoomViewGroup
  nodes : List ZoomViewNode
  edges : List ZoomViewEdge
  breadcrumbs : List BreadcrumbItem
  parentTarget : Option ZoomTarget
  defaultZoomInTarget : Option ZoomTarget
  focusSpan : Option SourceSpan
  digest : String
  deriving Repr, BEq, Inhabited

structure EmittedMermaid where
  code : String
  view : ZoomView
  deriving Repr, BEq, Inhabited

private def optStrJson : Option String → Json
  | none => Json.null
  | some s => toJson s

instance : ToJson ZoomTarget where
  toJson t := Json.mkObj [("level", toJson t.level), ("focusId", optStrJson t.focusId), ("label", toJson t.label)]

instance : ToJson ZoomViewNode where
  toJson n := Json.mkObj
    [ ("id", toJson n.id), ("mermaidId", toJson n.mermaidId), ("label", toJson n.label)
    , ("subtitle", toJson n.subtitle), ("kind", toJson n.kind), ("glyph", toJson n.glyph)
    , ("styleClass", toJson n.styleClass), ("groupId", optStrJson n.groupId)
    , ("drillTarget", match n.drillTarget with | none => Json.null | some dt => toJson dt)
    , ("span", match n.span with | none => Json.null | some sp => toJson sp)
    , ("detail", optStrJson n.detail) ]

instance : ToJson ZoomViewEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("fromId", toJson e.fromId), ("toId", toJson e.toId)
    , ("fromMermaidId", toJson e.fromMermaidId), ("toMermaidId", toJson e.toMermaidId)
    , ("label", optStrJson e.label), ("style", toJson e.style) ]

instance : ToJson ZoomViewGroup where
  toJson g := Json.mkObj
    [ ("id", toJson g.id), ("mermaidId", toJson g.mermaidId)
    , ("label", toJson g.label), ("nodeIds", toJson g.nodeIds) ]

instance : ToJson BreadcrumbItem where
  toJson b := Json.mkObj [("level", toJson b.level), ("focusId", optStrJson b.focusId), ("label", toJson b.label)]

instance : ToJson ZoomView where
  toJson v := Json.mkObj
    [ ("level", toJson v.level), ("focusId", optStrJson v.focusId), ("title", toJson v.title)
    , ("subtitle", toJson v.subtitle), ("groups", toJson v.groups), ("nodes", toJson v.nodes)
    , ("edges", toJson v.edges), ("breadcrumbs", toJson v.breadcrumbs)
    , ("parentTarget", match v.parentTarget with | none => Json.null | some t => toJson t)
    , ("defaultZoomInTarget", match v.defaultZoomInTarget with | none => Json.null | some t => toJson t)
    , ("focusSpan", match v.focusSpan with | none => Json.null | some sp => toJson sp)
    , ("digest", toJson v.digest) ]

instance : ToJson EmittedMermaid where
  toJson em :=
    let nodeMap := Json.mkObj (em.view.nodes.map fun n => (n.mermaidId, toJson n))
    Json.mkObj [("code", toJson em.code), ("view", toJson em.view), ("nodeByMermaidId", nodeMap)]

def getAvailableModes (ir : CodeflowIR) : List String :=
  let modes :=
    (if !ir.modules.isEmpty || !ir.symbols.isEmpty then ["code"] else []) ++
    (if !ir.components.isEmpty then ["components"] else []) ++
    (if !ir.dataTrees.isEmpty then ["data"] else [])
  if modes.isEmpty then ["code"] else modes

def detectDefaultMode (ir : CodeflowIR) : String :=
  if ir.modules.isEmpty && !ir.dataTrees.isEmpty then "data"
  else if !ir.components.isEmpty && ir.components.length >= ir.modules.length / 2 then "components"
  else "code"

private def computeViewDigest (mode : String) (level : Nat) (focusId : Option String)
    (nodes : List ZoomViewNode) (edges : List ZoomViewEdge) : String :=
  let payload := mode ++ ":" ++ toString level ++ ":" ++ focusId.getD "all" ++ "|" ++
    String.intercalate "," (nodes.map fun n => n.id ++ ":" ++ n.label) ++ "|" ++
    String.intercalate "," (edges.map fun e => e.fromId ++ "->" ++ e.toId)
  fnv1a64Hex payload

private def renderCodeAtLevel (ir : CodeflowIR) (level : Nat) (rawFocus : Option String) : ZoomView :=
  match level with
  | 0 =>
      -- L0 Architecture: modules grouped by directory
      let cappedMods := ir.modules.take 80
      let nodes := cappedMods.map fun m =>
        let mid := toMermaidNodeId "mod" m.id
        { id := m.id, mermaidId := mid, label := m.path,
          subtitle := m.language ++ " · " ++ toString m.symbolIds.length ++ " symbols",
          kind := "module", glyph := "rounded", styleClass := "modNode",
          drillTarget := some { level := 1, focusId := some m.id, label := m.path },
          detail := some (m.path ++ " (" ++ m.language ++ ")") }
      let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
      let edges := (ir.moduleEdges.filterMap fun e =>
        match midById.get? e.fromModuleId, midById.get? e.toModuleId with
        | some fm, some tm =>
            some { id := e.id, fromId := e.fromModuleId, toId := e.toModuleId,
                   fromMermaidId := fm, toMermaidId := tm,
                   label := if e.kind == "import" then none else some e.kind,
                   style := if e.kind == "type-import" || e.kind == "dynamic-import" then "dashed" else "solid" }
        | _, _ => none).take 160
      { level := 0, focusId := none, title := ir.projectName ++ " — Architecture",
        subtitle := toString ir.modules.length ++ " modules · " ++ toString ir.moduleEdges.length ++ " edges",
        groups := [], nodes, edges,
        breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName }],
        parentTarget := none,
        defaultZoomInTarget := nodes.head?.bind (·.drillTarget),
        focusSpan := none,
        digest := computeViewDigest "code" 0 none nodes edges }
  | 1 =>
      -- L1 Call Graph: symbols in focused module (or global) + direct call neighbors
      let targetMod? := rawFocus.bind fun fid =>
        ir.modules.find? (fun m => m.id == fid || m.path == fid)
      let primarySyms : List SymbolNode := match targetMod? with
        | some m => ir.symbols.filter (fun s => s.moduleId == m.id)
        | none =>
            match rawFocus with
            | some fid => ir.symbols.filter (fun s => s.id == fid || s.qualifiedName == fid || s.moduleId == fid)
            | none => ir.symbols.take 60
      let primaryIds : Std.HashSet String := primarySyms.foldl (fun acc s => acc.insert s.id) {}
      let relEdges := (ir.callEdges.filter fun e =>
        primaryIds.contains e.fromSymbolId || primaryIds.contains e.toSymbolId).take 120
      let visIds : Std.HashSet String := relEdges.foldl (fun acc e => (acc.insert e.fromSymbolId).insert e.toSymbolId) primaryIds
      let visSyms := (ir.symbols.filter (fun s => visIds.contains s.id)).take 80
      let nodes := visSyms.map fun s =>
        let mid := toMermaidNodeId "sym" s.id
        { id := s.id, mermaidId := mid, label := s.qualifiedName,
          subtitle := s.kind ++ " · L" ++ toString s.span.startLine,
          kind := s.kind, glyph := if s.hasControlFlow then "subroutine" else "rounded",
          styleClass := if primaryIds.contains s.id then "symPrimary" else "symExternal",
          drillTarget := if s.hasControlFlow then some { level := 2, focusId := some s.id, label := s.qualifiedName } else none,
          span := some s.span, detail := some (s.qualifiedName ++ " in " ++ s.span.file) }
      let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
      let edges := relEdges.filterMap fun e =>
        match midById.get? e.fromSymbolId, midById.get? e.toSymbolId with
        | some fm, some tm =>
            some { id := e.id, fromId := e.fromSymbolId, toId := e.toSymbolId,
                   fromMermaidId := fm, toMermaidId := tm,
                   label := if e.isAsync then some "await" else none,
                   style := if e.isCrossFile then "dashed" else "solid" }
        | _, _ => none
      let title := match targetMod? with
        | some m => m.path ++ " — Call Graph"
        | none => ir.projectName ++ " — Call Graph"
      { level := 1, focusId := rawFocus, title,
        subtitle := toString nodes.length ++ " symbols · " ++ toString edges.length ++ " calls",
        groups := [], nodes, edges,
        breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName },
                        { level := 1, focusId := rawFocus, label := targetMod?.map (·.path) |>.getD "Call Graph" }],
        parentTarget := some { level := 0, focusId := none, label := ir.projectName },
        defaultZoomInTarget := nodes.findSome? (·.drillTarget),
        focusSpan := none,
        digest := computeViewDigest "code" 1 rawFocus nodes edges }
  | _ =>
      -- L2 Control Flow Graph for a focused symbol
      let targetSym? :=
        (rawFocus.bind fun fid => ir.symbols.find? (fun s => (s.id == fid || s.qualifiedName == fid) && s.cfg.isSome))
        |>.orElse fun _ => ir.symbols.find? (fun s => s.cfg.isSome)
      match targetSym? with
      | none =>
          { level := 2, focusId := rawFocus, title := ir.projectName ++ " — Control Flow",
            subtitle := "No function control flow graph available",
            groups := [], nodes := [], edges := [],
            breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName }],
            parentTarget := some { level := 1, focusId := none, label := "Call Graph" },
            defaultZoomInTarget := none, focusSpan := none,
            digest := computeViewDigest "code" 2 rawFocus [] [] }
      | some sym =>
          let cfg := sym.cfg.getD { entryNodeId := "", exitNodeId := "", nodes := [], edges := [] }
          let nodes := cfg.nodes.map fun n =>
            let mid := toMermaidNodeId "cfg" n.id
            let glyph :=
              if n.kind == "entry" || n.kind == "exit" then "stadium"
              else if n.kind == "decision" || n.kind == "switch" then "diamond"
              else if n.kind == "loop" then "hexagon"
              else if n.kind == "call" || n.kind == "await" then "subroutine"
              else "rounded"
            { id := n.id, mermaidId := mid, label := n.label,
              subtitle := n.kind, kind := n.kind, glyph, styleClass := "cfg_" ++ n.kind,
              drillTarget := n.calleeSymbolId.map fun cid => { level := 2, focusId := some cid, label := n.calleeName.getD cid },
              span := n.span, detail := n.detail }
          let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
          let edges := cfg.edges.filterMap fun e =>
            match midById.get? e.fromId, midById.get? e.toId with
            | some fm, some tm =>
                some { id := e.id, fromId := e.fromId, toId := e.toId,
                       fromMermaidId := fm, toMermaidId := tm, label := e.label, style := e.style }
            | _, _ => none
          { level := 2, focusId := some sym.id, title := sym.qualifiedName ++ " — Control Flow",
            subtitle := sym.span.file ++ ":" ++ toString sym.span.startLine ++ " · " ++ toString nodes.length ++ " CFG nodes",
            groups := [], nodes, edges,
            breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName },
                            { level := 1, focusId := some sym.moduleId, label := sym.span.file },
                            { level := 2, focusId := some sym.id, label := sym.qualifiedName }],
            parentTarget := some { level := 1, focusId := some sym.moduleId, label := sym.span.file },
            defaultZoomInTarget := nodes.findSome? (·.drillTarget),
            focusSpan := some sym.span,
            digest := computeViewDigest "code" 2 (some sym.id) nodes edges }

private def renderComponentsAtLevel (ir : CodeflowIR) (level : Nat) (rawFocus : Option String) : ZoomView :=
  if ir.components.isEmpty then
    -- Gracefully fall back to the code module/call graph for non-JSX/SFC codebases (e.g. Rust/Go/Python)
    let fallback := renderCodeAtLevel ir level rawFocus
    { fallback with subtitle := fallback.subtitle ++ " (no UI components; showing module/call view)" }
  else if level == 0 then
    let capped := ir.components.take 80
    let nodes := capped.map fun c =>
      let mid := toMermaidNodeId "cmp" c.id
      { id := c.id, mermaidId := mid, label := "<" ++ c.name ++ " />",
        subtitle := c.framework ++ " · " ++ toString c.props.length ++ " props · " ++ toString c.hooks.length ++ " hooks",
        kind := "component", glyph := "rounded", styleClass := "componentNode",
        drillTarget := some { level := 1, focusId := some c.id, label := "<" ++ c.name ++ " />" },
        span := some c.span, detail := some (c.framework ++ " component in " ++ c.span.file) }
    let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
    let edges := (ir.componentEdges.filterMap fun e =>
      e.toComponentId.bind fun tid =>
        match midById.get? e.fromComponentId, midById.get? tid with
        | some fm, some tm =>
            some { id := e.id, fromId := e.fromComponentId, toId := tid,
                   fromMermaidId := fm, toMermaidId := tm, label := none,
                   style := if e.kind == "direct" then "solid" else "dashed" }
        | _, _ => none).take 160
    { level := 0, focusId := none, title := ir.projectName ++ " — Component Tree",
      subtitle := toString ir.components.length ++ " components · " ++ toString edges.length ++ " render links",
      groups := [], nodes, edges,
      breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName ++ " (Components)" }],
      parentTarget := none, defaultZoomInTarget := nodes.head?.bind (·.drillTarget), focusSpan := none,
      digest := computeViewDigest "components" 0 none nodes edges }
  else
    let focused :=
      (rawFocus.bind fun fid => ir.components.find? (fun c => c.id == fid || c.name == fid || c.moduleId == fid))
      |>.getD ir.components.head!
    if level == 1 then
      let relEdges := ir.componentEdges.filter fun e => e.fromComponentId == focused.id || e.toComponentId == some focused.id
      let visIds : Std.HashSet String := relEdges.foldl (fun acc e =>
        let a := acc.insert e.fromComponentId
        match e.toComponentId with | some t => a.insert t | none => a) ((∅ : Std.HashSet String).insert focused.id)
      let nodes := (ir.components.filter (fun c => visIds.contains c.id)).map fun c =>
        let mid := toMermaidNodeId "cmp" c.id
        { id := c.id, mermaidId := mid, label := "<" ++ c.name ++ " />",
          subtitle := c.framework ++ " · " ++ c.span.file,
          kind := "component", glyph := if c.id == focused.id then "stadium" else "rounded",
          styleClass := if c.id == focused.id then "componentRoot" else "componentNode",
          drillTarget := some { level := 2, focusId := some c.id, label := "<" ++ c.name ++ " /> Render Tree" },
          span := some c.span }
      let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
      let edges := relEdges.filterMap fun e =>
        e.toComponentId.bind fun tid =>
          match midById.get? e.fromComponentId, midById.get? tid with
          | some fm, some tm =>
              some { id := e.id, fromId := e.fromComponentId, toId := tid, fromMermaidId := fm, toMermaidId := tm, label := none, style := "solid" }
          | _, _ => none
      { level := 1, focusId := some focused.id, title := "<" ++ focused.name ++ " /> — Subtree",
        subtitle := focused.framework ++ " · " ++ toString focused.hooks.length ++ " hooks · " ++ toString edges.length ++ " links",
        groups := [], nodes, edges,
        breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName ++ " (Components)" },
                        { level := 1, focusId := some focused.id, label := "<" ++ focused.name ++ " />" }],
        parentTarget := some { level := 0, focusId := none, label := ir.projectName ++ " (Components)" },
        defaultZoomInTarget := some { level := 2, focusId := some focused.id, label := "<" ++ focused.name ++ " /> Render Tree" },
        focusSpan := some focused.span,
        digest := computeViewDigest "components" 1 (some focused.id) nodes edges }
    else
      let nodes := focused.renderNodes.map fun rn =>
        let mid := toMermaidNodeId "crn" rn.id
        { id := rn.id, mermaidId := mid, label := rn.label, subtitle := rn.kind, kind := rn.kind,
          glyph := if rn.kind == "root" then "stadium" else "subroutine",
          styleClass := if rn.kind == "root" then "componentRoot" else "componentNode",
          drillTarget := rn.targetComponentId.bind fun tcid =>
            if tcid == focused.id then none
            else some { level := 2, focusId := some tcid, label := "<" ++ (rn.targetComponentName.getD tcid) ++ " />" },
          span := rn.span }
      let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
      let edges := focused.renderEdges.filterMap fun re =>
        match midById.get? re.fromId, midById.get? re.toId with
        | some fm, some tm =>
            some { id := re.id, fromId := re.fromId, toId := re.toId, fromMermaidId := fm, toMermaidId := tm, label := re.label, style := re.style }
        | _, _ => none
      { level := 2, focusId := some focused.id, title := "<" ++ focused.name ++ " /> — Render Tree",
        subtitle := focused.framework ++ " · " ++ focused.span.file ++ " · " ++ toString nodes.length ++ " nodes",
        groups := [], nodes, edges,
        breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName ++ " (Components)" },
                        { level := 1, focusId := some focused.id, label := "<" ++ focused.name ++ " />" },
                        { level := 2, focusId := some focused.id, label := "Render Tree" }],
        parentTarget := some { level := 1, focusId := some focused.id, label := "<" ++ focused.name ++ " />" },
        defaultZoomInTarget := nodes.findSome? (·.drillTarget),
        focusSpan := some focused.span,
        digest := computeViewDigest "components" 2 (some focused.id) nodes edges }

private def renderDataAtLevel (ir : CodeflowIR) (level : Nat) (rawFocus : Option String) : ZoomView :=
  if ir.dataTrees.isEmpty then
    { level, focusId := none, title := ir.projectName ++ " — Data Tree",
      subtitle := "No JSON or YAML documents detected",
      groups := [], nodes := [], edges := [],
      breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName }],
      parentTarget := none, defaultZoomInTarget := none, focusSpan := none,
      digest := computeViewDigest "data" level none [] [] }
  else
    let docs :=
      if level == 0 then ir.dataTrees.take 12
      else
        match rawFocus.bind fun fid => ir.dataTrees.find? (fun d => d.id == fid || d.path == fid || d.name == fid) with
        | some d => [d]
        | none => [ir.dataTrees.head!]
    let maxDepth := if level == 0 then 2 else if level == 1 then 3 else 4
    let nodes := (docs.flatMap fun doc =>
      (doc.nodes.filter (fun n => n.depth <= maxDepth)).map fun dn =>
        let mid := toMermaidNodeId "dat" dn.id
        let lbl := if dn.id == doc.rootNodeId then doc.name ++ " (" ++ doc.format.toUpper ++ ")"
          else match dn.valuePreview with | some p => dn.key ++ ": " ++ p | none => dn.key
        { id := dn.id, mermaidId := mid, label := lbl, subtitle := dn.kind ++ " · " ++ dn.path,
          kind := dn.kind, glyph := if dn.id == doc.rootNodeId then "stadium" else "rounded",
          styleClass := if dn.id == doc.rootNodeId then "dataDoc" else "dataObject",
          drillTarget := if dn.id == doc.rootNodeId then some { level := 1, focusId := some doc.id, label := doc.path } else none,
          span := some dn.span }).take 100
    let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
    let edges := docs.flatMap fun doc =>
      let treeEdges := doc.nodes.filterMap fun dn =>
        dn.parentId.bind fun pid =>
          match midById.get? pid, midById.get? dn.id with
          | some fm, some tm => some { id := "dt:" ++ pid ++ "->" ++ dn.id, fromId := pid, toId := dn.id, fromMermaidId := fm, toMermaidId := tm, label := none, style := "solid" }
          | _, _ => none
      let linkEdges := doc.links.filterMap fun l =>
        match midById.get? l.fromNodeId, midById.get? l.toNodeId with
        | some fm, some tm => some { id := l.id, fromId := l.fromNodeId, toId := l.toNodeId, fromMermaidId := fm, toMermaidId := tm, label := some l.label, style := "dashed" }
        | _, _ => none
      treeEdges ++ linkEdges
    { level, focusId := rawFocus, title := ir.projectName ++ " — Data Tree",
      subtitle := toString docs.length ++ " documents · " ++ toString nodes.length ++ " nodes",
      groups := [], nodes, edges,
      breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName ++ " (Data)" }],
      parentTarget := if level > 0 then some { level := 0, focusId := none, label := ir.projectName ++ " (Data)" } else none,
      defaultZoomInTarget := nodes.head?.bind (·.drillTarget), focusSpan := none,
      digest := computeViewDigest "data" level rawFocus nodes edges }

private def renderAlgorithmAtLevel (ir : CodeflowIR) (level : Nat) (rawFocus : Option String) : ZoomView :=
  let maxDepth := if level == 0 then 2 else if level == 1 then 4 else 6
  let maxNodes := if level == 0 then 80 else if level == 1 then 160 else 260
  let report := discoverCodeFlows ir { focusSymbol? := rawFocus, maxCallDepth := maxDepth, maxNodes }
  let glyphOf (k : String) : String :=
    match k with
    | "entry" | "exit" | "return" => "stadium"
    | "decision" | "switch" => "diamond"
    | "loop" => "hexagon"
    | "call" | "await" => "subroutine"
    | _ => "rectangle"
  let nodes := report.graph.nodes.map fun n =>
    let mid := toMermaidNodeId "alg" n.id
    { id := n.id, mermaidId := mid, label := n.label,
      subtitle := s!"{n.qualifiedName} · {n.file}:{n.line} · {n.kind}",
      kind := n.kind, glyph := glyphOf n.kind,
      styleClass := if n.kind == "decision" || n.kind == "switch" then "cfgDecision"
                    else if n.kind == "throw" || n.kind == "catch" then "cfgError"
                    else if n.kind == "entry" || n.kind == "exit" || n.kind == "return" then "cfgTerminal"
                    else "cfgNode",
      groupId := some n.symbolId,
      drillTarget := n.calleeSymbolId.map fun cid => { level := 2, focusId := some cid, label := n.label },
      span := some { file := n.file, startLine := n.line, startCol := 1, endLine := n.line, endCol := 1 },
      detail := n.detail }
  let midById : Std.HashMap String String := nodes.foldl (fun acc n => acc.insert n.id n.mermaidId) {}
  let edges := report.graph.edges.filterMap fun e =>
    match midById.get? e.fromId, midById.get? e.toId with
    | some fm, some tm =>
        some { id := e.id, fromId := e.fromId, toId := e.toId,
               fromMermaidId := fm, toMermaidId := tm,
               label := if e.label.isEmpty || (e.label == "next" && e.kind == "step") then none else some e.label,
               style := e.style }
    | _, _ => none
  { level, focusId := rawFocus,
    title := ir.projectName ++ " — Algorithm Flow Graph" ++ (match rawFocus with | some f => " (" ++ f ++ ")" | none => ""),
    subtitle := s!"{nodes.length} nodes · {edges.length} edges · {report.stateMachines.length} state machines · {report.deadBlocks.length} dead blocks",
    groups := [], nodes, edges,
    breadcrumbs := [{ level := 0, focusId := none, label := ir.projectName ++ " (Algorithm)" }],
    parentTarget := if rawFocus.isSome then some { level := 0, focusId := none, label := ir.projectName ++ " (Algorithm)" } else none,
    defaultZoomInTarget := nodes.findSome? (·.drillTarget), focusSpan := none,
    digest := computeViewDigest "algorithm" level rawFocus nodes edges }

def renderAtLevel (ir : CodeflowIR) (level : Nat) (focusId : Option String) (mode : String := "code") : ZoomView :=
  if mode == "components" then renderComponentsAtLevel ir level focusId
  else if mode == "data" then renderDataAtLevel ir level focusId
  else if mode == "algorithm" || mode == "flows" then renderAlgorithmAtLevel ir level focusId
  else renderCodeAtLevel ir level focusId

private def escapeMermaidLabel (raw : String) : String :=
  let cleaned := raw.replace "\"" "'" |>.replace "\n" " " |>.replace "\r" " " |>.replace "<" "&lt;" |>.replace ">" "&gt;"
  compactText cleaned 60

private def formatMermaidNode (n : ZoomViewNode) : String :=
  let lbl := escapeMermaidLabel n.label
  match n.glyph with
  | "stadium" => s!"  {n.mermaidId}([\"{lbl}\"])"
  | "diamond" => s!"  {n.mermaidId}\{\"{lbl}\"}"
  | "hexagon" => s!"  {n.mermaidId}\{\{\"{lbl}\"}}"
  | "subroutine" => s!"  {n.mermaidId}[[\"{lbl}\"]]"
  | "rectangle" => s!"  {n.mermaidId}[\"{lbl}\"]"
  | _ => s!"  {n.mermaidId}(\"{lbl}\")"

private def formatMermaidEdge (e : ZoomViewEdge) : String :=
  let arrow := if e.style == "dashed" then "-.->" else "-->"
  match e.label with
  | some lbl => s!"  {e.fromMermaidId} {arrow}|\"{escapeMermaidLabel lbl}\"| {e.toMermaidId}"
  | none => s!"  {e.fromMermaidId} {arrow} {e.toMermaidId}"

/-- Emit a deterministic Mermaid flowchart + node map for any `(ir, level, focusId, mode)`. -/
def emitMermaid (ir : CodeflowIR) (level : Nat) (focusId : Option String) (mode : String := "code") :
    EmittedMermaid :=
  let view := renderAtLevel ir level focusId mode
  if mode == "algorithm" || mode == "flows" then
    let maxDepth := if level == 0 then 2 else if level == 1 then 4 else 6
    let maxNodes := if level == 0 then 80 else if level == 1 then 160 else 260
    let report := discoverCodeFlows ir { focusSymbol? := focusId, maxCallDepth := maxDepth, maxNodes }
    { code := emitAlgorithmMermaid report maxNodes, view }
  else
    let dir := if mode == "code" && level == 2 then "TD" else "LR"
    let header := s!"flowchart {dir}"
    let nodeLines :=
      if view.nodes.isEmpty then ["  empty[\"No nodes at this level\"]"]
      else view.nodes.map formatMermaidNode
    let edgeLines := view.edges.map formatMermaidEdge
    let code := String.intercalate "\n" ([header] ++ nodeLines ++ edgeLines)
    { code, view }

theorem emitMermaid_deterministic {ir₁ ir₂ : CodeflowIR} {l₁ l₂ : Nat} {f₁ f₂ : Option String} {m₁ m₂ : String}
    (hir : ir₁ = ir₂) (hl : l₁ = l₂) (hf : f₁ = f₂) (hm : m₁ = m₂) :
    emitMermaid ir₁ l₁ f₁ m₁ = emitMermaid ir₂ l₂ f₂ m₂ := by
  subst hir; subst hl; subst hf; subst hm; rfl

end Flowshot.Codeflow.Zoom
