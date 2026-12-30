import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Codeflow

namespace Flowshot.Codeflow.Types

open Lean (Json ToJson toJson)
open Flowshot.Codeflow (fnv1a64Hex CodeGraph CodeModule CodeEdge CodeSymbol CodeComponent)

def IR_SCHEMA_VERSION : String := "1.0.0"

structure VirtualFile where
  path : String
  content : String
  deriving Repr, BEq, Inhabited

structure SourceSpan where
  file : String
  startLine : Nat
  startCol : Nat
  endLine : Nat
  endCol : Nat
  deriving Repr, BEq, Inhabited

structure ImportSpecifier where
  imported : String
  localName : String
  kind : String -- "named" | "default" | "namespace" | "side-effect"
  isTypeOnly : Bool
  deriving Repr, BEq, Inhabited

structure ModuleImport where
  specifier : String
  resolvedModuleId : Option String
  isExternal : Bool
  isTypeOnly : Bool
  specifiers : List ImportSpecifier
  span : SourceSpan
  deriving Repr, BEq, Inhabited

structure ModuleExport where
  name : String
  localName : String
  symbolId : Option String
  kind : String -- "named" | "default" | "reexport" | "namespace-reexport"
  fromSpecifier : Option String
  span : SourceSpan
  deriving Repr, BEq, Inhabited

structure ModuleNode where
  id : String
  path : String
  directory : String
  name : String
  language : String
  lineCount : Nat
  imports : List ModuleImport
  exports : List ModuleExport
  symbolIds : List String
  deriving Repr, BEq, Inhabited

structure ModuleEdge where
  id : String
  fromModuleId : String
  toModuleId : String
  kind : String -- "import" | "reexport" | "type-import" | "dynamic-import"
  specifiers : List String
  line : Nat
  deriving Repr, BEq, Inhabited

structure CfgNode where
  id : String
  kind : String -- "entry"|"exit"|"process"|"decision"|"switch"|"loop"|"call"|"await"|"try"|"catch"|"finally"|"return"|"throw"
  label : String
  detail : Option String := none
  calleeSymbolId : Option String := none
  calleeName : Option String := none
  span : Option SourceSpan := none
  deriving Repr, BEq, Inhabited

structure CfgEdge where
  id : String
  fromId : String
  toId : String
  label : Option String := none
  style : String := "solid" -- "solid" | "dashed"
  deriving Repr, BEq, Inhabited

structure CfgGraph where
  entryNodeId : String
  exitNodeId : String
  nodes : List CfgNode
  edges : List CfgEdge
  deriving Repr, BEq, Inhabited

structure SymbolNode where
  id : String
  moduleId : String
  name : String
  qualifiedName : String
  kind : String -- "function"|"method"|"constructor"|"class"|"arrow-function"|"getter"|"setter"|"component"|"struct"|"enum"|"trait"|"interface"
  exported : Bool
  isDefaultExport : Bool
  isAsync : Bool
  parentSymbolId : Option String
  parameters : List String
  returnType : Option String
  span : SourceSpan
  hasControlFlow : Bool
  cfg : Option CfgGraph
  deriving Repr, BEq, Inhabited

structure CallEdge where
  id : String
  fromSymbolId : String
  toSymbolId : String
  fromModuleId : String
  toModuleId : String
  callSiteName : String
  isCrossFile : Bool
  isAsync : Bool
  line : Nat
  deriving Repr, BEq, Inhabited

structure ComponentRenderNode where
  id : String
  kind : String -- "root"|"condition"|"loop"|"slot"|"await"|"child"|"fragment"
  label : String
  targetComponentId : Option String := none
  targetComponentName : Option String := none
  detail : Option String := none
  span : Option SourceSpan := none
  deriving Repr, BEq, Inhabited

structure ComponentRenderEdge where
  id : String
  fromId : String
  toId : String
  label : Option String := none
  style : String := "solid"
  deriving Repr, BEq, Inhabited

structure ComponentNode where
  id : String
  moduleId : String
  name : String
  framework : String -- "react"|"react-native"|"vue"|"solid"|"svelte"|"swiftui"|"compose"
  props : List String
  emits : List String
  slots : List String
  hooks : List String
  symbolId : Option String
  exported : Bool
  isDefaultExport : Bool
  span : SourceSpan
  renderNodes : List ComponentRenderNode
  renderEdges : List ComponentRenderEdge
  deriving Repr, BEq, Inhabited

structure ComponentEdge where
  id : String
  fromComponentId : String
  toComponentId : Option String
  toComponentName : String
  kind : String -- "direct"|"conditional"|"loop"|"async"|"dynamic"
  condition : Option String
  propsPassed : List String
  line : Nat
  isExternal : Bool
  deriving Repr, BEq, Inhabited

structure DataTreeNode where
  id : String
  documentId : String
  key : String
  path : String
  kind : String -- "document"|"object"|"array"|"string"|"number"|"boolean"|"null"|"alias"
  valuePreview : Option String
  depth : Nat
  parentId : Option String
  childIds : List String
  anchor : Option String
  aliasTarget : Option String
  span : SourceSpan
  deriving Repr, BEq, Inhabited

structure DataTreeLink where
  id : String
  fromNodeId : String
  toNodeId : String
  kind : String -- "alias"|"depends-on"|"ref"
  label : String
  deriving Repr, BEq, Inhabited

structure DataTreeDocument where
  id : String
  path : String
  name : String
  format : String -- "json" | "yaml"
  lineCount : Nat
  rootNodeId : String
  nodes : List DataTreeNode
  links : List DataTreeLink
  deriving Repr, BEq, Inhabited

structure AnalyzerDiagnostic where
  severity : String -- "warning" | "error"
  file : String
  line : Nat
  message : String
  deriving Repr, BEq, Inhabited

structure IrStats where
  moduleCount : Nat
  symbolCount : Nat
  moduleEdgeCount : Nat
  callEdgeCount : Nat
  cfgNodeCount : Nat
  componentCount : Nat
  componentEdgeCount : Nat
  dataDocumentCount : Nat
  dataNodeCount : Nat
  deriving Repr, BEq, Inhabited

structure CodeflowIR where
  schemaVersion : String := IR_SCHEMA_VERSION
  projectName : String
  languages : List String
  digest : String
  stats : IrStats
  modules : List ModuleNode
  moduleEdges : List ModuleEdge
  symbols : List SymbolNode
  callEdges : List CallEdge
  components : List ComponentNode
  componentEdges : List ComponentEdge
  dataTrees : List DataTreeDocument
  diagnostics : List AnalyzerDiagnostic
  deriving Repr, BEq, Inhabited

structure LanguageAnalysisResult where
  languages : List String
  modules : List ModuleNode := []
  moduleEdges : List ModuleEdge := []
  symbols : List SymbolNode := []
  callEdges : List CallEdge := []
  components : List ComponentNode := []
  componentEdges : List ComponentEdge := []
  dataTrees : List DataTreeDocument := []
  diagnostics : List AnalyzerDiagnostic := []
  deriving Repr, BEq, Inhabited

-- ============================================================================
-- Path & Deterministic ID Helpers
-- ============================================================================

def normalizePath (rawPath : String) : String :=
  let slashed := rawPath.replace "\\" "/"
  let rawSegs := slashed.splitOn "/"
  let resolved := rawSegs.foldl (fun (stack : List String) seg =>
    if seg.isEmpty || seg == "." then stack
    else if seg == ".." then
      match stack with
      | [] => []
      | _ :: rest => rest
    else seg :: stack) []
  String.intercalate "/" resolved.reverse

def getDirectory (filePath : String) : String :=
  let norm := normalizePath filePath
  match (norm.splitOn "/").reverse with
  | [] | [_] => "."
  | _ :: dirRev => String.intercalate "/" dirRev.reverse

def getBaseName (filePath : String) : String :=
  let norm := normalizePath filePath
  (norm.splitOn "/").reverse.headD norm

def makeModuleId (filePath : String) : String :=
  "mod:" ++ normalizePath filePath

def makeSymbolId (filePath qualifiedName : String) : String :=
  "sym:" ++ normalizePath filePath ++ "#" ++ qualifiedName

def makeModuleEdgeId (fromMod toMod kind : String) : String :=
  "medge:" ++ fromMod ++ "->" ++ toMod ++ ":" ++ kind

def makeCallEdgeId (fromSym toSym : String) (line : Nat) (callSite : String) : String :=
  "cedge:" ++ fromSym ++ "->" ++ toSym ++ ":" ++ toString line ++ ":" ++ callSite

def makeComponentId (filePath name : String) : String :=
  "cmp:" ++ normalizePath filePath ++ "#" ++ name

def makeComponentEdgeId (fromCmp toCmp : String) (line : Nat) (kind : String) : String :=
  "cmpe:" ++ fromCmp ++ "->" ++ toCmp ++ ":" ++ toString line ++ ":" ++ kind

def makeComponentRenderNodeId (cmpId : String) (idx : Nat) (kind : String) : String :=
  "crn:" ++ fnv1a64Hex (cmpId ++ ":" ++ toString idx ++ ":" ++ kind)

def makeDataDocId (filePath : String) : String :=
  "doc:" ++ normalizePath filePath

def makeDataNodeId (filePath path : String) : String :=
  "dnode:" ++ fnv1a64Hex (normalizePath filePath ++ "#" ++ path)

def toMermaidNodeId (prefixStr id : String) : String :=
  let cleanPrefix := String.ofList (prefixStr.toList.filter fun c => c.isAlpha || c.isDigit)
  let p := if cleanPrefix.isEmpty then "n" else cleanPrefix
  p ++ "_" ++ fnv1a64Hex id

def compactText (raw : String) (maxLen : Nat := 48) : String :=
  let collapsed := String.intercalate " " ((raw.splitOn "\n").flatMap fun ln =>
    (ln.splitOn " ").filter fun s => !s.isEmpty) |>.trimAscii.toString
  if collapsed.length <= maxLen then collapsed
  else (collapsed.take (maxLen - 1)).toString.trimAsciiEnd.toString ++ "…"

def countLines (content : String) : Nat :=
  if content.isEmpty then 0 else (content.splitOn "\n").length

/-- Disambiguate duplicate IDs within a file (`base`, `base#2`, `base#3`, ...). -/
def allocUniqueId (seen : Std.HashMap String Nat) (base : String) :
    String × Std.HashMap String Nat :=
  let n := (seen.getD base 0) + 1
  let out := if n == 1 then base else base ++ "#" ++ toString n
  (out, seen.insert base n)

-- ============================================================================
-- Bridge from Full CodeflowIR -> Lean 4 Verified CodeGraph
-- ============================================================================

def irToCodeGraph (ir : CodeflowIR) : CodeGraph :=
  { modules := ir.modules.map fun m =>
      { id := m.id, path := m.path, language := m.language, symbolIds := m.symbolIds }
  , moduleEdges := ir.moduleEdges.map fun e =>
      { fromId := e.fromModuleId, toId := e.toModuleId, kind := e.kind }
  , symbols := ir.symbols.map fun s =>
      { id := s.id, moduleId := s.moduleId, name := s.name, qualifiedName := s.qualifiedName
      , kind := s.kind, exported := s.exported, startLine := s.span.startLine, endLine := s.span.endLine }
  , callEdges := ir.callEdges.map fun e =>
      { fromId := e.fromSymbolId, toId := e.toSymbolId, kind := if e.isAsync then "async-call" else "call" }
  , components := ir.components.map fun c =>
      { id := c.id, moduleId := c.moduleId, name := c.name, framework := c.framework
      , symbolId := c.symbolId, startLine := c.span.startLine, endLine := c.span.endLine }
  , componentEdges := ir.componentEdges.filterMap fun e =>
      e.toComponentId.map fun toId => { fromId := e.fromComponentId, toId, kind := e.kind }
  }

-- ============================================================================
-- Deterministic JSON Encoders (100% Schema-Compatible with Viewer & Reports)
-- ============================================================================

private def optStrJson : Option String → Json
  | none => Json.null
  | some s => toJson s

instance : ToJson SourceSpan where
  toJson s := Json.mkObj
    [ ("file", toJson s.file), ("startLine", toJson s.startLine), ("startCol", toJson s.startCol)
    , ("endLine", toJson s.endLine), ("endCol", toJson s.endCol) ]

private def optSpanJson : Option SourceSpan → Json
  | none => Json.null
  | some s => toJson s

instance : ToJson ImportSpecifier where
  toJson s := Json.mkObj
    [ ("imported", toJson s.imported), ("local", toJson s.localName)
    , ("kind", toJson s.kind), ("isTypeOnly", toJson s.isTypeOnly) ]

instance : ToJson ModuleImport where
  toJson m := Json.mkObj
    [ ("specifier", toJson m.specifier), ("resolvedModuleId", optStrJson m.resolvedModuleId)
    , ("isExternal", toJson m.isExternal), ("isTypeOnly", toJson m.isTypeOnly)
    , ("specifiers", toJson m.specifiers), ("span", toJson m.span) ]

instance : ToJson ModuleExport where
  toJson e := Json.mkObj
    [ ("name", toJson e.name), ("localName", toJson e.localName)
    , ("symbolId", optStrJson e.symbolId), ("kind", toJson e.kind)
    , ("fromSpecifier", optStrJson e.fromSpecifier), ("span", toJson e.span) ]

instance : ToJson ModuleNode where
  toJson m := Json.mkObj
    [ ("id", toJson m.id), ("path", toJson m.path), ("directory", toJson m.directory)
    , ("name", toJson m.name), ("language", toJson m.language), ("lineCount", toJson m.lineCount)
    , ("imports", toJson m.imports), ("exports", toJson m.exports), ("symbolIds", toJson m.symbolIds) ]

instance : ToJson ModuleEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("fromModuleId", toJson e.fromModuleId), ("toModuleId", toJson e.toModuleId)
    , ("kind", toJson e.kind), ("specifiers", toJson e.specifiers), ("line", toJson e.line) ]

instance : ToJson CfgNode where
  toJson n := Json.mkObj
    [ ("id", toJson n.id), ("kind", toJson n.kind), ("label", toJson n.label)
    , ("detail", optStrJson n.detail), ("calleeSymbolId", optStrJson n.calleeSymbolId)
    , ("calleeName", optStrJson n.calleeName), ("span", optSpanJson n.span) ]

instance : ToJson CfgEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("from", toJson e.fromId), ("to", toJson e.toId)
    , ("label", optStrJson e.label), ("style", toJson e.style) ]

instance : ToJson CfgGraph where
  toJson g := Json.mkObj
    [ ("entryNodeId", toJson g.entryNodeId), ("exitNodeId", toJson g.exitNodeId)
    , ("nodes", toJson g.nodes), ("edges", toJson g.edges) ]

instance : ToJson SymbolNode where
  toJson s := Json.mkObj
    [ ("id", toJson s.id), ("moduleId", toJson s.moduleId), ("name", toJson s.name)
    , ("qualifiedName", toJson s.qualifiedName), ("kind", toJson s.kind)
    , ("exported", toJson s.exported), ("isDefaultExport", toJson s.isDefaultExport)
    , ("isAsync", toJson s.isAsync), ("parentSymbolId", optStrJson s.parentSymbolId)
    , ("parameters", toJson s.parameters), ("returnType", optStrJson s.returnType)
    , ("span", toJson s.span), ("hasControlFlow", toJson s.hasControlFlow)
    , ("cfg", match s.cfg with | none => Json.null | some g => toJson g) ]

instance : ToJson CallEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("fromSymbolId", toJson e.fromSymbolId), ("toSymbolId", toJson e.toSymbolId)
    , ("fromModuleId", toJson e.fromModuleId), ("toModuleId", toJson e.toModuleId)
    , ("callSiteName", toJson e.callSiteName), ("isCrossFile", toJson e.isCrossFile)
    , ("isAsync", toJson e.isAsync), ("line", toJson e.line) ]

instance : ToJson ComponentRenderNode where
  toJson n := Json.mkObj
    [ ("id", toJson n.id), ("kind", toJson n.kind), ("label", toJson n.label)
    , ("targetComponentId", optStrJson n.targetComponentId)
    , ("targetComponentName", optStrJson n.targetComponentName)
    , ("detail", optStrJson n.detail), ("span", optSpanJson n.span) ]

instance : ToJson ComponentRenderEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("from", toJson e.fromId), ("to", toJson e.toId)
    , ("label", optStrJson e.label), ("style", toJson e.style) ]

instance : ToJson ComponentNode where
  toJson c := Json.mkObj
    [ ("id", toJson c.id), ("moduleId", toJson c.moduleId), ("name", toJson c.name)
    , ("framework", toJson c.framework), ("props", toJson c.props), ("emits", toJson c.emits)
    , ("slots", toJson c.slots), ("hooks", toJson c.hooks), ("symbolId", optStrJson c.symbolId)
    , ("exported", toJson c.exported), ("isDefaultExport", toJson c.isDefaultExport)
    , ("span", toJson c.span), ("renderNodes", toJson c.renderNodes), ("renderEdges", toJson c.renderEdges) ]

instance : ToJson ComponentEdge where
  toJson e := Json.mkObj
    [ ("id", toJson e.id), ("fromComponentId", toJson e.fromComponentId)
    , ("toComponentId", optStrJson e.toComponentId), ("toComponentName", toJson e.toComponentName)
    , ("kind", toJson e.kind), ("condition", optStrJson e.condition)
    , ("propsPassed", toJson e.propsPassed), ("line", toJson e.line), ("isExternal", toJson e.isExternal) ]

instance : ToJson DataTreeNode where
  toJson n := Json.mkObj
    [ ("id", toJson n.id), ("documentId", toJson n.documentId), ("key", toJson n.key)
    , ("path", toJson n.path), ("kind", toJson n.kind), ("valuePreview", optStrJson n.valuePreview)
    , ("depth", toJson n.depth), ("parentId", optStrJson n.parentId), ("childIds", toJson n.childIds)
    , ("anchor", optStrJson n.anchor), ("aliasTarget", optStrJson n.aliasTarget), ("span", toJson n.span) ]

instance : ToJson DataTreeLink where
  toJson l := Json.mkObj
    [ ("id", toJson l.id), ("fromNodeId", toJson l.fromNodeId), ("toNodeId", toJson l.toNodeId)
    , ("kind", toJson l.kind), ("label", toJson l.label) ]

instance : ToJson DataTreeDocument where
  toJson d := Json.mkObj
    [ ("id", toJson d.id), ("path", toJson d.path), ("name", toJson d.name)
    , ("format", toJson d.format), ("lineCount", toJson d.lineCount)
    , ("rootNodeId", toJson d.rootNodeId), ("nodes", toJson d.nodes), ("links", toJson d.links) ]

instance : ToJson AnalyzerDiagnostic where
  toJson d := Json.mkObj
    [ ("severity", toJson d.severity), ("file", toJson d.file)
    , ("line", toJson d.line), ("message", toJson d.message) ]

instance : ToJson IrStats where
  toJson s := Json.mkObj
    [ ("moduleCount", toJson s.moduleCount), ("symbolCount", toJson s.symbolCount)
    , ("moduleEdgeCount", toJson s.moduleEdgeCount), ("callEdgeCount", toJson s.callEdgeCount)
    , ("cfgNodeCount", toJson s.cfgNodeCount), ("componentCount", toJson s.componentCount)
    , ("componentEdgeCount", toJson s.componentEdgeCount)
    , ("dataDocumentCount", toJson s.dataDocumentCount), ("dataNodeCount", toJson s.dataNodeCount) ]

instance : ToJson CodeflowIR where
  toJson ir := Json.mkObj
    [ ("schemaVersion", toJson ir.schemaVersion), ("projectName", toJson ir.projectName)
    , ("languages", toJson ir.languages), ("digest", toJson ir.digest)
    , ("stats", toJson ir.stats), ("modules", toJson ir.modules)
    , ("moduleEdges", toJson ir.moduleEdges), ("symbols", toJson ir.symbols)
    , ("callEdges", toJson ir.callEdges), ("components", toJson ir.components)
    , ("componentEdges", toJson ir.componentEdges), ("dataTrees", toJson ir.dataTrees)
    , ("diagnostics", toJson ir.diagnostics) ]

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

theorem normalizePath_deterministic {a b : String} (h : a = b) :
    normalizePath a = normalizePath b :=
  congrArg normalizePath h

theorem irToCodeGraph_preserves_module_count (ir : CodeflowIR) :
    (irToCodeGraph ir).modules.length = ir.modules.length := by
  simp [irToCodeGraph]

theorem irToCodeGraph_preserves_component_count (ir : CodeflowIR) :
    (irToCodeGraph ir).components.length = ir.components.length := by
  simp [irToCodeGraph]

end Flowshot.Codeflow.Types
