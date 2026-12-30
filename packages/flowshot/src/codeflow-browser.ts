import { z } from "zod";
import { emitMermaid, emitMermaidFromView } from "./codeflow/core/mermaid.ts";
import {
  COMPONENT_ZOOM_LEVELS,
  DATA_ZOOM_LEVELS,
  ZOOM_LEVELS,
  detectDefaultMode,
  getAvailableModes,
  getZoomLevelsForMode,
  renderAtLevel,
  resolveFocusId,
  type DiagramMode,
  type ZoomLevel,
  type ZoomView,
  type ZoomViewNode,
} from "./codeflow/core/zoom.ts";
import type { CodeflowIR } from "./codeflow/core/ir.ts";

export {
  COMPONENT_ZOOM_LEVELS,
  DATA_ZOOM_LEVELS,
  ZOOM_LEVELS,
  detectDefaultMode,
  emitMermaid,
  emitMermaidFromView,
  getAvailableModes,
  getZoomLevelsForMode,
  renderAtLevel,
  resolveFocusId,
  type CodeflowIR,
  type DiagramMode,
  type ZoomLevel,
  type ZoomView,
  type ZoomViewNode,
};

export const codeGraphFileName = "code-graph.json";

export const BrowserEngineAction = z.object({
  kind: z.string(),
  role: z.string(),
  name: z.string(),
  target: z.string(),
  value: z.string().optional(),
});

export const BrowserScreenCodeLink = z.object({
  stateId: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(BrowserEngineAction),
  matchedTargetIds: z.array(z.string()),
  entryModules: z.array(z.string()),
  reachableModules: z.array(z.string()),
  entryComponents: z.array(z.string()),
  reachableComponents: z.array(z.string()),
  handlerSymbols: z.array(z.string()),
  reachableSymbols: z.array(z.string()),
});

export type BrowserScreenCodeLink = z.infer<typeof BrowserScreenCodeLink>;

export const BrowserCodeLinkReport = z.object({
  links: z.array(BrowserScreenCodeLink),
  mappedStateIds: z.array(z.string()),
  unmappedStateIds: z.array(z.string()),
  orphanComponentIds: z.array(z.string()),
  orphanModuleIds: z.array(z.string()),
  digest: z.string(),
});

export type BrowserCodeLinkReport = z.infer<typeof BrowserCodeLinkReport>;

const SourceSpanSchema = z.object({
  file: z.string(),
  startLine: z.number().int(),
  startCol: z.number().int(),
  endLine: z.number().int(),
  endCol: z.number().int(),
});

const ImportSpecifierSchema = z.object({
  imported: z.string(),
  local: z.string(),
  kind: z.enum(["named", "default", "namespace"]),
  isTypeOnly: z.boolean(),
});

const ModuleImportSchema = z.object({
  specifier: z.string(),
  resolvedModuleId: z.string().nullable(),
  isExternal: z.boolean(),
  isTypeOnly: z.boolean(),
  specifiers: z.array(ImportSpecifierSchema),
  span: SourceSpanSchema,
});

const ModuleExportSchema = z.object({
  name: z.string(),
  localName: z.string(),
  symbolId: z.string().nullable(),
  kind: z.enum(["named", "default", "reexport", "namespace-reexport"]),
  fromSpecifier: z.string().nullable(),
  span: SourceSpanSchema,
});

const ModuleNodeSchema = z.object({
  id: z.string(),
  path: z.string(),
  directory: z.string(),
  name: z.string(),
  language: z.string(),
  lineCount: z.number().int().nonnegative(),
  imports: z.array(ModuleImportSchema),
  exports: z.array(ModuleExportSchema),
  symbolIds: z.array(z.string()),
});

const ModuleEdgeSchema = z.object({
  id: z.string(),
  fromModuleId: z.string(),
  toModuleId: z.string(),
  kind: z.enum(["import", "reexport", "type-import"]),
  specifiers: z.array(z.string()),
  line: z.number().int(),
});

const CfgNodeSchema = z.object({
  id: z.string(),
  kind: z.enum([
    "entry",
    "exit",
    "process",
    "decision",
    "switch",
    "loop",
    "call",
    "await",
    "try",
    "catch",
    "finally",
    "return",
    "throw",
  ]),
  label: z.string(),
  detail: z.string().nullable(),
  calleeSymbolId: z.string().nullable(),
  calleeName: z.string().nullable(),
  span: SourceSpanSchema.nullable(),
});

const CfgEdgeSchema = z.object({
  id: z.string(),
  from: z.string(),
  to: z.string(),
  kind: z.enum([
    "normal",
    "true",
    "false",
    "case",
    "default",
    "loop-body",
    "loop-exit",
    "loop-back",
    "throw",
    "catch",
    "finally",
    "return",
  ]),
  label: z.string().nullable(),
});

const ControlFlowGraphSchema = z.object({
  symbolId: z.string(),
  entryNodeId: z.string(),
  exitNodeId: z.string(),
  nodes: z.array(CfgNodeSchema),
  edges: z.array(CfgEdgeSchema),
});

const SymbolNodeSchema = z.object({
  id: z.string(),
  moduleId: z.string(),
  name: z.string(),
  qualifiedName: z.string(),
  kind: z.enum([
    "function",
    "method",
    "constructor",
    "class",
    "arrow-function",
    "getter",
    "setter",
    "component",
    "struct",
    "enum",
    "trait",
    "interface",
  ]),
  exported: z.boolean(),
  isDefaultExport: z.boolean(),
  isAsync: z.boolean(),
  parentSymbolId: z.string().nullable(),
  parameters: z.array(z.string()),
  returnType: z.string().nullable(),
  span: SourceSpanSchema,
  hasControlFlow: z.boolean(),
  cfg: ControlFlowGraphSchema.nullable(),
});

const CallEdgeSchema = z.object({
  id: z.string(),
  fromSymbolId: z.string(),
  toSymbolId: z.string(),
  fromModuleId: z.string(),
  toModuleId: z.string(),
  callSiteName: z.string(),
  isCrossFile: z.boolean(),
  isAsync: z.boolean(),
  line: z.number().int(),
});

const ComponentRenderNodeSchema = z.object({
  id: z.string(),
  kind: z.enum(["root", "condition", "loop", "await", "slot", "child", "element"]),
  label: z.string(),
  targetComponentId: z.string().nullable(),
  targetComponentName: z.string().nullable(),
  detail: z.string().nullable(),
  span: SourceSpanSchema.nullable(),
});

const ComponentRenderEdgeSchema = z.object({
  id: z.string(),
  from: z.string(),
  to: z.string(),
  label: z.string().nullable(),
  style: z.enum(["solid", "dashed"]),
});

const ComponentNodeSchema = z.object({
  id: z.string(),
  moduleId: z.string(),
  name: z.string(),
  framework: z.enum(["react", "react-native", "vue", "solid", "svelte", "swiftui", "compose"]),
  props: z.array(z.string()),
  emits: z.array(z.string()),
  slots: z.array(z.string()),
  hooks: z.array(z.string()),
  symbolId: z.string().nullable(),
  exported: z.boolean(),
  isDefaultExport: z.boolean(),
  span: SourceSpanSchema,
  renderNodes: z.array(ComponentRenderNodeSchema),
  renderEdges: z.array(ComponentRenderEdgeSchema),
});

const ComponentEdgeSchema = z.object({
  id: z.string(),
  fromComponentId: z.string(),
  toComponentId: z.string().nullable(),
  toComponentName: z.string(),
  kind: z.enum(["direct", "conditional", "loop", "slot", "dynamic", "async"]),
  condition: z.string().nullable(),
  propsPassed: z.array(z.string()),
  line: z.number().int(),
  isExternal: z.boolean(),
});

const DataTreeNodeSchema = z.object({
  id: z.string(),
  documentId: z.string(),
  parentId: z.string().nullable(),
  key: z.string(),
  path: z.string(),
  kind: z.enum(["document", "object", "array", "string", "number", "boolean", "null", "alias"]),
  valuePreview: z.string().nullable(),
  childIds: z.array(z.string()),
  depth: z.number().int().nonnegative(),
  anchor: z.string().nullable(),
  span: SourceSpanSchema,
});

const DataTreeLinkSchema = z.object({
  id: z.string(),
  fromNodeId: z.string(),
  toNodeId: z.string(),
  kind: z.enum(["ref", "alias", "depends-on", "needs", "extends"]),
  label: z.string(),
});

const DataTreeDocumentSchema = z.object({
  id: z.string(),
  path: z.string(),
  directory: z.string(),
  name: z.string(),
  format: z.enum(["json", "yaml"]),
  rootNodeId: z.string(),
  lineCount: z.number().int().nonnegative(),
  nodes: z.array(DataTreeNodeSchema),
  links: z.array(DataTreeLinkSchema),
});

const AnalyzerDiagnosticSchema = z.object({
  severity: z.enum(["info", "warning", "error"]),
  file: z.string(),
  line: z.number().int(),
  message: z.string(),
});

const CodeflowStatsSchema = z.object({
  moduleCount: z.number().int().nonnegative(),
  symbolCount: z.number().int().nonnegative(),
  moduleEdgeCount: z.number().int().nonnegative(),
  callEdgeCount: z.number().int().nonnegative(),
  cfgNodeCount: z.number().int().nonnegative(),
  componentCount: z.number().int().nonnegative(),
  componentEdgeCount: z.number().int().nonnegative(),
  dataDocumentCount: z.number().int().nonnegative(),
  dataNodeCount: z.number().int().nonnegative(),
});

const CodeflowIrSchema: z.ZodType<CodeflowIR> = z.object({
  schemaVersion: z.literal("1.0.0"),
  projectName: z.string(),
  languages: z.array(z.string()),
  digest: z.string(),
  stats: CodeflowStatsSchema,
  modules: z.array(ModuleNodeSchema),
  moduleEdges: z.array(ModuleEdgeSchema),
  symbols: z.array(SymbolNodeSchema),
  callEdges: z.array(CallEdgeSchema),
  components: z.array(ComponentNodeSchema),
  componentEdges: z.array(ComponentEdgeSchema),
  dataTrees: z.array(DataTreeDocumentSchema),
  diagnostics: z.array(AnalyzerDiagnosticSchema),
});

/** Validated bundle written to `code-graph.json` and served at `GET /api/code-graph`. */
export const CodeGraphBundleSchema = z.object({
  version: z.literal(1),
  engineVersion: z.string(),
  sourceDir: z.string(),
  ir: CodeflowIrSchema,
  linkReport: BrowserCodeLinkReport,
});

export type CodeGraphBundle = z.infer<typeof CodeGraphBundleSchema>;

/** Strictly validates an untrusted JSON payload against the full `CodeGraphBundleSchema` contract. */
export const parseCodeGraphBundle = (raw: z.infer<typeof z.json>): CodeGraphBundle | null => {
  const checked = CodeGraphBundleSchema.safeParse(raw);

  return checked.success ? checked.data : null;
};
