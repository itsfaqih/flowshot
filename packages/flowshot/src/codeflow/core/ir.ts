export const IR_SCHEMA_VERSION = "1.0.0" as const;

export type IRSchemaVersion = typeof IR_SCHEMA_VERSION;

export interface SourceSpan {
  readonly file: string;
  readonly startLine: number;
  readonly startCol: number;
  readonly endLine: number;
  readonly endCol: number;
}

export interface VirtualFile {
  readonly path: string;
  readonly content: string;
}

export interface ImportSpecifier {
  readonly imported: string;
  readonly local: string;
  readonly kind: "named" | "default" | "namespace";
  readonly isTypeOnly: boolean;
}

export interface ModuleImport {
  readonly specifier: string;
  readonly resolvedModuleId: string | null;
  readonly isExternal: boolean;
  readonly isTypeOnly: boolean;
  readonly specifiers: readonly ImportSpecifier[];
  readonly span: SourceSpan;
}

export interface ModuleExport {
  readonly name: string;
  readonly localName: string;
  readonly symbolId: string | null;
  readonly kind: "named" | "default" | "reexport" | "namespace-reexport";
  readonly fromSpecifier: string | null;
  readonly span: SourceSpan;
}

export interface ModuleNode {
  readonly id: string;
  readonly path: string;
  readonly directory: string;
  readonly name: string;
  readonly language: string;
  readonly lineCount: number;
  readonly imports: readonly ModuleImport[];
  readonly exports: readonly ModuleExport[];
  readonly symbolIds: readonly string[];
}

export type ModuleEdgeKind = "import" | "reexport" | "type-import";

export interface ModuleEdge {
  readonly id: string;
  readonly fromModuleId: string;
  readonly toModuleId: string;
  readonly kind: ModuleEdgeKind;
  readonly specifiers: readonly string[];
  readonly line: number;
}

export type SymbolKind =
  | "function"
  | "method"
  | "constructor"
  | "class"
  | "arrow-function"
  | "getter"
  | "setter"
  | "component"
  | "struct"
  | "enum"
  | "trait"
  | "interface";

export type CfgNodeKind =
  | "entry"
  | "exit"
  | "process"
  | "decision"
  | "switch"
  | "loop"
  | "call"
  | "await"
  | "try"
  | "catch"
  | "finally"
  | "return"
  | "throw";

export interface CfgNode {
  readonly id: string;
  readonly kind: CfgNodeKind;
  readonly label: string;
  readonly detail: string | null;
  readonly calleeSymbolId: string | null;
  readonly calleeName: string | null;
  readonly span: SourceSpan | null;
}

export type CfgEdgeKind =
  | "normal"
  | "true"
  | "false"
  | "case"
  | "default"
  | "loop-body"
  | "loop-exit"
  | "loop-back"
  | "throw"
  | "catch"
  | "finally"
  | "return";

export interface CfgEdge {
  readonly id: string;
  readonly from: string;
  readonly to: string;
  readonly kind: CfgEdgeKind;
  readonly label: string | null;
}

export interface ControlFlowGraph {
  readonly symbolId: string;
  readonly entryNodeId: string;
  readonly exitNodeId: string;
  readonly nodes: readonly CfgNode[];
  readonly edges: readonly CfgEdge[];
}

export interface SymbolNode {
  readonly id: string;
  readonly moduleId: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isDefaultExport: boolean;
  readonly isAsync: boolean;
  readonly parentSymbolId: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly hasControlFlow: boolean;
  readonly cfg: ControlFlowGraph | null;
}

export interface CallEdge {
  readonly id: string;
  readonly fromSymbolId: string;
  readonly toSymbolId: string;
  readonly fromModuleId: string;
  readonly toModuleId: string;
  readonly callSiteName: string;
  readonly isCrossFile: boolean;
  readonly isAsync: boolean;
  readonly line: number;
}

export type ComponentFramework =
  | "react"
  | "react-native"
  | "vue"
  | "solid"
  | "svelte"
  | "swiftui"
  | "compose";

export type ComponentRenderKind = "direct" | "conditional" | "loop" | "slot" | "dynamic" | "async";

export type ComponentRenderNodeKind =
  | "root"
  | "condition"
  | "loop"
  | "await"
  | "slot"
  | "child"
  | "element";

export interface ComponentRenderNode {
  readonly id: string;
  readonly kind: ComponentRenderNodeKind;
  readonly label: string;
  readonly targetComponentId: string | null;
  readonly targetComponentName: string | null;
  readonly detail: string | null;
  readonly span: SourceSpan | null;
}

export interface ComponentRenderEdge {
  readonly id: string;
  readonly from: string;
  readonly to: string;
  readonly label: string | null;
  readonly style: "solid" | "dashed";
}

export interface ComponentNode {
  readonly id: string;
  readonly moduleId: string;
  readonly name: string;
  readonly framework: ComponentFramework;
  readonly props: readonly string[];
  readonly emits: readonly string[];
  readonly slots: readonly string[];
  readonly hooks: readonly string[];
  readonly symbolId: string | null;
  readonly exported: boolean;
  readonly isDefaultExport: boolean;
  readonly span: SourceSpan;
  readonly renderNodes: readonly ComponentRenderNode[];
  readonly renderEdges: readonly ComponentRenderEdge[];
}

export interface ComponentEdge {
  readonly id: string;
  readonly fromComponentId: string;
  readonly toComponentId: string | null;
  readonly toComponentName: string;
  readonly kind: ComponentRenderKind;
  readonly condition: string | null;
  readonly propsPassed: readonly string[];
  readonly line: number;
  readonly isExternal: boolean;
}

export type DataFormat = "json" | "yaml";

export type DataValueKind =
  | "document"
  | "object"
  | "array"
  | "string"
  | "number"
  | "boolean"
  | "null"
  | "alias";

export interface DataTreeNode {
  readonly id: string;
  readonly documentId: string;
  readonly parentId: string | null;
  readonly key: string;
  readonly path: string;
  readonly kind: DataValueKind;
  readonly valuePreview: string | null;
  readonly childIds: readonly string[];
  readonly depth: number;
  readonly anchor: string | null;
  readonly span: SourceSpan;
}

export type DataTreeLinkKind = "ref" | "alias" | "depends-on" | "needs" | "extends";

export interface DataTreeLink {
  readonly id: string;
  readonly fromNodeId: string;
  readonly toNodeId: string;
  readonly kind: DataTreeLinkKind;
  readonly label: string;
}

export interface DataTreeDocument {
  readonly id: string;
  readonly path: string;
  readonly directory: string;
  readonly name: string;
  readonly format: DataFormat;
  readonly rootNodeId: string;
  readonly lineCount: number;
  readonly nodes: readonly DataTreeNode[];
  readonly links: readonly DataTreeLink[];
}

export interface AnalyzerDiagnostic {
  readonly severity: "info" | "warning" | "error";
  readonly file: string;
  readonly line: number;
  readonly message: string;
}

export interface CodeflowStats {
  readonly moduleCount: number;
  readonly symbolCount: number;
  readonly moduleEdgeCount: number;
  readonly callEdgeCount: number;
  readonly cfgNodeCount: number;
  readonly componentCount: number;
  readonly componentEdgeCount: number;
  readonly dataDocumentCount: number;
  readonly dataNodeCount: number;
}

export interface CodeflowIR {
  readonly schemaVersion: IRSchemaVersion;
  readonly projectName: string;
  readonly languages: readonly string[];
  readonly digest: string;
  readonly stats: CodeflowStats;
  readonly modules: readonly ModuleNode[];
  readonly moduleEdges: readonly ModuleEdge[];
  readonly symbols: readonly SymbolNode[];
  readonly callEdges: readonly CallEdge[];
  readonly components: readonly ComponentNode[];
  readonly componentEdges: readonly ComponentEdge[];
  readonly dataTrees: readonly DataTreeDocument[];
  readonly diagnostics: readonly AnalyzerDiagnostic[];
}

export function serializeIR(ir: CodeflowIR): string {
  return `${JSON.stringify(ir, null, 2)}\n`;
}
