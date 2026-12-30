import type {
  AnalyzerDiagnostic,
  CallEdge,
  ComponentEdge,
  ComponentNode,
  DataTreeDocument,
  ModuleEdge,
  ModuleNode,
  SymbolNode,
  VirtualFile,
} from "./ir.ts";
import { compareStrings } from "./id.ts";

export interface LanguageAnalysisResult {
  readonly language: string;
  readonly languages?: readonly string[];
  readonly modules: readonly ModuleNode[];
  readonly moduleEdges: readonly ModuleEdge[];
  readonly symbols: readonly SymbolNode[];
  readonly callEdges: readonly CallEdge[];
  readonly components?: readonly ComponentNode[];
  readonly componentEdges?: readonly ComponentEdge[];
  readonly dataTrees?: readonly DataTreeDocument[];
  readonly diagnostics: readonly AnalyzerDiagnostic[];
}

export interface LanguageAdapter {
  readonly id: string;
  readonly displayName: string;
  readonly extensions: readonly string[];
  canHandle(filePath: string): boolean;
  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult;
}

export class AdapterRegistry {
  private readonly adapters: Map<string, LanguageAdapter> = new Map();

  register(adapter: LanguageAdapter): this {
    this.adapters.set(adapter.id, adapter);

    return this;
  }

  get(id: string): LanguageAdapter | undefined {
    return this.adapters.get(id);
  }

  list(): readonly LanguageAdapter[] {
    return [...this.adapters.values()].sort((a, b) => compareStrings(a.id, b.id));
  }

  resolveForFile(filePath: string): LanguageAdapter | undefined {
    for (const adapter of this.list()) {
      if (adapter.canHandle(filePath)) {
        return adapter;
      }
    }

    return undefined;
  }
}
