import { createJsonAdapter, createYamlAdapter } from "../adapters/data/adapter.ts";
import { createGoAdapter } from "../adapters/go/adapter.ts";
import { createJavaAdapter } from "../adapters/java/adapter.ts";
import { createKotlinAdapter } from "../adapters/kotlin/adapter.ts";
import { createPhpAdapter } from "../adapters/php/adapter.ts";
import { createPythonAdapter } from "../adapters/python/adapter.ts";
import { createRustAdapter } from "../adapters/rust/adapter.ts";
import { createSvelteAdapter } from "../adapters/svelte/adapter.ts";
import { createSwiftAdapter } from "../adapters/swift/adapter.ts";
import { createTypeScriptAdapter } from "../adapters/typescript/adapter.ts";
import { createVueAdapter } from "../adapters/vue/adapter.ts";
import { AdapterRegistry, type LanguageAdapter } from "./adapter.ts";
import {
  compareStrings,
  fnv1a64Hex,
  getDirectory,
  makeModuleEdgeId,
  makeModuleId,
  normalizePath,
} from "./id.ts";
import {
  IR_SCHEMA_VERSION,
  type AnalyzerDiagnostic,
  type CallEdge,
  type CodeflowIR,
  type ComponentEdge,
  type ComponentNode,
  type DataTreeDocument,
  type ModuleEdge,
  type ModuleNode,
  type SymbolNode,
  type VirtualFile,
} from "./ir.ts";

export interface AnalyzeOptions {
  readonly projectName?: string;
  readonly registry?: AdapterRegistry;
}

export function createDefaultRegistry(): AdapterRegistry {
  return new AdapterRegistry()
    .register(createTypeScriptAdapter())
    .register(createGoAdapter())
    .register(createJavaAdapter())
    .register(createKotlinAdapter())
    .register(createSwiftAdapter())
    .register(createPythonAdapter())
    .register(createPhpAdapter())
    .register(createRustAdapter())
    .register(createVueAdapter())
    .register(createSvelteAdapter())
    .register(createJsonAdapter())
    .register(createYamlAdapter());
}

const CROSS_ADAPTER_EXTENSIONS = [
  ".ts",
  ".tsx",
  ".mts",
  ".cts",
  ".js",
  ".jsx",
  ".mjs",
  ".cjs",
  ".svelte",
  ".vue",
  ".svelte.ts",
  ".svelte.js",
];

function resolveCrossAdapterRelative(
  fromPath: string,
  specifier: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  if (!specifier.startsWith(".") && !specifier.startsWith("@/") && !specifier.startsWith("$lib/")) {
    return null;
  }

  let rawBase: string;

  if (specifier.startsWith("$lib/")) {
    rawBase = `src/lib/${specifier.slice(5)}`;
  } else if (specifier.startsWith("@/")) {
    rawBase = `src/${specifier.slice(2)}`;
  } else {
    const dir = getDirectory(fromPath);
    rawBase = dir === "." ? specifier : `${dir}/${specifier}`;
  }

  const normalized = normalizePath(rawBase);

  if (knownPaths.has(normalized)) return normalized;

  const strippedJs = normalized.replace(/\.(mjs|cjs|jsx|js)$/i, "");

  for (const ext of CROSS_ADAPTER_EXTENSIONS) {
    const candidate = normalizePath(`${normalized}${ext}`);

    if (knownPaths.has(candidate)) return candidate;

    if (strippedJs !== normalized) {
      const strippedCandidate = normalizePath(`${strippedJs}${ext}`);

      if (knownPaths.has(strippedCandidate)) return strippedCandidate;
    }
  }

  for (const ext of [".ts", ".tsx", ".js", ".jsx", ".svelte", ".vue"]) {
    const idxCandidate = normalizePath(`${strippedJs}/index${ext}`);

    if (knownPaths.has(idxCandidate)) return idxCandidate;
  }

  return null;
}

/**
 * Deterministically analyzes a set of virtual source files across registered LanguageAdapters
 * and returns a versioned, canonicalized, sorted CodeflowIR document.
 */
export function analyzeFiles(
  files: readonly VirtualFile[],
  options: AnalyzeOptions = {},
): CodeflowIR {
  const registry = options.registry ?? createDefaultRegistry();
  const projectName = options.projectName?.trim() || "workspace";

  // Group files by adapter deterministically
  const filesByAdapter = new Map<LanguageAdapter, VirtualFile[]>();

  const normalizedSorted = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  for (const file of normalizedSorted) {
    const adapter = registry.resolveForFile(file.path);

    if (!adapter) continue;
    const bucket = filesByAdapter.get(adapter) ?? [];
    bucket.push(file);
    filesByAdapter.set(adapter, bucket);
  }

  const orderedAdapters = [...filesByAdapter.keys()].sort((a, b) => compareStrings(a.id, b.id));

  const modules: ModuleNode[] = [];
  const moduleEdges: ModuleEdge[] = [];
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const components: ComponentNode[] = [];
  const componentEdges: ComponentEdge[] = [];
  const dataTrees: DataTreeDocument[] = [];
  const diagnostics: AnalyzerDiagnostic[] = [];
  const languages = new Set<string>();

  for (const adapter of orderedAdapters) {
    const adapterFiles = filesByAdapter.get(adapter) ?? [];

    if (adapterFiles.length === 0) continue;

    const result = adapter.analyze(adapterFiles);

    if (result.languages && result.languages.length > 0) {
      for (const lang of result.languages) languages.add(lang);
    } else {
      languages.add(result.language);
    }

    modules.push(...result.modules);
    moduleEdges.push(...result.moduleEdges);
    symbols.push(...result.symbols);
    callEdges.push(...result.callEdges);

    if (result.components) components.push(...result.components);

    if (result.componentEdges) componentEdges.push(...result.componentEdges);

    if (result.dataTrees) dataTrees.push(...result.dataTrees);
    diagnostics.push(...result.diagnostics);
  }

  // Deterministic cross-adapter relative import resolution pass (e.g. `.ts` <-> `.svelte` <-> `.vue`).
  const allKnownPaths = new Set(modules.map((m) => m.path));
  const existingEdgeIds = new Set(moduleEdges.map((e) => e.id));

  for (let i = 0; i < modules.length; i += 1) {
    const mod = modules[i]!;
    let changed = false;

    const updatedImports = mod.imports.map((imp) => {
      if (imp.resolvedModuleId !== null) return imp;
      const targetPath = resolveCrossAdapterRelative(mod.path, imp.specifier, allKnownPaths);

      if (targetPath === null) return imp;
      const targetModuleId = makeModuleId(targetPath);

      if (targetModuleId === mod.id) return imp;
      changed = true;

      const edgeKind = imp.isTypeOnly ? "type-import" : "import";
      const edgeId = makeModuleEdgeId(mod.id, targetModuleId, edgeKind);

      if (!existingEdgeIds.has(edgeId)) {
        existingEdgeIds.add(edgeId);
        moduleEdges.push({
          id: edgeId,
          fromModuleId: mod.id,
          toModuleId: targetModuleId,
          kind: edgeKind,
          specifiers: imp.specifiers.map((s) => s.local),
          line: imp.span.startLine,
        });
      }

      return {
        ...imp,
        resolvedModuleId: targetModuleId,
        isExternal: false,
      };
    });

    if (changed) {
      modules[i] = { ...mod, imports: updatedImports };
    }
  }

  modules.sort((a, b) => compareStrings(a.id, b.id));
  moduleEdges.sort(
    (a, b) =>
      compareStrings(a.fromModuleId, b.fromModuleId) ||
      compareStrings(a.toModuleId, b.toModuleId) ||
      compareStrings(a.kind, b.kind) ||
      a.line - b.line,
  );
  symbols.sort((a, b) => compareStrings(a.id, b.id));
  callEdges.sort(
    (a, b) =>
      compareStrings(a.fromSymbolId, b.fromSymbolId) ||
      compareStrings(a.toSymbolId, b.toSymbolId) ||
      a.line - b.line ||
      compareStrings(a.callSiteName, b.callSiteName),
  );
  components.sort((a, b) => compareStrings(a.id, b.id));
  componentEdges.sort(
    (a, b) =>
      compareStrings(a.fromComponentId, b.fromComponentId) ||
      compareStrings(a.toComponentId ?? a.toComponentName, b.toComponentId ?? b.toComponentName) ||
      a.line - b.line,
  );
  dataTrees.sort((a, b) => compareStrings(a.id, b.id));
  diagnostics.sort(
    (a, b) =>
      compareStrings(a.file, b.file) || a.line - b.line || compareStrings(a.message, b.message),
  );

  let cfgNodeCount = 0;

  for (const sym of symbols) {
    if (sym.cfg) {
      cfgNodeCount += sym.cfg.nodes.length;
    }
  }

  let dataNodeCount = 0;

  for (const doc of dataTrees) {
    dataNodeCount += doc.nodes.length;
  }

  const sortedLanguages = [...languages].sort(compareStrings);

  const stats = {
    moduleCount: modules.length,
    symbolCount: symbols.length,
    moduleEdgeCount: moduleEdges.length,
    callEdgeCount: callEdges.length,
    cfgNodeCount,
    componentCount: components.length,
    componentEdgeCount: componentEdges.length,
    dataDocumentCount: dataTrees.length,
    dataNodeCount,
  } as const;

  const digestPayload = JSON.stringify({
    schemaVersion: IR_SCHEMA_VERSION,
    projectName,
    languages: sortedLanguages,
    stats,
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    dataTrees,
    diagnostics,
  });

  return {
    schemaVersion: IR_SCHEMA_VERSION,
    projectName,
    languages: sortedLanguages,
    digest: fnv1a64Hex(digestPayload),
    stats,
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    dataTrees,
    diagnostics,
  };
}
