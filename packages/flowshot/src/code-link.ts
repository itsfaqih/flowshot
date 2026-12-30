import { readFile, writeFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { z } from "zod";
import { analyzeFiles } from "./codeflow/core/analyze.ts";
import { analyzePaths, loadVirtualFilesFromPaths } from "./codeflow/core/fs-loader.ts";
import type { CodeflowIR } from "./codeflow/core/ir.ts";
import { emitMermaid } from "./codeflow/core/mermaid.ts";
import { detectDefaultMode, type DiagramMode, type ZoomLevel } from "./codeflow/core/zoom.ts";
import {
  codeGraphFileName,
  parseCodeGraphBundle,
  type CodeGraphBundle,
} from "./codeflow-browser.ts";
import { extractStaticInventory, filterInventoryForPlatform } from "./inventory.ts";
import {
  computeImpactWithLeanEngine,
  leanEngineVersion,
  linkCodeWithLeanEngine,
  type CodeLinkReport,
  type EngineDiscoveredState,
  type ImpactReport,
  type LeanCodeGraph,
  type StaticTarget,
} from "./lean-engine.ts";
import { readManifest } from "./manifest-file.ts";

const qaReportFileName = "qa-report.json";
const PlatformKindSchema = z.enum(["web", "electron", "mobile", "desktop"]);

export {
  analyzeFiles,
  analyzePaths,
  codeGraphFileName,
  detectDefaultMode,
  emitMermaid,
  loadVirtualFilesFromPaths,
  type CodeGraphBundle,
  type CodeflowIR,
  type DiagramMode,
  type ZoomLevel,
};

/** Projects a `CodeflowIR` into the canonical Lean 4 `CodeGraph` wire format. */
export const codeflowIrToLeanGraph = (ir: CodeflowIR): LeanCodeGraph => ({
  modules: ir.modules.map((m) => ({
    id: m.id,
    path: m.path,
    language: m.language,
    symbolIds: [...m.symbolIds],
  })),
  moduleEdges: ir.moduleEdges.map((e) => ({
    fromId: e.fromModuleId,
    toId: e.toModuleId,
    kind: e.kind,
  })),
  symbols: ir.symbols.map((s) => ({
    id: s.id,
    moduleId: s.moduleId,
    name: s.name,
    qualifiedName: s.qualifiedName,
    kind: s.kind,
    exported: s.exported,
    startLine: s.span.startLine,
    endLine: s.span.endLine,
  })),
  callEdges: ir.callEdges.map((e) => ({
    fromId: e.fromSymbolId,
    toId: e.toSymbolId,
    kind: e.isAsync ? "await" : "call",
  })),
  components: ir.components.map((c) => ({
    id: c.id,
    moduleId: c.moduleId,
    name: c.name,
    framework: c.framework,
    symbolId: c.symbolId,
    startLine: c.span.startLine,
    endLine: c.span.endLine,
  })),
  componentEdges: ir.componentEdges.flatMap((e) =>
    e.toComponentId === null
      ? []
      : [{ fromId: e.fromComponentId, toId: e.toComponentId, kind: e.kind }],
  ),
});

export type CodeGraphRead =
  | { readonly kind: "ok"; readonly bundle: CodeGraphBundle }
  | { readonly kind: "missing" | "invalid"; readonly message: string };

/** Reads and validates `code-graph.json` from a crawl output directory. */
export const readCodeGraphBundle = async (dir: string): Promise<CodeGraphRead> => {
  const filePath = join(dir, codeGraphFileName);
  let text: string;

  try {
    text = await readFile(filePath, "utf8");
  } catch (error) {
    if (error instanceof Error && "code" in error && error.code === "ENOENT")
      return { kind: "missing", message: `No code graph found: ${filePath} does not exist.` };
    throw error;
  }

  let raw: z.infer<typeof z.json>;

  try {
    raw = z.json().parse(JSON.parse(text));
  } catch (error) {
    const detail = error instanceof Error ? error.message : String(error);

    return { kind: "invalid", message: `${filePath} is not valid JSON: ${detail}` };
  }

  const bundle = parseCodeGraphBundle(raw);

  if (bundle === null)
    return { kind: "invalid", message: `${filePath} is not a valid code graph bundle.` };

  return { kind: "ok", bundle };
};

/** Links a set of discovered states and static targets to a local codebase using the Lean 4 engine. */
export const linkDiscoveryToSource = async (input: {
  readonly sourceDir: string;
  readonly targets: readonly StaticTarget[];
  readonly discovered: readonly EngineDiscoveredState[];
  readonly excludePaths?: readonly string[] | undefined;
  readonly engineBinary?: string | undefined;
}): Promise<CodeGraphBundle> => {
  const resolvedSource = resolve(input.sourceDir);

  const { ir } =
    input.excludePaths === undefined
      ? analyzePaths([resolvedSource])
      : analyzePaths([resolvedSource], { excludePaths: input.excludePaths });

  const codeGraph = codeflowIrToLeanGraph(ir);
  const engineVersion = await leanEngineVersion(input.engineBinary);

  const linkReport = await linkCodeWithLeanEngine(
    {
      targets: input.targets,
      discovered: input.discovered,
      codeGraph,
    },
    input.engineBinary,
  );

  return {
    version: 1,
    engineVersion,
    sourceDir: resolvedSource,
    ir,
    linkReport,
  };
};

const DiscoveredStatesFile = z.object({
  platform: PlatformKindSchema.optional(),
  discovered: z.array(
    z.object({
      id: z.string(),
      title: z.string(),
      location: z.string(),
      depth: z.number().int().nonnegative(),
      replayPath: z.array(
        z.object({
          kind: z.string(),
          role: z.string(),
          name: z.string(),
          target: z.string(),
          value: z.string().optional(),
        }),
      ),
    }),
  ),
});

type LoadedDiscovery = {
  readonly platform: z.infer<typeof PlatformKindSchema>;
  readonly discovered: EngineDiscoveredState[];
};

const loadDiscoveredStatesFromDir = async (dir: string): Promise<LoadedDiscovery> => {
  const qaPath = join(dir, qaReportFileName);
  let qaText: string | null = null;

  try {
    qaText = await readFile(qaPath, "utf8");
  } catch (error) {
    if (!(error instanceof Error && "code" in error && error.code === "ENOENT")) throw error;
  }

  if (qaText !== null) {
    const parsed = DiscoveredStatesFile.safeParse(JSON.parse(qaText));

    if (!parsed.success) {
      throw new Error(`Corrupt ${qaPath}: ${z.prettifyError(parsed.error)}`);
    }

    return {
      platform: parsed.data.platform ?? "web",
      discovered: parsed.data.discovered,
    };
  }

  const manifestRead = await readManifest(dir);

  if (manifestRead.kind !== "ok")
    throw new Error(`No qa-report.json or valid manifest.json found in ${dir}.`);

  return {
    platform: "web",
    discovered: manifestRead.manifest.screens.map((screen) => ({
      id: screen.id,
      title: screen.title,
      location: screen.urlPattern,
      depth: screen.kind === "page" && screen.reachedFrom === null ? 0 : 1,
      replayPath:
        screen.reachedFrom === null
          ? []
          : [
              {
                kind: screen.reachedFrom.trigger.role === "link" ? "navigate" : "click",
                role: screen.reachedFrom.trigger.role,
                name: screen.reachedFrom.trigger.name,
                target: screen.examples[0]?.url ?? screen.urlPattern,
              },
            ],
    })),
  };
};

/** Computes a Lean-verified `CodeGraphBundle` in memory without modifying disk (safe for read-only MCP queries). */
export const computeCodeGraphForOutputDir = async (input: {
  readonly outDir: string;
  readonly sourceDir: string;
  readonly engineBinary?: string | undefined;
}): Promise<CodeGraphBundle> => {
  const outDir = resolve(input.outDir);
  const sourceDir = resolve(input.sourceDir);

  const [loaded, allTargets] = await Promise.all([
    loadDiscoveredStatesFromDir(outDir),
    extractStaticInventory(sourceDir),
  ]);

  const targets = filterInventoryForPlatform(allTargets, loaded.platform);

  return linkDiscoveryToSource({
    sourceDir,
    targets,
    discovered: loaded.discovered,
    excludePaths: [outDir],
    engineBinary: input.engineBinary,
  });
};

/** Links an existing crawl directory (`qa-report.json` or `manifest.json`) to `sourceDir` and writes `code-graph.json`. */
export const linkOutputDirToSource = async (input: {
  readonly outDir: string;
  readonly sourceDir: string;
  readonly engineBinary?: string | undefined;
}): Promise<CodeGraphBundle> => {
  const outDir = resolve(input.outDir);
  const bundle = await computeCodeGraphForOutputDir(input);
  await writeFile(join(outDir, codeGraphFileName), `${JSON.stringify(bundle, null, 2)}\n`);

  return bundle;
};

export type CodeImpactResult = {
  readonly bundle: CodeGraphBundle;
  readonly impact: ImpactReport;
};

/** Computes Lean 4 verified UI change-impact for changed source files against a crawl output directory. */
export const computeImpactForOutputDir = async (input: {
  readonly outDir: string;
  readonly sourceDir?: string | undefined;
  readonly changedPaths: readonly string[];
  readonly persist?: boolean | undefined;
  readonly engineBinary?: string | undefined;
}): Promise<CodeImpactResult> => {
  const outDir = resolve(input.outDir);
  let bundle: CodeGraphBundle;

  const existing = await readCodeGraphBundle(outDir);

  if (existing.kind === "ok" && input.sourceDir === undefined) {
    bundle = existing.bundle;
  } else {
    const resolvedSource =
      input.sourceDir ?? (existing.kind === "ok" ? existing.bundle.sourceDir : undefined);

    if (resolvedSource === undefined)
      throw new Error(
        `No code-graph.json in ${outDir} and no --source provided. Run \`flowshot link ${outDir} --source <dir>\` first.`,
      );

    bundle =
      input.persist === false
        ? await computeCodeGraphForOutputDir({
            outDir,
            sourceDir: resolvedSource,
            engineBinary: input.engineBinary,
          })
        : await linkOutputDirToSource({
            outDir,
            sourceDir: resolvedSource,
            engineBinary: input.engineBinary,
          });
  }

  const impact = await computeImpactWithLeanEngine(
    {
      changedPaths: input.changedPaths,
      codeGraph: codeflowIrToLeanGraph(bundle.ir),
      links: bundle.linkReport.links,
    },
    input.engineBinary,
  );

  return { bundle, impact };
};

export const describeCodeLinkReport = (report: CodeLinkReport): string =>
  `Code links: ${report.mappedStateIds.length}/${report.links.length} screens mapped, ${report.orphanComponentIds.length} orphan components, ${report.orphanModuleIds.length} orphan component modules (digest ${report.digest}).`;
