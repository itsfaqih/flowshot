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

/** Validated bundle written to `code-graph.json` and served at `GET /api/code-graph`. */
export const CodeGraphBundleHeader = z.object({
  version: z.literal(1),
  engineVersion: z.string(),
  sourceDir: z.string(),
  linkReport: BrowserCodeLinkReport,
  ir: z.object({
    schemaVersion: z.literal("1.0.0"),
    projectName: z.string(),
    languages: z.array(z.string()),
    digest: z.string(),
    stats: CodeflowStatsSchema,
    modules: z.array(
      z.object({
        id: z.string(),
        path: z.string(),
        directory: z.string(),
        name: z.string(),
        language: z.string(),
        lineCount: z.number().int().nonnegative(),
        symbolIds: z.array(z.string()),
      }),
    ),
    components: z.array(
      z.object({
        id: z.string(),
        moduleId: z.string(),
        name: z.string(),
        framework: z.enum(["react", "vue", "solid", "svelte"]),
        span: SourceSpanSchema,
      }),
    ),
  }),
});

export type CodeGraphBundle = {
  readonly version: 1;
  readonly engineVersion: string;
  readonly sourceDir: string;
  readonly ir: CodeflowIR;
  readonly linkReport: BrowserCodeLinkReport;
};

const FullCodeflowIr = z.custom<CodeflowIR>(
  (value) => CodeGraphBundleHeader.shape.ir.safeParse(value).success,
);

const CodeGraphBundleContract = z.object({
  version: z.literal(1),
  engineVersion: z.string(),
  sourceDir: z.string(),
  ir: FullCodeflowIr,
  linkReport: BrowserCodeLinkReport,
});

/** Validates an untrusted JSON payload and returns a typed `CodeGraphBundle`. */
export const parseCodeGraphBundle = (raw: z.infer<typeof z.json>): CodeGraphBundle | null => {
  const checked = CodeGraphBundleContract.safeParse(raw);

  return checked.success ? checked.data : null;
};
