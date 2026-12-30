import { z } from "zod";

export type DiagramMode = "code" | "components" | "data";

export type ZoomLevel = 0 | 1 | 2;

const ZoomTargetSchema = z.object({
  level: z.union([z.literal(0), z.literal(1), z.literal(2)]),
  focusId: z.string().nullable(),
  label: z.string(),
});

const ZoomViewNodeSchema = z.object({
  id: z.string(),
  mermaidId: z.string(),
  label: z.string(),
  subtitle: z.string(),
  kind: z.string(),
  glyph: z.string(),
  styleClass: z.string(),
  groupId: z.string().nullable().optional(),
  drillTarget: ZoomTargetSchema.nullable().optional(),
  detail: z.string().nullable().optional(),
});

const EmittedMermaidSchema = z.object({
  code: z.string(),
  view: z.object({
    level: z.number(),
    focusId: z.string().nullable(),
    title: z.string(),
    subtitle: z.string(),
    digest: z.string(),
  }),
  nodeByMermaidId: z.record(z.string(), ZoomViewNodeSchema),
});

export type ZoomViewNode = z.infer<typeof ZoomViewNodeSchema>;

export type EmittedMermaid = z.infer<typeof EmittedMermaidSchema>;

const BrowserScreenCodeLinkSchema = z.object({
  stateId: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  matchedTargetIds: z.array(z.string()),
  entryModules: z.array(z.string()),
  reachableModules: z.array(z.string()),
  entryComponents: z.array(z.string()),
  reachableComponents: z.array(z.string()),
  handlerSymbols: z.array(z.string()),
  reachableSymbols: z.array(z.string()),
});

export type BrowserScreenCodeLink = z.infer<typeof BrowserScreenCodeLinkSchema>;

const CodeGraphBundleSchema = z.object({
  version: z.literal(1),
  engineVersion: z.string(),
  sourceDir: z.string(),
  ir: z.object({
    projectName: z.string(),
    languages: z.array(z.string()),
    digest: z.string(),
    stats: z.object({
      moduleCount: z.number().int().nonnegative(),
      symbolCount: z.number().int().nonnegative(),
      moduleEdgeCount: z.number().int().nonnegative(),
      callEdgeCount: z.number().int().nonnegative(),
      cfgNodeCount: z.number().int().nonnegative(),
      componentCount: z.number().int().nonnegative(),
      componentEdgeCount: z.number().int().nonnegative(),
      dataDocumentCount: z.number().int().nonnegative(),
      dataNodeCount: z.number().int().nonnegative(),
    }),
    modules: z.array(z.object({ id: z.string(), path: z.string(), language: z.string() })),
    symbols: z.array(
      z.object({
        id: z.string(),
        qualifiedName: z.string(),
        kind: z.string(),
        hasControlFlow: z.boolean(),
      }),
    ),
    components: z.array(z.object({ id: z.string(), name: z.string(), framework: z.string() })),
    dataTrees: z.array(z.object({ id: z.string(), path: z.string(), format: z.string() })),
  }),
  linkReport: z.object({
    links: z.array(BrowserScreenCodeLinkSchema),
    mappedStateIds: z.array(z.string()),
    unmappedStateIds: z.array(z.string()),
    orphanComponentIds: z.array(z.string()),
    orphanModuleIds: z.array(z.string()),
    digest: z.string(),
  }),
});

export type CodeGraphBundle = z.infer<typeof CodeGraphBundleSchema>;

export type CodeGraphLoad =
  | { readonly kind: "ok"; readonly bundle: CodeGraphBundle }
  | { readonly kind: "missing"; readonly message: string }
  | { readonly kind: "failed"; readonly message: string };

const ServerError = z.object({ error: z.string() });

export const getAvailableModes = (ir: CodeGraphBundle["ir"]): DiagramMode[] => {
  const modes: DiagramMode[] = [];

  if (ir.modules.length > 0 || ir.symbols.length > 0) modes.push("code");

  if (ir.components.length > 0) modes.push("components");

  if (ir.dataTrees.length > 0) modes.push("data");

  return modes.length > 0 ? modes : ["code"];
};

export const detectDefaultMode = (ir: CodeGraphBundle["ir"]): DiagramMode => {
  if (ir.modules.length === 0 && ir.dataTrees.length > 0) return "data";

  if (ir.components.length > 0 && ir.components.length >= ir.modules.length / 2)
    return "components";

  return "code";
};

export const getZoomLevelsForMode = (
  mode: DiagramMode,
): readonly { readonly level: ZoomLevel; readonly shortName: string }[] => {
  if (mode === "components") {
    return [
      { level: 0, shortName: "L0 · Tree" },
      { level: 1, shortName: "L1 · Subtree" },
      { level: 2, shortName: "L2 · Render" },
    ];
  }

  if (mode === "data") {
    return [
      { level: 0, shortName: "L0 · Docs" },
      { level: 1, shortName: "L1 · Schema" },
      { level: 2, shortName: "L2 · Branch" },
    ];
  }

  return [
    { level: 0, shortName: "L0 · Modules" },
    { level: 1, shortName: "L1 · Calls" },
    { level: 2, shortName: "L2 · CFG" },
  ];
};

const fetchCodeGraph = async (): Promise<CodeGraphLoad> => {
  let response: Response;

  try {
    response = await fetch("/api/code-graph", { headers: { accept: "application/json" } });
  } catch (error) {
    const reason = error instanceof Error ? error.message : String(error);

    return { kind: "failed", message: `Could not reach the flowshot server: ${reason}` };
  }

  let parsedJson: z.infer<typeof z.json>;

  try {
    parsedJson = z.json().parse(await response.json());
  } catch {
    return {
      kind: "failed",
      message: `The server sent a response that is not JSON (HTTP ${response.status}).`,
    };
  }

  if (!response.ok) {
    const err = ServerError.safeParse(parsedJson);
    const message = err.success ? err.data.error : `HTTP ${response.status}`;

    return response.status === 404 ? { kind: "missing", message } : { kind: "failed", message };
  }

  const parsed = CodeGraphBundleSchema.safeParse(parsedJson);

  if (!parsed.success) {
    return { kind: "failed", message: "The code-graph.json payload is not valid." };
  }

  return { kind: "ok", bundle: parsed.data };
};

let pending: Promise<CodeGraphLoad> | undefined;

export const loadCodeGraph = (): Promise<CodeGraphLoad> => {
  pending ??= fetchCodeGraph();

  return pending;
};

/** Fetch a pre-rendered Mermaid zoom view directly from the native Lean 4 HTTP server (`/api/code-zoom`). */
export const fetchCodeZoom = async (
  mode: DiagramMode,
  level: ZoomLevel,
  focusId: string | null,
): Promise<EmittedMermaid> => {
  const params = new URLSearchParams({ mode, level: String(level) });

  if (focusId !== null) params.set("focus", focusId);

  const response = await fetch(`/api/code-zoom?${params.toString()}`, {
    headers: { accept: "application/json" },
  });

  if (!response.ok) {
    throw new Error(`Lean zoom API returned HTTP ${response.status}`);
  }

  const raw: z.infer<typeof z.json> = z.json().parse(await response.json());

  return EmittedMermaidSchema.parse(raw);
};
