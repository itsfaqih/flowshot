import { readFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { type CallToolResult, McpServer } from "@modelcontextprotocol/server";
import { StdioServerTransport } from "@modelcontextprotocol/server/stdio";
import { z } from "zod";
import pkg from "../package.json" with { type: "json" };
import type { BrowserSource } from "./browser.ts";
import {
  analyzePaths,
  computeCodeGraphForOutputDir,
  computeImpactForOutputDir,
  describeCodeLinkReport,
  detectDefaultMode,
  emitMermaid,
  readCodeGraphBundle,
  type ZoomLevel,
} from "./code-link.ts";
import {
  PlatformKind,
  createExternalCliDriver,
  createPlaywrightElectronDriver,
  createRuneDesktopDriver,
} from "./driver.ts";
import { describeQaReport, exploreApp, readQaReport, type QaReport } from "./explore.ts";
import { crawlSite, exploreSite } from "./index.ts";
import { readSeedConfig } from "./inventory.ts";
import { readManifest } from "./manifest-file.ts";
import {
  defaultOutDir,
  describeCrawl,
  formatTrigger,
  type Manifest,
  type Screen,
} from "./manifest.ts";
import { startViewer, type Viewer } from "./server.ts";

const CrawlInput = z.object({
  url: z.url({ protocol: /^https?$/ }).describe("Start URL; links on the same origin are followed"),
  outDir: z
    .string()
    .optional()
    .describe(
      `Output directory, relative to the server's working directory (default ${defaultOutDir})`,
    ),
  maxPages: z.number().int().positive().optional().describe("Pages to load at most"),
  maxDepth: z.number().int().nonnegative().optional().describe("Link hops from the start URL"),
  samplesPerPattern: z
    .number()
    .int()
    .positive()
    .optional()
    .describe("Pages loaded per URL pattern before the rest are matched unvisited"),
  states: z
    .boolean()
    .optional()
    .describe("Also capture dialogs, menus, tabs and disclosures (default true)"),
  agentBrowserSession: z
    .string()
    .optional()
    .describe("Attach to this agent-browser session's browser, keeping its cookies and login"),
  cdpEndpoint: z.string().optional().describe("Attach to a running browser over CDP"),
});

const ExploreInput = z.object({
  target: z
    .string()
    .min(1)
    .describe(
      "Start URL (web), Electron app entrypoint (electron), or app bundle/id (mobile/desktop)",
    ),
  platform: PlatformKind.optional().describe("web | electron | mobile | desktop (default web)"),
  outDir: z
    .string()
    .optional()
    .describe(
      `Output directory, relative to the server's working directory (default ${defaultOutDir})`,
    ),
  sourceDir: z
    .string()
    .optional()
    .describe("Local repository path to extract static routes/screens for zero-miss coverage diff"),
  seedFile: z
    .string()
    .optional()
    .describe("Path to declarative seed/fixture JSON (form inputs, extra URLs, custom targets)"),
  maxStates: z.number().int().positive().optional().describe("Maximum unique states to discover"),
  maxDepth: z.number().int().nonnegative().optional().describe("Maximum BFS transition depth"),
  maxSteps: z.number().int().positive().optional().describe("Maximum actions executed"),
  driverCommand: z
    .string()
    .optional()
    .describe("External CLI driver binary for mobile (agent-device/Appium) or desktop (macOS AX)"),
  driverArgs: z.array(z.string()).optional().describe("Arguments passed to driverCommand"),
  runeBinary: z
    .string()
    .optional()
    .describe("Path to an Anomaly Rune native desktop binary (e.g. desktop-app)"),
  scene: z.string().optional().describe("Optional Rune demo scene name when using runeBinary"),
  theme: z.enum(["dark", "light"]).optional().describe("Rune theme (dark or light)"),
  size: z.string().optional().describe("Rune viewport size WxH (default 1280x800)"),
  realtime: z.boolean().optional().describe("Run Rune binary in --realtime live sidecar mode"),
  agentBrowserSession: z
    .string()
    .optional()
    .describe("Attach to this agent-browser session's browser, keeping its cookies and login"),
  cdpEndpoint: z.string().optional().describe("Attach to a running browser over CDP"),
});

const DirInput = z.object({
  dir: z.string().optional().describe(`Crawl output directory (default ${defaultOutDir})`),
});

const AnalyzeCodeInput = z.object({
  sourceDir: z.string().min(1).describe("Local repository or source directory to analyze"),
  mode: z
    .enum(["code", "components", "data"])
    .optional()
    .describe("Diagram mode: code | components | data (auto-detected if omitted)"),
  level: z
    .number()
    .int()
    .refine((n): n is ZoomLevel => n === 0 || n === 1 || n === 2, {
      message: "level must be 0, 1, or 2",
    })
    .optional()
    .describe("Semantic zoom level: 0 (Architecture/Tree), 1 (Call Graph/Subtree), 2 (CFG/Render)"),
  focus: z.string().optional().describe("Optional module path, symbol, or component ID to focus"),
});

const ScreenCodeInput = z.object({
  id: z.string().min(1).describe("Screen or state id from list_screens or get_qa_checklist"),
  dir: z.string().optional().describe(`Crawl output directory (default ${defaultOutDir})`),
  sourceDir: z
    .string()
    .optional()
    .describe("Optional source directory to link on the fly if code-graph.json does not exist"),
});

const CodeImpactInput = z.object({
  changedPaths: z
    .array(z.string().min(1))
    .min(1)
    .describe("Changed source file paths (relative to repo root or absolute)"),
  dir: z.string().optional().describe(`Crawl output directory (default ${defaultOutDir})`),
  sourceDir: z
    .string()
    .optional()
    .describe("Optional source directory to link if code-graph.json does not exist"),
});

const ScreenInput = DirInput.extend({
  id: z.string().describe("Screen id from list_screens"),
});

const text = (body: string): CallToolResult => ({ content: [{ type: "text", text: body }] });

const failure = (body: string): CallToolResult => ({ ...text(body), isError: true });

const summary = (screen: Screen): string => {
  const unvisited = screen.examples.filter((example) => !example.visited).length;

  const reached =
    screen.reachedFrom === null
      ? "start"
      : `reached from ${screen.reachedFrom.screenId} via ${formatTrigger(screen.reachedFrom.trigger)}`;

  return `- ${screen.id} ${screen.urlPattern} "${screen.title}" (${screen.kind}, ${reached}; ${screen.examples.length} URLs, ${unvisited} matched without loading)`;
};

const describeManifest = (manifest: Manifest, dir: string): string =>
  [
    `${describeCrawl(manifest)} Output in ${dir}.`,
    ...manifest.screens.map(summary),
    ...(manifest.errors.length === 0
      ? []
      : ["Errors:", ...manifest.errors.map((error) => `- ${error.url}: ${error.message}`)]),
  ].join("\n");

const formatReplayPath = (
  steps: readonly { readonly role: string; readonly name: string }[],
): string =>
  steps.length === 0 ? "start" : steps.map((step) => `${step.role} "${step.name}"`).join(" -> ");

const describeChecklist = (report: QaReport, dir: string): string => {
  const lines = [
    `${describeQaReport(report)} Output in ${dir}.`,
    "QA Checklist (verified deterministic replay paths):",
    ...report.coverage.checklist.map(
      (item) =>
        `- [ ] ${item.stateId} ${item.location} "${item.title}" (depth ${item.depth}, ${item.outgoingTransitions} outgoing; path: ${formatReplayPath(item.replayPath)})`,
    ),
  ];

  if (report.coverage.uncoveredTargets.length > 0) {
    lines.push(
      "Uncovered static targets from source:",
      ...report.coverage.uncoveredTargets.map(
        (target) => `- [!] ${target.pattern} (${target.kind}, ${target.sourceFile})`,
      ),
    );
  }

  return lines.join("\n");
};

const sourceOf = (input: {
  readonly cdpEndpoint?: string | undefined;
  readonly agentBrowserSession?: string | undefined;
}): BrowserSource => {
  if (input.cdpEndpoint !== undefined) return { kind: "cdp", endpoint: input.cdpEndpoint };

  if (input.agentBrowserSession !== undefined)
    return { kind: "agent-browser", session: input.agentBrowserSession };

  return { kind: "launch" };
};

export type FlowshotMcp = {
  readonly server: McpServer;
  /** Stops the viewers the server opened, then the server. */
  readonly close: () => Promise<void>;
};

/** Builds the flowshot MCP server. Relative directories in tool input resolve against `cwd`. */
export const createMcpServer = (cwd = process.cwd()): FlowshotMcp => {
  const server = new McpServer({ name: "flowshot", version: pkg.version });
  const viewers = new Map<string, Viewer>();
  const dirOf = (dir: string | undefined): string => resolve(cwd, dir ?? defaultOutDir);

  server.registerTool(
    "crawl_site",
    {
      title: "Crawl a site",
      description:
        "Crawl a website and save one screenshot per distinct screen. Pages built from the same template with different data share one screenshot; their URLs are listed as examples.",
      inputSchema: CrawlInput,
    },
    async (input) => {
      const dir = dirOf(input.outDir);

      const manifest = await crawlSite(
        {
          startUrl: input.url,
          outDir: dir,
          maxPages: input.maxPages,
          maxDepth: input.maxDepth,
          samplesPerPattern: input.samplesPerPattern,
          states: input.states,
        },
        sourceOf(input),
      );

      return text(describeManifest(manifest, dir));
    },
  );

  server.registerTool(
    "explore_app",
    {
      title: "Explore all flows and states (Lean 4 verified)",
      description:
        "Run the Lean 4 formally-verified deterministic BFS state-graph crawler across a local web, Electron, mobile, or desktop app, returning a certified QA checklist with replay paths and any uncovered routes from source.",
      inputSchema: ExploreInput,
    },
    async (input) => {
      const dir = dirOf(input.outDir);
      const platform = input.platform ?? "web";
      const sourceDir = input.sourceDir === undefined ? undefined : resolve(cwd, input.sourceDir);

      const seed =
        input.seedFile === undefined
          ? undefined
          : await readSeedConfig(resolve(cwd, input.seedFile));

      if (input.runeBinary !== undefined) {
        const driver = await createRuneDesktopDriver({
          binary: resolve(cwd, input.runeBinary),
          scene: input.scene ?? (input.target === input.runeBinary ? undefined : input.target),
          theme: input.theme,
          size: input.size,
          realtime: input.realtime,
        });

        try {
          const { report } = await exploreApp(driver, {
            outDir: dir,
            maxStates: input.maxStates,
            maxDepth: input.maxDepth,
            maxSteps: input.maxSteps,
            sourceDir,
            seed,
          });

          return text(describeChecklist(report, dir));
        } finally {
          await driver.close();
        }
      }

      if (input.driverCommand !== undefined) {
        const driver = createExternalCliDriver({
          platform,
          startTarget: input.target,
          command: input.driverCommand,
          args: input.driverArgs,
        });

        try {
          const { report } = await exploreApp(driver, {
            outDir: dir,
            maxStates: input.maxStates,
            maxDepth: input.maxDepth,
            maxSteps: input.maxSteps,
            sourceDir,
            seed,
          });

          return text(describeChecklist(report, dir));
        } finally {
          await driver.close();
        }
      }

      if (platform === "electron") {
        const driver = await createPlaywrightElectronDriver({
          args: [resolve(cwd, input.target)],
          seed,
        });

        try {
          const { report } = await exploreApp(driver, {
            outDir: dir,
            maxStates: input.maxStates,
            maxDepth: input.maxDepth,
            maxSteps: input.maxSteps,
            sourceDir,
            seed,
          });

          return text(describeChecklist(report, dir));
        } finally {
          await driver.close();
        }
      }

      if (platform === "web") {
        const urlCheck = z.url({ protocol: /^https?$/ }).safeParse(input.target);

        if (!urlCheck.success) return failure(`Invalid web start URL: ${input.target}`);

        const { report } = await exploreSite(
          {
            startUrl: urlCheck.data,
            outDir: dir,
            maxStates: input.maxStates,
            maxDepth: input.maxDepth,
            maxSteps: input.maxSteps,
            sourceDir,
            seed,
          },
          sourceOf(input),
        );

        return text(describeChecklist(report, dir));
      }

      return failure(
        `Platform "${platform}" requires driverCommand (e.g. an agent-device, Appium, or macOS AX bridge).`,
      );
    },
  );

  server.registerTool(
    "get_qa_checklist",
    {
      title: "Get Lean-verified QA checklist",
      description:
        "Return the Lean 4 certified QA checklist, deterministic replay paths, and any uncovered source routes from a finished explore_app run.",
      inputSchema: DirInput,
      annotations: { readOnlyHint: true },
    },
    async (input) => {
      const dir = dirOf(input.dir);
      const read = await readQaReport(dir);

      switch (read.kind) {
        case "ok":
          return text(describeChecklist(read.report, dir));
        case "missing":
          return failure(`${read.message} Call explore_app first.`);
        case "invalid":
          return failure(read.message);
      }
    },
  );

  server.registerTool(
    "list_screens",
    {
      title: "List screens",
      description: "List the screens of a finished crawl.",
      inputSchema: DirInput,
      annotations: { readOnlyHint: true },
    },
    async (input) => {
      const dir = dirOf(input.dir);
      const read = await readManifest(dir);

      switch (read.kind) {
        case "ok":
          return text(describeManifest(read.manifest, dir));
        case "missing":
          return failure(`${read.message} Call crawl_site first.`);
        case "invalid":
          return failure(read.message);
      }
    },
  );

  server.registerTool(
    "get_screen",
    {
      title: "Get a screen",
      description: "Return one screen's screenshot and the URLs it stands for.",
      inputSchema: ScreenInput,
      annotations: { readOnlyHint: true },
    },
    async (input) => {
      const dir = dirOf(input.dir);
      const read = await readManifest(dir);

      if (read.kind !== "ok") return failure(read.message);
      const screen = read.manifest.screens.find((candidate) => candidate.id === input.id);

      if (screen === undefined)
        return failure(`No screen ${input.id}. Call list_screens for the ids.`);
      const image = await readFile(join(dir, screen.image));

      const urls = screen.examples.map(
        (example) => `- ${example.url}${example.visited ? "" : " (matched without loading)"}`,
      );

      return {
        content: [
          { type: "text", text: [summary(screen), ...urls].join("\n") },
          { type: "image", data: image.toString("base64"), mimeType: "image/png" },
        ],
      };
    },
  );

  server.registerTool(
    "analyze_code",
    {
      title: "Analyze codebase (deterministic codeflow)",
      description:
        "Deterministically analyze a local codebase (TypeScript, JavaScript, React, Solid, Vue, Svelte, Python, PHP, Rust, YAML, JSON) and return a Mermaid diagram + IR summary at semantic zoom level 0, 1, or 2.",
      inputSchema: AnalyzeCodeInput,
      annotations: { readOnlyHint: true },
    },
    (input) => {
      const resolved = resolve(cwd, input.sourceDir);
      const { ir } = analyzePaths([resolved]);
      const mode = input.mode ?? detectDefaultMode(ir);
      const level: ZoomLevel = input.level ?? 0;
      const emitted = emitMermaid(ir, level, input.focus ?? null, { mode });

      const summaryLines = [
        `${ir.projectName} · mode=${mode} · level=${level} · digest=${ir.digest}`,
        `Languages: ${ir.languages.join(", ") || "none"}`,
        `Stats: ${ir.stats.moduleCount} modules, ${ir.stats.symbolCount} symbols, ${ir.stats.componentCount} components, ${ir.stats.dataDocumentCount} data docs`,
        "",
        "```mermaid",
        emitted.code.trimEnd(),
        "```",
      ];

      return text(summaryLines.join("\n"));
    },
  );

  server.registerTool(
    "get_screen_code",
    {
      title: "Get code linked to a screen or state (Lean 4 verified)",
      description:
        "Return the Lean 4 verified source modules, React/Vue/Svelte component subtree, handler symbols, and scoped Mermaid diagram linked to a discovered UI screen or state.",
      inputSchema: ScreenCodeInput,
      annotations: { readOnlyHint: true },
    },
    async (input) => {
      const dir = dirOf(input.dir);
      const existing = await readCodeGraphBundle(dir);

      const bundle =
        existing.kind === "ok"
          ? existing.bundle
          : input.sourceDir !== undefined
            ? await computeCodeGraphForOutputDir({
                outDir: dir,
                sourceDir: resolve(cwd, input.sourceDir),
              })
            : null;

      if (bundle === null) {
        return failure(
          existing.kind === "invalid"
            ? existing.message
            : `No code-graph.json in ${dir}. Pass sourceDir or run explore_app with sourceDir first.`,
        );
      }

      const link = bundle.linkReport.links.find((item) => item.stateId === input.id);

      if (link === undefined) {
        return failure(
          `No linked screen ${input.id}. Mapped screens: ${bundle.linkReport.mappedStateIds.join(", ") || "none"}.`,
        );
      }

      const mode = link.entryComponents.length > 0 ? "components" : "code";
      const focusId = link.entryComponents[0] ?? link.entryModules[0] ?? null;
      const emitted = emitMermaid(bundle.ir, focusId === null ? 0 : 1, focusId, { mode });

      const lines = [
        `Screen ${link.stateId} (${link.location}) — ${link.title}`,
        describeCodeLinkReport(bundle.linkReport),
        `Entry modules: ${link.entryModules.join(", ") || "none"}`,
        `Reachable modules (${link.reachableModules.length}): ${link.reachableModules.join(", ") || "none"}`,
        `Entry components: ${link.entryComponents.join(", ") || "none"}`,
        `Reachable components (${link.reachableComponents.length}): ${link.reachableComponents.join(", ") || "none"}`,
        `Handler symbols: ${link.handlerSymbols.join(", ") || "none"}`,
        "",
        "```mermaid",
        emitted.code.trimEnd(),
        "```",
      ];

      return text(lines.join("\n"));
    },
  );

  server.registerTool(
    "get_code_impact",
    {
      title: "Compute UI screens impacted by code changes (Lean 4 verified)",
      description:
        "Given changed source file paths, compute the Lean 4 verified reverse-reachable impacted modules and the exact UI screens/states + deterministic replay paths that must be re-tested.",
      inputSchema: CodeImpactInput,
      annotations: { readOnlyHint: true },
    },
    async (input) => {
      const dir = dirOf(input.dir);

      const { impact } = await computeImpactForOutputDir({
        outDir: dir,
        sourceDir: input.sourceDir === undefined ? undefined : resolve(cwd, input.sourceDir),
        changedPaths: input.changedPaths,
        persist: false,
      });

      const lines = [
        `Changed modules: ${impact.changedModules.join(", ") || "none"}`,
        `Transitively impacted modules (${impact.impactedModules.length}): ${impact.impactedModules.join(", ") || "none"}`,
        `Impacted UI states: ${impact.impactedStates.length} (${impact.unaffectedStateCount} unaffected) · digest=${impact.digest}`,
      ];

      for (const state of impact.impactedStates) {
        const path =
          state.replayPath.length === 0
            ? "(start)"
            : state.replayPath.map((a) => `${a.role} "${a.name}"`).join(" -> ");

        lines.push(
          `- [${state.stateId}] ${state.location} (${state.title}) | replay: ${path} | reasons: ${state.reasons.join(", ")}`,
        );
      }

      return text(lines.join("\n"));
    },
  );

  server.registerTool(
    "open_viewer",
    {
      title: "Open the viewer",
      description: "Serve the screenshot gallery for a crawl and return its local URL.",
      inputSchema: DirInput,
    },
    async (input) => {
      const dir = dirOf(input.dir);
      const viewer = viewers.get(dir) ?? (await startViewer({ dir }));
      viewers.set(dir, viewer);

      return text(viewer.url);
    },
  );

  const close = async (): Promise<void> => {
    await Promise.all([...viewers.values()].map((viewer) => viewer.close()));
    viewers.clear();
    await server.close();
  };

  return { server, close };
};

export const serveMcp = async (): Promise<void> => {
  const { server, close } = createMcpServer();
  await server.connect(new StdioServerTransport());
  await new Promise<void>((done) => process.stdin.once("close", done));
  await close();
};
