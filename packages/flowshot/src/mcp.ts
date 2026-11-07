import { readFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { type CallToolResult, McpServer } from "@modelcontextprotocol/server";
import { StdioServerTransport } from "@modelcontextprotocol/server/stdio";
import { z } from "zod";
import type { BrowserSource } from "./browser.ts";
import { crawlSite } from "./index.ts";
import { readManifest } from "./manifest-file.ts";
import type { Manifest, Screen } from "./manifest.ts";
import { startViewer, type Viewer } from "./server.ts";

const defaultOut = "flowshot-output";

const CrawlInput = z.object({
  url: z.url({ protocol: /^https?$/ }).describe("Start URL; links on the same origin are followed"),
  outDir: z
    .string()
    .optional()
    .describe(
      `Output directory, relative to the server's working directory (default ${defaultOut})`,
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

const DirInput = z.object({
  dir: z.string().optional().describe(`Crawl output directory (default ${defaultOut})`),
});

const ScreenInput = DirInput.extend({
  id: z.string().describe("Screen id from list_screens"),
});

const text = (body: string): CallToolResult => ({ content: [{ type: "text", text: body }] });

const failure = (body: string): CallToolResult => ({
  content: [{ type: "text", text: body }],
  isError: true,
});

const summary = (screen: Screen): string => {
  const unvisited = screen.examples.filter((example) => !example.visited).length;

  const kind =
    screen.kind === "state"
      ? `state of ${screen.parentId} via ${screen.trigger.role} "${screen.trigger.name}"`
      : "page";

  return `- ${screen.id} ${screen.urlPattern} "${screen.title}" (${kind}; ${screen.examples.length} URLs, ${unvisited} matched without loading)`;
};

const describeManifest = (manifest: Manifest, dir: string): string =>
  [
    `${manifest.screens.length} screens in ${dir}, from ${manifest.stats.pagesVisited} pages loaded and ${manifest.stats.urlsMatchedWithoutVisit} URLs matched without loading.`,
    ...manifest.screens.map(summary),
    ...(manifest.errors.length === 0
      ? []
      : ["Errors:", ...manifest.errors.map((error) => `- ${error.url}: ${error.message}`)]),
  ].join("\n");

const sourceOf = (input: z.infer<typeof CrawlInput>): BrowserSource => {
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
  const server = new McpServer({ name: "flowshot", version: "0.1.0" });
  const viewers = new Map<string, Viewer>();
  const dirOf = (dir: string | undefined): string => resolve(cwd, dir ?? defaultOut);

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
          return failure(`No crawl at ${read.path}. Call crawl_site first.`);
        case "invalid":
          return failure(`${read.path} is not a flowshot manifest: ${read.message}`);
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

      if (read.kind !== "ok") return failure(`No readable crawl at ${dir}. Call crawl_site first.`);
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
