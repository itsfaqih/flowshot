#!/usr/bin/env node
import { writeFile } from "node:fs/promises";
import { resolve } from "node:path";
import { parseArgs } from "node:util";
import { z } from "zod";
import pkg from "../package.json" with { type: "json" };
import type { BrowserSource } from "./browser.ts";
import {
  analyzePaths,
  computeImpactForOutputDir,
  describeCodeLinkReport,
  detectDefaultMode,
  emitMermaid,
  linkOutputDirToSource,
  type ZoomLevel,
} from "./code-link.ts";
import { crawlDefaults, type CrawlEvent } from "./crawl.ts";
import {
  PlatformKind,
  createExternalCliDriver,
  createPlaywrightElectronDriver,
  createRuneDesktopDriver,
} from "./driver.ts";
import { describeQaReport, exploreApp, readQaReport, type ExploreEvent } from "./explore.ts";
import { crawlSite, exploreSite } from "./index.ts";
import { extractStaticInventory, readSeedConfig } from "./inventory.ts";
import { auditWithLeanEngine } from "./lean-engine.ts";
import { defaultOutDir, describeCrawl, formatTrigger } from "./manifest.ts";
import { serveMcp } from "./mcp.ts";
import { startViewer } from "./server.ts";

const usage = `flowshot: deterministic UI flow & state-graph crawler backed by a Lean 4 verified engine

Usage:
  flowshot crawl <url> [options]       Crawl a site once per template and write manifest.json
  flowshot explore <target> [options]  Run Lean 4 verified deterministic state-graph exploration (web/electron/mobile/desktop)
  flowshot audit [dir] [options]       Audit a crawl's qa-report.json against a local repo's static routes/screens
  flowshot code <dir> [options]        Analyze codebase (TS/JS/React/Vue/Svelte/Python/PHP/Rust/YAML/JSON) and emit Mermaid or IR
  flowshot link [dir] [options]        Link a crawl's discovered screens/states to source code via the Lean 4 engine
  flowshot impact [dir] [options]      Compute Lean 4 verified UI screens/states & replay paths impacted by changed files
  flowshot view [dir] [options]        Serve the viewer for a crawl output directory
  flowshot mcp                         Run the MCP server on stdio

Crawl options:
  -o, --out <dir>             Output directory (default: ${defaultOutDir})
      --max-pages <n>         Pages to load at most (default: ${crawlDefaults.maxPages})
      --max-depth <n>         Link hops from the start URL (default: ${crawlDefaults.maxDepth})
      --samples <n>           Pages to load per URL pattern before matching the rest unvisited (default: ${crawlDefaults.samplesPerPattern})
      --no-states             Skip dialogs, menus, tabs and disclosures
      --viewport-only         Capture the viewport instead of the full page
      --storage-state <file>  Playwright storage state to start signed in
      --headed                Show the browser window
      --channel <name>        Browser channel, such as chrome or msedge
      --cdp <url>             Attach to a running browser over CDP instead of launching one
      --agent-browser         Attach to the browser of an agent-browser session, keeping its login
      --session <name>        agent-browser session to attach to (default: its default session)
      --view                  Open the viewer when the crawl finishes

Explore options (Lean 4 verified state-graph engine):
      --platform <kind>       web | electron | mobile | desktop (default: web)
      --max-states <n>        Maximum unique states to discover (default: 200)
      --max-depth <n>         Maximum BFS transition depth (default: 5)
      --max-steps <n>         Maximum actions executed (default: 1000)
      --source <dir>          Local app source directory to extract static routes/screens for coverage diff
      --seed <file>           Declarative JSON seed/fixture file (form values, extra URLs, custom targets)
      --driver-cmd <cmd>      External driver binary for mobile (agent-device/Appium) or desktop (macOS AX)
      --driver-arg <arg>      Argument passed to --driver-cmd (repeatable)
      --electron-bin <path>   Electron binary path (for --platform electron)
      --rune-bin <path>       Anomaly Rune desktop binary path (for --platform desktop)
      --scene <name>          Rune demo scene to start from (for --rune-bin)
      --theme <dark|light>    Rune theme (default: dark)
      --size <WxH>            Rune viewport size (default: 1280x800)
      --realtime              Run Rune binary in --realtime live sidecar mode
      --engine-bin <path>     Override path to Lean 4 flowshot-engine binary

Audit options:
      --source <dir>          Local app source directory to extract static routes/screens (required)
      --engine-bin <path>     Override path to Lean 4 flowshot-engine binary

Code / Link / Impact options:
      --mode <kind>           code | components | data (auto-detected if omitted)
      --level <0|1|2>         Semantic zoom level: 0 (Architecture/Tree), 1 (Call Graph/Subtree), 2 (CFG/Render)
      --focus <id>            Module path, symbol name, or component name to focus at level 1/2
      --format <kind>         mermaid | ir (default: mermaid)
      --changed <path>        Changed source file path for \`impact\` (repeatable)
  -o, --out <file>            Write output to a file instead of stdout

View options:
  -p, --port <n>              Port (default: a free port)
      --host <host>           Host to bind (default: 127.0.0.1)

  -h, --help                  Show this help
  -v, --version               Show the version
`;

const PositiveInt = z.coerce.number().int().positive();

const CrawlArgs = z.object({
  url: z.url({ protocol: /^https?$/ }),
  out: z.string().default(defaultOutDir),
  "max-pages": PositiveInt.optional(),
  "max-depth": z.coerce.number().int().nonnegative().optional(),
  samples: PositiveInt.optional(),
  "no-states": z.boolean().default(false),
  "viewport-only": z.boolean().default(false),
  "storage-state": z.string().optional(),
  headed: z.boolean().default(false),
  channel: z.string().optional(),
  cdp: z.string().optional(),
  "agent-browser": z.boolean().default(false),
  session: z.string().optional(),
  view: z.boolean().default(false),
});

const ExploreArgs = z.object({
  target: z.string().min(1),
  platform: PlatformKind.default("web"),
  out: z.string().default(defaultOutDir),
  "max-states": PositiveInt.optional(),
  "max-depth": z.coerce.number().int().nonnegative().optional(),
  "max-steps": PositiveInt.optional(),
  source: z.string().optional(),
  seed: z.string().optional(),
  "driver-cmd": z.string().optional(),
  "driver-arg": z.array(z.string()).default([]),
  "electron-bin": z.string().optional(),
  "rune-bin": z.string().optional(),
  scene: z.string().optional(),
  theme: z.enum(["dark", "light"]).optional(),
  size: z.string().optional(),
  realtime: z.boolean().default(false),
  "engine-bin": z.string().optional(),
  "viewport-only": z.boolean().default(false),
  "storage-state": z.string().optional(),
  headed: z.boolean().default(false),
  channel: z.string().optional(),
  cdp: z.string().optional(),
  "agent-browser": z.boolean().default(false),
  session: z.string().optional(),
  view: z.boolean().default(false),
});

const AuditArgs = z.object({
  dir: z.string().default(defaultOutDir),
  source: z.string().min(1),
  "engine-bin": z.string().optional(),
});

const CodeArgs = z.object({
  dir: z.string().min(1),
  mode: z.enum(["code", "components", "data"]).optional(),
  level: z.coerce
    .number()
    .int()
    .refine((n): n is ZoomLevel => n === 0 || n === 1 || n === 2, {
      message: "level must be 0, 1, or 2",
    })
    .default(0),
  focus: z.string().optional(),
  format: z.enum(["mermaid", "ir"]).default("mermaid"),
  out: z.string().optional(),
});

const LinkArgs = z.object({
  dir: z.string().default(defaultOutDir),
  source: z.string().min(1),
  "engine-bin": z.string().optional(),
});

const ImpactArgs = z.object({
  dir: z.string().default(defaultOutDir),
  source: z.string().optional(),
  changed: z.array(z.string().min(1)).min(1),
  "engine-bin": z.string().optional(),
});

const ViewArgs = z.object({
  dir: z.string().default(defaultOutDir),
  port: z.coerce.number().int().min(0).max(65_535).optional(),
  host: z.string().optional(),
});

type BrowserFlags = {
  readonly cdp?: string | undefined;
  readonly "agent-browser": boolean;
  readonly session?: string | undefined;
  readonly headed: boolean;
  readonly channel?: string | undefined;
  readonly "storage-state"?: string | undefined;
};

const sourceOf = (args: BrowserFlags): BrowserSource => {
  if (args.cdp !== undefined) return { kind: "cdp", endpoint: args.cdp };

  if (args["agent-browser"]) return { kind: "agent-browser", session: args.session };

  return {
    kind: "launch",
    headless: !args.headed,
    channel: args.channel,
    storageState: args["storage-state"] === undefined ? undefined : resolve(args["storage-state"]),
  };
};

const describe = (event: CrawlEvent): string => {
  switch (event.kind) {
    case "visited":
      return `${event.isNew ? "new   " : "same  "} ${event.url}`;
    case "matched":
      return `match  ${event.url}`;
    case "state":
      return `state  ${formatTrigger(event.trigger)}`;
    case "error":
      return `error  ${event.url}: ${event.message}`;
  }
};

const describeExplore = (event: ExploreEvent): string => {
  switch (event.kind) {
    case "discovered":
      return `state[d=${event.depth}] ${event.stateId} ${event.location} "${event.title}"`;
    case "transition":
      return `edge   ${event.fromState} --[${event.action.role} "${event.action.name}"]--> ${event.toState}`;
    case "error":
      return `error  ${event.fromState} (${event.action.role} "${event.action.name}"): ${event.message}`;
  }
};

const waitForSignal = (): Promise<void> =>
  new Promise((done) => {
    process.once("SIGINT", done);
    process.once("SIGTERM", done);
  });

const view = async (
  dir: string,
  port: number | undefined,
  host: string | undefined,
): Promise<void> => {
  const viewer = await startViewer({ dir: resolve(dir), port, host });
  process.stdout.write(`Viewer: ${viewer.url}\nPress Ctrl+C to stop.\n`);
  await waitForSignal();
  await viewer.close();
};

const fail = (text: string): never => {
  process.stderr.write(`${text}\n\nRun \`flowshot --help\` for usage.\n`);
  process.exit(2);
};

const runExplore = async (args: z.infer<typeof ExploreArgs>): Promise<void> => {
  const outDir = resolve(args.out);
  const seed = args.seed === undefined ? undefined : await readSeedConfig(resolve(args.seed));
  const sourceDir = args.source === undefined ? undefined : resolve(args.source);

  const onEvent = (event: ExploreEvent): void => {
    process.stdout.write(`${describeExplore(event)}\n`);
  };

  let result;

  if (args["rune-bin"] !== undefined) {
    const driver = await createRuneDesktopDriver({
      binary: resolve(args["rune-bin"]),
      scene: args.scene ?? (args.target === args["rune-bin"] ? undefined : args.target),
      theme: args.theme,
      size: args.size,
      realtime: args.realtime,
    });

    try {
      result = await exploreApp(driver, {
        outDir,
        maxStates: args["max-states"],
        maxDepth: args["max-depth"],
        maxSteps: args["max-steps"],
        sourceDir,
        seed,
        engineBinary: args["engine-bin"],
        onEvent,
      });
    } finally {
      await driver.close();
    }
  } else if (args["driver-cmd"] !== undefined) {
    const driver = createExternalCliDriver({
      platform: args.platform,
      startTarget: args.target,
      command: args["driver-cmd"],
      args: args["driver-arg"],
    });

    try {
      result = await exploreApp(driver, {
        outDir,
        maxStates: args["max-states"],
        maxDepth: args["max-depth"],
        maxSteps: args["max-steps"],
        sourceDir,
        seed,
        engineBinary: args["engine-bin"],
        onEvent,
      });
    } finally {
      await driver.close();
    }
  } else if (args.platform === "electron") {
    const driver = await createPlaywrightElectronDriver({
      executablePath: args["electron-bin"],
      args: [resolve(args.target)],
      fullPage: !args["viewport-only"],
      seed,
    });

    try {
      result = await exploreApp(driver, {
        outDir,
        maxStates: args["max-states"],
        maxDepth: args["max-depth"],
        maxSteps: args["max-steps"],
        sourceDir,
        seed,
        engineBinary: args["engine-bin"],
        onEvent,
      });
    } finally {
      await driver.close();
    }
  } else if (args.platform === "web") {
    const urlCheck = z.url({ protocol: /^https?$/ }).safeParse(args.target);

    if (!urlCheck.success) return fail(`Web target must be an http(s) URL: ${args.target}`);

    result = await exploreSite(
      {
        startUrl: urlCheck.data,
        outDir,
        fullPage: !args["viewport-only"],
        maxStates: args["max-states"],
        maxDepth: args["max-depth"],
        maxSteps: args["max-steps"],
        sourceDir,
        seed,
        engineBinary: args["engine-bin"],
        onEvent,
      },
      sourceOf(args),
    );
  } else {
    return fail(
      `Platform "${args.platform}" requires --driver-cmd <binary> (e.g. an agent-device, Appium, or macOS AX bridge).`,
    );
  }

  process.stdout.write(`\n${describeQaReport(result.report)}\nWrote ${outDir}\n`);

  if (result.codeGraph !== undefined) {
    process.stdout.write(`${describeCodeLinkReport(result.codeGraph.linkReport)}\n`);
  }

  if (result.report.coverage.uncoveredTargets.length > 0) {
    process.stdout.write("Uncovered static targets:\n");

    for (const target of result.report.coverage.uncoveredTargets) {
      process.stdout.write(`- ${target.pattern} (${target.sourceFile})\n`);
    }
  }

  if (args.view) await view(outDir, undefined, undefined);
};

const main = async (argv: readonly string[]): Promise<void> => {
  const { values, positionals } = parseArgs({
    args: [...argv],
    allowPositionals: true,
    strict: true,
    options: {
      out: { type: "string", short: "o" },
      "max-pages": { type: "string" },
      "max-states": { type: "string" },
      "max-depth": { type: "string" },
      "max-steps": { type: "string" },
      samples: { type: "string" },
      "no-states": { type: "boolean" },
      "viewport-only": { type: "boolean" },
      "storage-state": { type: "string" },
      headed: { type: "boolean" },
      channel: { type: "string" },
      cdp: { type: "string" },
      "agent-browser": { type: "boolean" },
      session: { type: "string" },
      view: { type: "boolean" },
      platform: { type: "string" },
      source: { type: "string" },
      seed: { type: "string" },
      "driver-cmd": { type: "string" },
      "driver-arg": { type: "string", multiple: true },
      "electron-bin": { type: "string" },
      "rune-bin": { type: "string" },
      scene: { type: "string" },
      theme: { type: "string" },
      size: { type: "string" },
      realtime: { type: "boolean" },
      "engine-bin": { type: "string" },
      mode: { type: "string" },
      level: { type: "string" },
      focus: { type: "string" },
      format: { type: "string" },
      changed: { type: "string", multiple: true },
      port: { type: "string", short: "p" },
      host: { type: "string" },
      help: { type: "boolean", short: "h" },
      version: { type: "boolean", short: "v" },
    },
  });

  const [command, target] = positionals;

  if (values.version === true) {
    process.stdout.write(`${pkg.version}\n`);

    return;
  }

  if (values.help === true || command === undefined) {
    process.stdout.write(usage);

    return;
  }

  switch (command) {
    case "crawl": {
      const parsed = CrawlArgs.safeParse({ ...values, url: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));
      const args = parsed.data;
      const outDir = resolve(args.out);

      const manifest = await crawlSite(
        {
          startUrl: args.url,
          outDir,
          states: !args["no-states"],
          fullPage: !args["viewport-only"],
          maxPages: args["max-pages"],
          maxDepth: args["max-depth"],
          samplesPerPattern: args.samples,
          onEvent: (event) => process.stdout.write(`${describe(event)}\n`),
        },
        sourceOf(args),
      );

      process.stdout.write(`\n${describeCrawl(manifest)}\nWrote ${outDir}\n`);

      if (args.view) await view(outDir, undefined, undefined);

      return;
    }

    case "explore": {
      const parsed = ExploreArgs.safeParse({ ...values, target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));

      return runExplore(parsed.data);
    }

    case "audit": {
      const parsed = AuditArgs.safeParse({ ...values, dir: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));
      const dir = resolve(parsed.data.dir);
      const read = await readQaReport(dir);

      if (read.kind !== "ok") return fail(read.message);
      const targets = await extractStaticInventory(resolve(parsed.data.source));

      const coverage = await auditWithLeanEngine(
        {
          targets,
          discovered: read.report.discovered,
          transitions: read.report.transitions,
          budgetExhausted: read.report.stats.budgetExhausted,
        },
        parsed.data["engine-bin"],
      );

      process.stdout.write(`${JSON.stringify(coverage, null, 2)}\n`);

      return;
    }

    case "code": {
      const parsed = CodeArgs.safeParse({ ...values, dir: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));
      const args = parsed.data;
      const { ir } = analyzePaths([resolve(args.dir)]);
      const mode = args.mode ?? detectDefaultMode(ir);

      const output =
        args.format === "ir"
          ? `${JSON.stringify(ir, null, 2)}\n`
          : emitMermaid(ir, args.level, args.focus ?? null, { mode }).code;

      if (args.out !== undefined) {
        await writeFile(resolve(args.out), output);
        process.stdout.write(`Wrote ${resolve(args.out)}\n`);
      } else {
        process.stdout.write(output);
      }

      return;
    }

    case "link": {
      const parsed = LinkArgs.safeParse({ ...values, dir: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));

      const bundle = await linkOutputDirToSource({
        outDir: parsed.data.dir,
        sourceDir: parsed.data.source,
        engineBinary: parsed.data["engine-bin"],
      });

      process.stdout.write(`${describeCodeLinkReport(bundle.linkReport)}\n`);

      if (bundle.linkReport.orphanComponentIds.length > 0) {
        process.stdout.write("Orphan components (not linked to any crawled screen):\n");

        for (const cid of bundle.linkReport.orphanComponentIds) {
          process.stdout.write(`- ${cid}\n`);
        }
      }

      return;
    }

    case "impact": {
      const parsed = ImpactArgs.safeParse({ ...values, dir: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));

      const { impact } = await computeImpactForOutputDir({
        outDir: parsed.data.dir,
        sourceDir: parsed.data.source,
        changedPaths: parsed.data.changed,
        engineBinary: parsed.data["engine-bin"],
      });

      process.stdout.write(`${JSON.stringify(impact, null, 2)}\n`);

      return;
    }

    case "view": {
      const parsed = ViewArgs.safeParse({ ...values, dir: target });

      if (!parsed.success) return fail(z.prettifyError(parsed.error));

      return view(parsed.data.dir, parsed.data.port, parsed.data.host);
    }

    case "mcp":
      return serveMcp();
    default:
      return fail(`Unknown command: ${command}`);
  }
};

main(process.argv.slice(2)).catch((error: Error) => {
  process.stderr.write(`flowshot: ${error.message}\n`);
  process.exit(1);
});
