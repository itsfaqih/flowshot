#!/usr/bin/env node
import { resolve } from "node:path";
import { parseArgs } from "node:util";
import { z } from "zod";
import type { BrowserSource } from "./browser.ts";
import { crawlDefaults, type CrawlEvent } from "./crawl.ts";
import { crawlSite } from "./index.ts";
import { serveMcp } from "./mcp.ts";
import { startViewer } from "./server.ts";

const usage = `flowshot: screenshot every distinct screen of a site once per template

Usage:
  flowshot crawl <url> [options]   Crawl a site and write screenshots plus manifest.json
  flowshot view [dir] [options]    Serve the viewer for a crawl output directory
  flowshot mcp                     Run the MCP server on stdio

Crawl options:
  -o, --out <dir>             Output directory (default: flowshot-output)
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

View options:
  -p, --port <n>              Port (default: a free port)
      --host <host>           Host to bind (default: 127.0.0.1)

  -h, --help                  Show this help
  -v, --version               Show the version
`;

const PositiveInt = z.coerce.number().int().positive();

const CrawlArgs = z.object({
  url: z.url({ protocol: /^https?$/ }),
  out: z.string().default("flowshot-output"),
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

const ViewArgs = z.object({
  dir: z.string().default("flowshot-output"),
  port: z.coerce.number().int().min(0).max(65_535).optional(),
  host: z.string().optional(),
});

type CrawlArgs = z.infer<typeof CrawlArgs>;

const sourceOf = (args: CrawlArgs): BrowserSource => {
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
      return `state  ${event.trigger.role} "${event.trigger.name}"`;
    case "error":
      return `error  ${event.url}: ${event.message}`;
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

const main = async (argv: readonly string[]): Promise<void> => {
  const { values, positionals } = parseArgs({
    args: [...argv],
    allowPositionals: true,
    strict: true,
    options: {
      out: { type: "string", short: "o" },
      "max-pages": { type: "string" },
      "max-depth": { type: "string" },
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
      port: { type: "string", short: "p" },
      host: { type: "string" },
      help: { type: "boolean", short: "h" },
      version: { type: "boolean", short: "v" },
    },
  });

  const [command, target] = positionals;

  if (values.help === true || command === undefined) {
    process.stdout.write(usage);

    return;
  }

  if (values.version === true) {
    process.stdout.write("0.1.0\n");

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

      const { stats } = manifest;
      process.stdout.write(
        `\n${manifest.screens.length} screens from ${stats.pagesVisited} pages loaded, ${stats.urlsMatchedWithoutVisit} URLs matched without loading, ${manifest.errors.length} errors.\nWrote ${outDir}\n`,
      );

      if (args.view) await view(outDir, undefined, undefined);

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
