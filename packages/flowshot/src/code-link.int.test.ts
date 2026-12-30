import { execFile } from "node:child_process";
import { createServer } from "node:http";
import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { promisify } from "node:util";
import { Client } from "@modelcontextprotocol/client";
import { InMemoryTransport } from "@modelcontextprotocol/server";
import { afterEach, describe, expect, test } from "vite-plus/test";
import { z } from "zod";
import {
  codeflowIrToLeanGraph,
  computeImpactForOutputDir,
  linkDiscoveryToSource,
  readCodeGraphBundle,
} from "./code-link.ts";
import { parseCodeGraphBundle } from "./codeflow-browser.ts";
import { exploreSite } from "./index.ts";
import {
  computeImpactWithLeanEngine,
  zoomCodeWithLeanEngine,
  type EngineDiscoveredState,
  type StaticTarget,
} from "./lean-engine.ts";
import { closeServer, listen } from "./listen.ts";
import { createMcpServer } from "./mcp.ts";
import { startViewer } from "./server.ts";

const execFileAsync = promisify(execFile);
const cliEntry = resolve(import.meta.dirname, "../dist/cli.mjs");

const tempDirs: string[] = [];

const makeTempDir = async (prefix: string): Promise<string> => {
  const dir = await mkdtemp(join(tmpdir(), prefix));
  tempDirs.push(dir);

  return dir;
};

afterEach(async () => {
  await Promise.all(tempDirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })));
});

const writeSourceFile = async (root: string, rel: string, content: string): Promise<void> => {
  const full = join(root, rel);
  await mkdir(join(full, ".."), { recursive: true });
  await writeFile(full, content);
};

const createSampleReactRepo = async (): Promise<string> => {
  const dir = await makeTempDir("flowshot-code-repo-");

  await writeSourceFile(
    dir,
    "app/layout.tsx",
    `import { AppShell } from "../components/AppShell";

export default function RootLayout({ children }: { children: unknown }) {
  return <AppShell>{children}</AppShell>;
}
`,
  );

  await writeSourceFile(
    dir,
    "components/AppShell.tsx",
    `export function AppShell({ children }: { children: unknown }) {
  return <div className="shell">{children}</div>;
}
`,
  );

  await writeSourceFile(
    dir,
    "app/page.tsx",
    `import { Hero } from "../components/Hero";
import { formatPrice } from "../lib/pricing";

export default function HomePage() {
  const price = formatPrice(42);
  return <main><Hero label={price} /></main>;
}
`,
  );

  await writeSourceFile(
    dir,
    "components/Hero.tsx",
    `export function Hero({ label }: { label: string }) {
  return <section><h1>{label}</h1></section>;
}
`,
  );

  await writeSourceFile(
    dir,
    "lib/pricing.ts",
    `export function formatPrice(cents: number): string {
  return cents > 0 ? "$" + String(cents) : "Free";
}
`,
  );

  await writeSourceFile(
    dir,
    "app/about/page.tsx",
    `import { SettingsModal } from "../../components/SettingsModal";

export function openSettings() {
  return true;
}

export default function AboutPage() {
  return <main><SettingsModal /></main>;
}
`,
  );

  await writeSourceFile(
    dir,
    "components/SettingsModal.tsx",
    `export function SettingsModal() {
  return <dialog><h2>Settings</h2></dialog>;
}
`,
  );

  await writeSourceFile(
    dir,
    "components/OrphanBanner.tsx",
    `export function OrphanBanner() {
  return <aside>Unused banner</aside>;
}
`,
  );

  await writeSourceFile(dir, "utils.ts", "export const rootUtil = () => 1;\n");
  await writeSourceFile(dir, "pnpm-lock.yaml", "lockfileVersion: '9.0'\n");
  await writeSourceFile(dir, "flowshot-output/manifest.json", '{"version":2}\n');

  return dir;
};

describe("Lean 4 verified Codeflow linking, change-impact, CLI, MCP, and viewer integration", () => {
  test("links discovered screens/states to code modules/components, detects orphans, computes transitive change impact, and projects semantic zoom in Lean 4", async () => {
    const sourceDir = await createSampleReactRepo();

    const targets: StaticTarget[] = [
      { id: "route:/", kind: "route", pattern: "/", sourceFile: "app/page.tsx" },
      { id: "route:/about", kind: "route", pattern: "/about", sourceFile: "app/about/page.tsx" },
    ];

    const discovered: EngineDiscoveredState[] = [
      { id: "s-home", title: "Home", location: "/", depth: 0, replayPath: [] },
      {
        id: "s-about-settings",
        title: "About · Open settings",
        location: "/about",
        depth: 1,
        replayPath: [
          {
            kind: "click",
            role: "button",
            name: "Open settings",
            target: "button:Open settings",
          },
        ],
      },
    ];

    const bundle1 = await linkDiscoveryToSource({ sourceDir, targets, discovered });
    const bundle2 = await linkDiscoveryToSource({ sourceDir, targets, discovered });

    // Strictly deterministic across runs
    expect(bundle1.linkReport).toEqual(bundle2.linkReport);
    expect(bundle1.linkReport.mappedStateIds).toEqual(["s-home", "s-about-settings"]);
    expect(bundle1.linkReport.unmappedStateIds).toEqual([]);

    const homeLink = bundle1.linkReport.links.find((l) => l.stateId === "s-home");
    expect(homeLink?.entryModules).toEqual(["mod:app/page.tsx"]);
    expect(homeLink?.reachableModules).toContain("mod:components/Hero.tsx");
    expect(homeLink?.reachableModules).toContain("mod:lib/pricing.ts");
    expect(homeLink?.reachableComponents).toContain("cmp:components/Hero.tsx#Hero");

    const aboutLink = bundle1.linkReport.links.find((l) => l.stateId === "s-about-settings");
    expect(aboutLink?.entryModules).toEqual(["mod:app/about/page.tsx"]);
    expect(aboutLink?.handlerSymbols).toContain("sym:app/about/page.tsx#openSettings");

    // Unused component detected as orphan
    expect(bundle1.linkReport.orphanComponentIds).toContain(
      "cmp:components/OrphanBanner.tsx#OrphanBanner",
    );

    const leanGraph = codeflowIrToLeanGraph(bundle1.ir);

    // Transitive change impact: editing lib/pricing.ts impacts ONLY s-home, NOT s-about-settings
    const pricingImpact = await computeImpactWithLeanEngine({
      changedPaths: ["lib/pricing.ts"],
      codeGraph: leanGraph,
      links: bundle1.linkReport.links,
    });

    expect(pricingImpact.changedModules).toEqual(["mod:lib/pricing.ts"]);
    expect(pricingImpact.impactedModules).toContain("mod:app/page.tsx");
    expect(pricingImpact.impactedStates.map((s) => s.stateId)).toEqual(["s-home"]);
    expect(pricingImpact.unaffectedStateCount).toBe(1);

    // Editing an orphan component impacts 0 UI states
    const orphanImpact = await computeImpactWithLeanEngine({
      changedPaths: ["components/OrphanBanner.tsx"],
      codeGraph: leanGraph,
      links: bundle1.linkReport.links,
    });

    expect(orphanImpact.impactedStates).toEqual([]);
    expect(orphanImpact.unaffectedStateCount).toBe(2);

    // Editing a shared AppShell imported by app/layout.tsx impacts BOTH wrapped routes via layout inheritance
    const shellImpact = await computeImpactWithLeanEngine({
      changedPaths: ["components/AppShell.tsx"],
      codeGraph: leanGraph,
      links: bundle1.linkReport.links,
    });

    expect(shellImpact.impactedStates.map((s) => s.stateId)).toEqual([
      "s-home",
      "s-about-settings",
    ]);
    expect(shellImpact.unaffectedStateCount).toBe(0);

    // Lockfiles and flowshot-output/ must never be ingested into dataTrees
    expect(bundle1.ir.dataTrees.map((d) => d.path)).not.toContain("pnpm-lock.yaml");
    expect(bundle1.ir.dataTrees.map((d) => d.path)).not.toContain("flowshot-output/manifest.json");

    // Changing nested src/lib/utils.ts must NOT collide with root utils.ts
    const nestedUtilsImpact = await computeImpactWithLeanEngine({
      changedPaths: ["src/lib/utils.ts"],
      codeGraph: leanGraph,
      links: bundle1.linkReport.links,
    });

    expect(nestedUtilsImpact.changedModules).toEqual([]);

    // Lean 4 semantic zoom projections
    const l0 = await zoomCodeWithLeanEngine({ level: 0, codeGraph: leanGraph });
    expect(l0.nodes.length).toBe(leanGraph.modules.length);

    const l1 = await zoomCodeWithLeanEngine({
      level: 1,
      focusId: "mod:app/page.tsx",
      codeGraph: leanGraph,
    });

    expect(l1.nodes.map((n) => n.id)).toContain("sym:app/page.tsx#HomePage");
    expect(l1.nodes.map((n) => n.id)).toContain("sym:lib/pricing.ts#formatPrice");
  });

  test("exploreSite writes code-graph.json, viewer serves /api/code-graph, CLI code/impact work, and MCP tools return linked code & impact", async () => {
    const sourceDir = await createSampleReactRepo();
    const outDir = await makeTempDir("flowshot-code-e2e-");

    const server = createServer((req, res) => {
      const pathname = new URL(req.url ?? "/", "http://local").pathname;
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });

      if (pathname === "/about") {
        res.end(`<!doctype html><html><head><title>About</title></head><body>
          <main><h1>About</h1><a href="/">Home</a></main>
        </body></html>`);

        return;
      }

      res.end(`<!doctype html><html><head><title>Home</title></head><body>
        <main><h1>Home</h1><a href="/about">About</a></main>
      </body></html>`);
    });

    const url = await listen(server, 0, "127.0.0.1");
    const viewer = await startViewer({ dir: outDir });
    const mcp = createMcpServer(outDir);
    const client = new Client({ name: "code-link-test", version: "1.0.0" });
    const [clientTransport, serverTransport] = InMemoryTransport.createLinkedPair();

    try {
      const result = await exploreSite({
        startUrl: url,
        outDir,
        sourceDir,
        maxDepth: 1,
        maxStates: 10,
        maxSteps: 10,
      });

      expect(result.codeGraph).toBeDefined();
      expect(result.codeGraph?.linkReport.mappedStateIds).toHaveLength(2);

      // Disk read matches
      const diskRead = await readCodeGraphBundle(outDir);
      expect(diskRead.kind).toBe("ok");

      // Viewer HTTP endpoint serves /api/code-graph
      const apiRes = await fetch(new URL("/api/code-graph", viewer.url));
      expect(apiRes.status).toBe(200);
      const apiBundle = parseCodeGraphBundle(z.json().parse(await apiRes.json()));
      expect(apiBundle?.linkReport.mappedStateIds).toHaveLength(2);

      // High-level impact helper finds Home screen when lib/pricing.ts changes
      const { impact } = await computeImpactForOutputDir({
        outDir,
        changedPaths: ["lib/pricing.ts"],
      });

      expect(impact.impactedStates.map((s) => s.location)).toEqual(["/"]);
      expect(impact.unaffectedStateCount).toBe(1);

      // CLI `code` and `impact`
      const cliCode = await execFileAsync(process.execPath, [
        cliEntry,
        "code",
        sourceDir,
        "--mode",
        "components",
        "--level",
        "0",
      ]);

      expect(cliCode.stdout).toContain("flowchart LR");
      expect(cliCode.stdout).toContain("HomePage");

      const cliImpact = await execFileAsync(process.execPath, [
        cliEntry,
        "impact",
        outDir,
        "--changed",
        "lib/pricing.ts",
      ]);

      expect(cliImpact.stdout).toContain('"location": "/"');

      // MCP tools: analyze_code, get_screen_code, get_code_impact
      await Promise.all([mcp.server.connect(serverTransport), client.connect(clientTransport)]);

      const analyzeRes = await client.callTool({
        name: "analyze_code",
        arguments: { sourceDir, mode: "components", level: 0 },
      });

      const analyzeText = JSON.stringify(analyzeRes.content);
      expect(analyzeText).toContain("HomePage");

      const homeStateId = result.report.discovered.find((s) => s.location === "/")?.id ?? "";

      const screenCodeRes = await client.callTool({
        name: "get_screen_code",
        arguments: { id: homeStateId, dir: outDir },
      });

      const screenCodeText = JSON.stringify(screenCodeRes.content);
      expect(screenCodeText).toContain("mod:app/page.tsx");
      expect(screenCodeText).toContain("mod:lib/pricing.ts");

      const impactRes = await client.callTool({
        name: "get_code_impact",
        arguments: { changedPaths: ["lib/pricing.ts"], dir: outDir },
      });

      const impactText = JSON.stringify(impactRes.content);
      expect(impactText).toContain(homeStateId);
      expect(impactText).toContain("1 unaffected");
    } finally {
      await client.close();
      await mcp.close();
      await viewer.close();
      await closeServer(server);
    }
  });
});
