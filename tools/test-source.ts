import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { z } from "zod";

// What flowshot says about source code: routes, coverage, links and impact. No browser.
const root = resolve(import.meta.dirname, "..");
const bin = process.env["FLOWSHOT_BIN"] ?? resolve(root, "lean/.lake/build/bin/flowshot");
const tmp = mkdtempSync(join(tmpdir(), "flowshot-source-"));

const Targets = z.array(z.object({ pattern: z.string(), kind: z.string() }));

const Audit = z.object({
  complete: z.boolean(),
  warnings: z.array(z.string()).default([]),
  uncoveredTargets: Targets,
});

const Impact = z.object({
  impactedStates: z.array(z.object({ stateId: z.string(), namesChange: z.boolean().optional() })),
  unaffectedStateCount: z.number(),
  unknownStateCount: z.number().optional(),
  unmatchedPaths: z.array(z.string()).optional(),
});

const McpReply = z.object({
  result: z.object({
    isError: z.boolean(),
    content: z.array(z.object({ type: z.string(), text: z.string().optional() })),
  }),
});

const assert = (cond: boolean, msg: string): void => {
  if (!cond) throw new Error(msg);
};

const write = (dir: string, files: Readonly<Record<string, string>>): string => {
  for (const [path, content] of Object.entries(files)) {
    const file = join(tmp, dir, path);
    mkdirSync(dirname(file), { recursive: true });
    writeFileSync(file, content);
  }

  return join(tmp, dir);
};

const flowshot = (args: readonly string[], input?: string) => {
  const res = spawnSync(bin, [...args], { cwd: root, encoding: "utf8", input, timeout: 30_000 });

  return { code: res.status, out: res.stdout, err: res.stderr };
};

/** The report of a run that found these locations. */
const explored = (
  dir: string,
  locations: readonly string[],
  failedSteps = 0,
  platform = "web",
): string =>
  write(dir, {
    "qa-report.json": JSON.stringify({
      version: 1,
      platform,
      startTarget: "/",
      stats: { failedSteps, budgetExhausted: false },
      discovered: locations.map((location) => ({
        id: location,
        location,
        title: location,
        depth: 0,
        replayPath: [],
      })),
      transitions: [],
      errors: [],
    }),
  });

const callCode = (code: string): string => {
  const request = {
    jsonrpc: "2.0",
    id: 1,
    method: "tools/call",
    params: { name: "code", arguments: { code } },
  };

  const { out } = flowshot(["mcp"], `${JSON.stringify(request)}\n`);
  const { result } = McpReply.parse(JSON.parse(out.trim().split("\n").at(-1) ?? ""));

  return `${result.isError ? "error" : "ok"}: ${result.content.map((c) => c.text ?? "").join("")}`;
};

const site = write("site", {
  "src/pages/index.astro": `---
import Base from "../components/base.astro";
---
<Base><h1>Home</h1></Base>`,
  "src/pages/404.astro": "<h1>Missing</h1>",
  "src/pages/robots.txt.ts": 'export const GET = () => new Response("ok");',
  "src/pages/posts/[slug].astro": `---
import Base from "@/components/base.astro";
const posts: Array<Post> = [];
---
<Base>
  <script>
    import "../../components/menu";
  </script>
</Base>`,
  "src/components/base.astro": '<slot /><script src="./theme.ts"></script>',
  "src/components/menu.ts": "export const open = () => 1;",
  "src/components/theme.ts": "export const theme = () => 1;",
  "src/components/unused.ts": "export const unused = () => 1;",
});

const api = write("api", {
  "server/routes.ts": `export const routes = [
  { method: "GET", path: "/api/notes/:id", run: read },
  { method: "POST", path: "/api/notes", run: create },
];`,
});

const inventory = (source: string, platform: string): string =>
  Targets.parse(JSON.parse(flowshot(["inventory", source, "--platform", platform]).out))
    .map((t) => `${t.kind} ${t.pattern}`)
    .sort()
    .join(", ");

const audit = (run: string, source: string) => {
  const { code, out } = flowshot(["audit", run, "--source", source]);

  return { code, ...Audit.parse(JSON.parse(out)) };
};

const impact = (run: string, source: string, ...changed: string[]) => {
  const flags = changed.flatMap((path) => ["--changed", path]);

  return Impact.parse(JSON.parse(flowshot(["impact", run, "--source", source, ...flags]).out));
};

const states = (report: z.infer<typeof Impact>): string =>
  report.impactedStates.map((s) => s.stateId).join();

const cases: readonly (readonly [string, () => void])[] = [
  [
    "knows Astro error pages and endpoints, and routes written as objects",
    () => {
      const pages = inventory(site, "web");
      assert(pages === "error_page /404, route /, route /posts/:id", pages);
      assert(inventory(site, "http") === "endpoint GET /robots.txt", inventory(site, "http"));
      const routes = inventory(api, "http");
      assert(routes === "endpoint GET /api/notes/:id, endpoint POST /api/notes", routes);
    },
  ],
  [
    "counts a route with a parameter as covered by an address that fills it",
    () => {
      const web = audit(explored("run-web", ["/", "/posts/hello"]), site);
      assert(web.complete && web.code === 0, JSON.stringify(web));
      const http = audit(explored("run-http", ["GET /api/notes/7"], 0, "http"), api);
      const missing = http.uncoveredTargets.map((t) => t.pattern).join();
      assert(missing === "POST /api/notes" && http.code === 1, JSON.stringify(http));
    },
  ],
  [
    "does not call a run complete when steps failed or no route was recognised",
    () => {
      const failed = audit(explored("run-failed", ["/", "/posts/hello"], 2), site);
      assert(!failed.complete && failed.code === 1, JSON.stringify(failed));
      assert(failed.warnings.join().includes("2 step(s)"), JSON.stringify(failed));
      const empty = audit(explored("run-empty", ["/"]), write("empty", { "a.ts": "export {};" }));
      assert(!empty.complete && empty.warnings.length > 0, JSON.stringify(empty));
    },
  ],
  [
    "follows imports in Astro frontmatter and scripts to the screens they change",
    () => {
      const run = explored("run-astro", ["/", "/posts/hello"]);
      assert(states(impact(run, site, "src/components/base.astro")) === "/,/posts/hello", "base");
      assert(states(impact(run, site, "src/components/theme.ts")) === "/,/posts/hello", "theme");
      assert(states(impact(run, site, "src/components/menu.ts")) === "/posts/hello", "menu");
      const unused = impact(run, site, "src/components/unused.ts");
      assert(unused.unaffectedStateCount === 2, JSON.stringify(unused));
    },
  ],
  [
    "says unknown, not unaffected, when it cannot tell",
    () => {
      const run = explored("run-unknown", ["/", "/elsewhere"]);
      const linked = impact(run, site, "src/components/base.astro");
      assert(linked.unknownStateCount === 1, JSON.stringify(linked));
      assert(linked.unaffectedStateCount === 0, JSON.stringify(linked));
      const typo = impact(run, site, "src/nope.ts");
      assert(typo.unmatchedPaths?.join() === "src/nope.ts", JSON.stringify(typo));
      assert(typo.unaffectedStateCount === 0, JSON.stringify(typo));
    },
  ],
  [
    "names the address of an HTTP service that does not answer",
    () => {
      const out = join(tmp, "http");
      const closed = flowshot(["explore", "http://127.0.0.1:9", "--platform", "http", "-o", out]);
      assert(closed.code !== 0 && closed.err.includes("http://127.0.0.1:9"), closed.err);
    },
  ],
  [
    "rejects tool input it would otherwise ignore",
    () => {
      const unknown = callCode(
        `async () => codemode.list_screens({ outputDir: ${JSON.stringify(tmp)}, colour: "red" })`,
      );

      assert(unknown.startsWith("error") && unknown.includes("`colour`"), unknown);

      const step = callCode(
        'async () => codemode.record_flow({ target: "http://127.0.0.1:9", steps: [{ kind: "click" }] })',
      );

      assert(step.startsWith("error") && step.includes("click"), step);
    },
  ],
  [
    "rejects a persona key it does not know",
    () => {
      const personas = [{ id: "member", loginTarget: "/login" }];
      const dir = write("persona", { "personas.json": JSON.stringify(personas) });
      const args = ["personas", "http://127.0.0.1:9", "--file", join(dir, "personas.json")];
      const { code, err } = flowshot([...args, "-o", join(tmp, "persona-out")]);
      assert(code !== 0 && err.includes("`loginTarget`"), err);
    },
  ],
  [
    "checks the QA checklist against the source it is given",
    () => {
      const run = JSON.stringify(explored("run-qa", ["/"]));
      const list = (args: string) => callCode(`async () => codemode.get_qa_checklist(${args})`);
      const given = list(`{ outputDir: ${run}, sourceDir: ${JSON.stringify(site)} }`);
      assert(given.startsWith("ok") && given.includes("/posts/:id"), given);
      const none = list(`{ outputDir: ${run} }`);
      assert(none.includes("pass sourceDir"), none);
    },
  ],
];

let failed = 0;

try {
  for (const [name, check] of cases) {
    try {
      check();
      process.stdout.write(`ok   ${name}\n`);
    } catch (error) {
      failed += 1;
      process.stdout.write(`FAIL ${name}\n${String(error)}\n`);
    }
  }
} finally {
  rmSync(tmp, { recursive: true, force: true });
}

process.exitCode = failed === 0 ? 0 : 1;
