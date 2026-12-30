import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type Break = {
  readonly name: string;
  readonly file: string;
  readonly find: string;
  readonly replace: string;
  readonly project: "unit" | "integration" | "e2e";
  readonly testFile: string;
  readonly testName: string;
};

const breaks: readonly Break[] = [
  {
    name: "id-pattern URLs are never skipped",
    file: "packages/flowshot/src/crawl.ts",
    find: "family.visits >= settings.samplesPerPattern",
    replace: "family.visits >= Number.POSITIVE_INFINITY",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "records every product URL",
  },
  {
    name: "learned params skip after two values",
    file: "packages/flowshot/src/crawl.ts",
    find: "values.size >= 3",
    replace: "values.size >= 2",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "learns a slug parameter",
  },
  {
    name: "logout links are followed",
    file: "packages/flowshot/src/crawl.ts",
    find: "settings.exclude.test(url.pathname)",
    replace: "settings.exclude.test('')",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "never follows the logout link",
  },
  {
    name: "destructive triggers are clicked",
    file: "packages/flowshot/src/crawl.ts",
    find: "!destructiveName.test(trigger.name)",
    replace: "!destructiveName.test('')",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "captures dialogs and unselected tabs",
  },
  {
    name: "pages forget the link that reached them",
    file: "packages/flowshot/src/crawl.ts",
    find: "reachedFrom: record.reachedFrom,",
    replace: "reachedFrom: null,",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "records the link that first led to each page",
  },
  {
    name: "states are listed after every page",
    file: "packages/flowshot/src/crawl.ts",
    find: "const screens = records.map(",
    replace:
      "const screens = records.toSorted((a, b) => Number(a.kind === 'state') - Number(b.kind === 'state')).map(",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "lists screens in crawl order",
  },
  {
    name: "a state points at itself instead of its page",
    file: "packages/flowshot/src/crawl.ts",
    find: "reachedFrom: { screenId: record.parent.id,",
    replace: "reachedFrom: { screenId: record.id,",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "records the control that opened each state",
  },
  {
    name: "the start page claims a link led to it",
    file: "packages/flowshot/src/crawl.ts",
    find: "const queue: QueueItem[] = [{ url: start, depth: 0, from: null }];",
    replace:
      'const queue: QueueItem[] = [{ url: start, depth: 0, from: { screenId: "", trigger: { role: "link", name: "" } } }];',
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "starts the flow at the start page",
  },
  {
    name: "every screen starts its own flow",
    file: "packages/flowshot/src/flow.ts",
    find: "(siblings ?? roots).push(",
    replace: "roots.push(",
    project: "unit",
    testFile: "packages/flowshot/src/flow.test.ts",
    testName: "nests each screen under the screen it was reached from",
  },
  {
    name: "ancestors kept for context count as matches",
    file: "packages/flowshot/src/flow.ts",
    find: "[{ screen: node.screen, matched, children }]",
    replace: "[{ screen: node.screen, matched: true, children }]",
    project: "unit",
    testFile: "packages/flowshot/src/flow.test.ts",
    testName: "marking the ancestors as context",
  },
  {
    name: "flow order puts children before their parent",
    file: "packages/flowshot/src/flow.ts",
    find: "[node, ...flowOrder(node.children)]",
    replace: "[...flowOrder(node.children), node]",
    project: "unit",
    testFile: "packages/flowshot/src/flow.test.ts",
    testName: "lists each screen before its children",
  },
  {
    name: "a nested screen loses the screen it was reached from",
    file: "packages/flowshot/src/flow.ts",
    find: "findUnder(node.children, screenId, node)",
    replace: "findUnder(node.children, screenId, parent)",
    project: "unit",
    testFile: "packages/flowshot/src/flow.test.ts",
    testName: "finds a nested screen",
  },
  {
    name: "text nodes count as structure",
    file: "packages/flowshot/src/fingerprint.ts",
    find: 'const dataOnlyRoles = new Set(["text", "img"]);',
    replace: "const dataOnlyRoles = new Set<string>();",
    project: "unit",
    testFile: "packages/flowshot/src/fingerprint.test.ts",
    testName: "ignores text and image nodes",
  },
  {
    name: "screenshot paths may escape the screens folder",
    file: "packages/flowshot/src/server.ts",
    find: "target === base || target.startsWith(base + sep) ? target : null",
    replace: "target",
    project: "integration",
    testFile: "packages/flowshot/src/server.int.test.ts",
    testName: "refuses",
  },
  {
    name: "an old manifest gets the schema dump",
    file: "packages/flowshot/src/manifest-file.ts",
    find: "versioned.data.version !== manifestVersion",
    replace: "false",
    project: "integration",
    testFile: "packages/flowshot/src/server.int.test.ts",
    testName: "another flowshot version wrote the manifest",
  },
  {
    name: "get_screen omits the image",
    file: "packages/flowshot/src/mcp.ts",
    find: '{ type: "image", data: image.toString("base64"), mimeType: "image/png" },',
    replace: "",
    project: "integration",
    testFile: "packages/flowshot/src/mcp.int.test.ts",
    testName: "crawls, lists, returns a screenshot",
  },
  {
    name: "the crawl drives the session's open tab",
    file: "packages/flowshot/src/crawl.ts",
    find: "const page = await context.newPage();",
    replace: "const page = context.pages()[0] ?? (await context.newPage());",
    project: "integration",
    testFile: "packages/flowshot/src/browser.int.test.ts",
    testName: "leaves the session running",
  },
  {
    name: "detaching shuts the agent-browser browser down",
    file: "packages/flowshot/src/browser.ts",
    find: "return { context, close: () => browser.close() };",
    replace:
      'return { context, close: async () => { await (await browser.newBrowserCDPSession()).send("Browser.close").catch(() => undefined); } };',
    project: "integration",
    testFile: "packages/flowshot/src/browser.int.test.ts",
    testName: "leaves the session running",
  },
  {
    name: "--version alone prints usage",
    file: "packages/flowshot/src/cli.ts",
    find: "if (values.version === true) {",
    replace: "if (values.version === true && command !== undefined) {",
    project: "integration",
    testFile: "packages/flowshot/src/cli.int.test.ts",
    testName: "prints the package version",
  },
  {
    name: "the search box ignores the query",
    file: "apps/viewer/src/lib/manifest.ts",
    find: 'matchesQuery(screen, search.q ?? "")',
    replace: 'matchesQuery(screen, "")',
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user searches and filters screens",
  },
  {
    name: "the kind filter shows every screen",
    file: "apps/viewer/src/lib/manifest.ts",
    find: "(search.kind === undefined || screen.kind === search.kind)",
    replace: "true",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user searches and filters screens",
  },
  {
    name: "every example URL is labelled matched",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: '{example.visited ? "loaded" : "matched"}',
    replace: '{"matched"}',
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user browses the screens of a crawl",
  },
  {
    name: "a missing crawl shows the load error",
    file: "apps/viewer/src/components/load-states.tsx",
    find: 'load.kind === "missing" ? (',
    replace: 'load.kind === "never" ? (',
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user opens the viewer before any crawl",
  },
  {
    name: "Zoom in does not zoom",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.zoom(1.25)",
    replace: "undefined",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "Zoom out does not zoom",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.zoom(0.8)",
    replace: "undefined",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "Fit to view leaves the zoom as it is",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.fit()",
    replace: "undefined",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow canvas stays light in dark mode",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: 'scheme.addEventListener("change", change);',
    replace: "",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow canvas draws in the package's plain colours",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "    theme,\n",
    replace: "",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow view drops the trigger labels",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "{ ...edge, label: triggerLabel(screen.reachedFrom.trigger) }",
    replace: "edge",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user follows a crawl's flows",
  },
  {
    name: "the flow view draws no edges",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "node.children.map((child) => edgeInto(node.screen.id, child.screen)),",
    replace: "[],",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user follows a crawl's flows",
  },
  {
    name: "activating a flow card opens nothing",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "onActivate: (id) => void navigate(",
    replace: "onActivate: (id) => void ((_: unknown) => id)(",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user browses the screens of a crawl",
  },
  {
    name: "Next lists branches the search hides",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "filtered?.node.children ?? children;",
    replace: "children ?? filtered?.node.children;",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user follows a crawl's flows",
  },
  {
    name: "Next lists grandchildren beside the branches",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "const branches = filtered?.node.children ?? children;",
    replace:
      "const branches = (filtered?.node.children ?? children).flatMap((child) => [child, ...child.children]);",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user follows a crawl's flows",
  },
  {
    name: "Previous goes to the start of the flow",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "const previous = place?.parent?.screen;",
    replace:
      "const previous = place?.parent === undefined ? undefined : buildFlows(manifest.screens)[0]?.screen;",
    project: "e2e",
    testFile: "e2e/viewer.spec.ts",
    testName: "user follows a crawl's flows",
  },
  {
    name: "names join block children without spaces",
    file: "packages/flowshot/src/crawl.ts",
    find: "node instanceof HTMLElement ? node.innerText : (node?.textContent ?? null)",
    replace: "node?.textContent ?? null",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "records the control that opened each state on its page",
  },
  {
    name: "aria-labelledby does not name a link",
    file: "packages/flowshot/src/crawl.ts",
    find: "  [labelledBy, label, heading, text]",
    replace: "  [label, heading, text]",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "names a link by the element its aria-labelledby points to",
  },
  {
    name: "a link's heading does not name it",
    file: "packages/flowshot/src/crawl.ts",
    find: "[labelledBy, label, heading, text]",
    replace: "[labelledBy, label, text]",
    project: "integration",
    testFile: "packages/flowshot/src/crawl.int.test.ts",
    testName: "names a link by the heading inside it",
  },
  {
    name: "the Playwright fixture crawls in a fresh context",
    file: "packages/flowshot/src/playwright.ts",
    find: "const manifest = await crawl(context, {",
    replace: "const manifest = await crawl(await (context.browser()?.newContext() ?? context), {",
    project: "e2e",
    testFile: "e2e/playwright-fixture.spec.ts",
    testName: "a Playwright test crawls with its own browser context",
  },
  {
    name: "static inventory skips Next.js dynamic routes",
    file: "packages/flowshot/src/inventory.ts",
    find: 'if ((segment.startsWith("[") && segment.endsWith("]")) || segment.startsWith("$")) return ":id";',
    replace:
      'if ((segment.startsWith("[") && segment.endsWith("]")) || segment.startsWith("$")) return null;',
    project: "unit",
    testFile: "packages/flowshot/src/inventory.test.ts",
    testName: "extracts Next.js App Router and Pages Router routes",
  },
  {
    name: "exploreApp drops static targets from the Lean audit",
    file: "packages/flowshot/src/explore.ts",
    find: "const coverage = await session.audit(targets);",
    replace: "const coverage = await session.audit([]);",
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "discovers nested depth-2 web states deterministically",
  },
  {
    name: "exploreApp skips replaying the action path before executing the next action",
    file: "packages/flowshot/src/explore.ts",
    find: "          for (const stepAction of work.replayPath) {\n            await driver.perform(stepAction);\n          }",
    replace:
      "          for (const stepAction of work.replayPath.slice(0, 0)) {\n            await driver.perform(stepAction);\n          }",
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "drives a multi-platform external CLI driver",
  },
  {
    name: "runeTreeToActions ignores viewport clip bounds",
    file: "packages/flowshot/src/driver.ts",
    find: "if (el.rect !== undefined && !centerInBox(el.rect, inherited)) continue;",
    replace: "if (false && el.rect !== undefined && !centerInBox(el.rect, inherited)) continue;",
    project: "unit",
    testFile: "packages/flowshot/src/driver.test.ts",
    testName: "filters offscreen and scroll-clipped controls",
  },
  {
    name: "PlaywrightWebDriver clicks controls inside inert or aria-hidden containers",
    file: "packages/flowshot/src/driver.ts",
    find: `if (el.closest('[inert], [aria-hidden="true"], dialog:not([open])') !== null) return false;`,
    replace: `if (false && el.closest('[inert], [aria-hidden="true"], dialog:not([open])') !== null) return false;`,
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "skips inert/aria-hidden controls",
  },
  {
    name: "waitSettled settles prematurely on a Loading status placeholder",
    file: "packages/flowshot/src/driver.ts",
    find: "if (attempt > 0 && next === prev && nextUrl === prevUrl && !isLoadingPlaceholder(tree))",
    replace: "if (attempt > 0 && next === prev && nextUrl === prevUrl)",
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "waits past async loading spinner redirects",
  },
  {
    name: "readInteractiveControls clicks controls occluded by a floating menu",
    file: "packages/flowshot/src/driver.ts",
    find: "if (visible && !isUnoccluded(clickTarget, el)) {",
    replace: "if (false && visible && !isUnoccluded(clickTarget, el)) {",
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "waits past async loading spinner redirects",
  },
  {
    name: "exploreApp drops initial HTTP 500 start-page errors",
    file: "packages/flowshot/src/explore.ts",
    find: "const allErrors: EngineExploreError[] = [...initialErrors, ...donePayload.errors];",
    replace: "const allErrors: EngineExploreError[] = [...donePayload.errors];",
    project: "integration",
    testFile: "packages/flowshot/src/explore.int.test.ts",
    testName: "surfaces initial HTTP 500 responses",
  },
  {
    name: "static inventory skips TanStack flat dot-delimited file routes",
    file: "packages/flowshot/src/inventory.ts",
    find: 'const dotParts = filePart.split(".");',
    replace: "const dotParts = [filePart];",
    project: "unit",
    testFile: "packages/flowshot/src/inventory.test.ts",
    testName: "extracts monorepo TanStack flat dot routes",
  },
  {
    name: "codeflowIrToLeanGraph drops module import edges breaking transitive impact",
    file: "packages/flowshot/src/code-link.ts",
    find: "  moduleEdges: ir.moduleEdges.map((e) => ({",
    replace: "  moduleEdges: ir.moduleEdges.slice(0, 0).map((e) => ({",
    project: "integration",
    testFile: "packages/flowshot/src/code-link.int.test.ts",
    testName: "links discovered screens/states to code modules/components",
  },
  {
    name: "viewer server omits /api/code-graph endpoint",
    file: "packages/flowshot/src/server.ts",
    find: 'if (path === "/api/code-graph") {',
    replace: 'if (path === "/api/code-graph-disabled") {',
    project: "integration",
    testFile: "packages/flowshot/src/code-link.int.test.ts",
    testName: "exploreSite writes code-graph.json, viewer serves /api/code-graph",
  },
];

const root = resolve(import.meta.dirname, "..");

// Red runs write screenshots of broken screens; keep them out of e2e-artifacts.
const artifactsDir = mkdtempSync(join(tmpdir(), "flowshot-break-check-"));

const command = (item: Break): readonly string[] =>
  item.project === "e2e"
    ? ["run", "test:e2e:flow", item.testName]
    : ["test", "run", "--project", item.project, resolve(root, item.testFile), "-t", item.testName];

const only = process.argv[2];
let failures = 0;

for (const item of breaks.filter(
  (candidate) => only === undefined || candidate.name.includes(only),
)) {
  const path = resolve(root, item.file);
  const original = readFileSync(path, "utf8");

  if (!original.includes(item.find)) {
    process.stdout.write(`STALE  ${item.name}: "${item.find}" is no longer in ${item.file}\n`);
    failures += 1;
    continue;
  }

  writeFileSync(path, original.replace(item.find, item.replace));

  try {
    const run = spawnSync("vp", command(item), {
      cwd: item.project === "e2e" ? root : resolve(root, "packages/flowshot"),
      encoding: "utf8",
      env: { ...process.env, E2E_ARTIFACTS_DIR: artifactsDir },
    });

    const red = run.status !== 0 && /\d+ failed/.test(run.stdout);

    process.stdout.write(`${red ? "RED   " : "GREEN "} ${item.name}\n`);

    if (!red) {
      failures += 1;
      const output = `${run.stdout}${run.stderr}`.trim().split("\n").slice(-15).join("\n");
      process.stdout.write(`       exit ${run.status ?? run.signal}\n${output}\n`);
    }
  } finally {
    writeFileSync(path, original);
  }
}

rmSync(artifactsDir, { recursive: true, force: true });

process.stdout.write(
  failures === 0 ? "Every break was caught.\n" : `${failures} break(s) not caught.\n`,
);

process.exitCode = failures === 0 ? 0 : 1;
