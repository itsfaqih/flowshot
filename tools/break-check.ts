import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type Break = {
  readonly name: string;
  readonly file: string;
  readonly find: string;
  readonly replace: string;
  readonly testName: string;
};

const breaks: readonly Break[] = [
  {
    name: "the search box ignores the query",
    file: "apps/viewer/src/lib/manifest.ts",
    find: 'matchesQuery(screen, search.q ?? "")',
    replace: 'matchesQuery(screen, "")',
    testName: "user searches and filters screens",
  },
  {
    name: "the kind filter shows every screen",
    file: "apps/viewer/src/lib/manifest.ts",
    find: "(search.kind === undefined || screen.kind === search.kind)",
    replace: "true",
    testName: "user searches and filters screens",
  },
  {
    name: "every example URL is labelled matched",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: '{example.visited ? "loaded" : "matched"}',
    replace: '{"matched"}',
    testName: "user browses the screens of a crawl",
  },
  {
    name: "a missing crawl shows the load error",
    file: "apps/viewer/src/components/load-states.tsx",
    find: 'load.kind === "missing" ? (',
    replace: 'load.kind === "never" ? (',
    testName: "user opens the viewer before any crawl",
  },
  {
    name: "Zoom in does not zoom",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.zoom(1.25)",
    replace: "undefined",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "Zoom out does not zoom",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.zoom(0.8)",
    replace: "undefined",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "Fit to view leaves the zoom as it is",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "view.current?.fit()",
    replace: "undefined",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow canvas stays light in dark mode",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: 'scheme.addEventListener("change", change);',
    replace: "",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow canvas draws in the package's plain colours",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "    theme,\n",
    replace: "",
    testName: "user zooms the flows and reads them in dark mode",
  },
  {
    name: "the flow view drops the trigger labels",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "{ ...edge, label: triggerLabel(screen.reachedFrom.trigger) }",
    replace: "edge",
    testName: "user follows a crawl's flows",
  },
  {
    name: "the flow view draws no edges",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "node.children.map((child) => edgeInto(node.screen.id, child.screen)),",
    replace: "[],",
    testName: "user follows a crawl's flows",
  },
  {
    name: "activating a flow card opens nothing",
    file: "apps/viewer/src/components/flow-canvas.tsx",
    find: "onActivate: (id) => void navigate(",
    replace: "onActivate: (id) => void ((_: unknown) => id)(",
    testName: "user browses the screens of a crawl",
  },
  {
    name: "Next lists branches the search hides",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "filtered?.node.children ?? children;",
    replace: "children ?? filtered?.node.children;",
    testName: "user follows a crawl's flows",
  },
  {
    name: "Next lists grandchildren beside the branches",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "const branches = filtered?.node.children ?? children;",
    replace:
      "const branches = (filtered?.node.children ?? children).flatMap((child) => [child, ...child.children]);",
    testName: "user follows a crawl's flows",
  },
  {
    name: "Previous goes to the start of the flow",
    file: "apps/viewer/src/routes/screens.$id.tsx",
    find: "const previous = place?.parent?.screen;",
    replace:
      "const previous = place?.parent === undefined ? undefined : buildFlows(manifest.screens)[0]?.screen;",
    testName: "user follows a crawl's flows",
  },
];

const root = resolve(import.meta.dirname, "..");
const artifactsDir = mkdtempSync(join(tmpdir(), "flowshot-break-check-"));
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
    const run = spawnSync("vp", ["run", "test:e2e:flow", item.testName], {
      cwd: root,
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
