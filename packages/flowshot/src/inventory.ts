import { readdir, readFile } from "node:fs/promises";
import { basename, extname, join, relative, sep } from "node:path";
import { z } from "zod";
import { StaticTarget } from "./lean-engine.ts";

const InventoryFile = z.object({
  targets: z.array(StaticTarget),
});

const FeaturesMapFile = z.object({
  version: z.literal(1),
  features: z.array(
    z.object({
      slug: z.string().min(1),
      desktopScenes: z.array(z.string().min(1)).default([]),
      sidecarRoutes: z.array(z.string().min(1)).default([]),
    }),
  ),
});

export const SeedFieldValue = z.object({
  match: z.string(),
  value: z.string(),
});

export const SeedConfig = z.object({
  formValues: z.array(SeedFieldValue).default([]),
  extraUrls: z.array(z.string()).default([]),
  targets: z.array(StaticTarget).default([]),
  destructiveKeywords: z.array(z.string()).optional(),
});

export type SeedConfig = z.infer<typeof SeedConfig>;

const ignoredDirs = new Set([
  "node_modules",
  ".git",
  ".jj",
  ".next",
  ".svelte-kit",
  ".turbo",
  "dist",
  "build",
  "target",
  "coverage",
  ".lake",
  "e2e-artifacts",
]);

const walkFiles = async (root: string, dir = root): Promise<string[]> => {
  let entries;

  try {
    entries = await readdir(dir, { withFileTypes: true });
  } catch {
    return [];
  }

  const sorted = [...entries].toSorted((a, b) => a.name.localeCompare(b.name));
  const files: string[] = [];

  for (const entry of sorted) {
    if (entry.isDirectory()) {
      if (ignoredDirs.has(entry.name)) continue;
      files.push(...(await walkFiles(root, join(dir, entry.name))));
    } else if (entry.isFile()) {
      files.push(join(dir, entry.name));
    }
  }

  return files;
};

const toPosix = (p: string): string => p.split(sep).join("/");

const normalizeDynamicSegment = (segment: string): string | null => {
  if (segment === "" || segment.startsWith("(") || segment.startsWith("@")) return null;

  if (
    (segment.startsWith("[...") && segment.endsWith("]")) ||
    (segment.startsWith("[[...") && segment.endsWith("]]"))
  )
    return ":param";

  if ((segment.startsWith("[") && segment.endsWith("]")) || segment.startsWith("$")) return ":id";

  return segment;
};

const formatRouteFromSegments = (segments: readonly string[]): string => {
  const mapped = segments.flatMap((segment) => {
    const normalized = normalizeDynamicSegment(segment);

    return normalized === null ? [] : [normalized];
  });

  return mapped.length === 0 ? "/" : `/${mapped.join("/")}`;
};

const routeFromNextApp = (rel: string): string | null => {
  const match = /^(?:src\/)?app\/(?:(.+)\/)?page\.(?:tsx|ts|jsx|js)$/.exec(rel);

  if (match === null) return null;
  const dir = match[1] ?? "";

  return formatRouteFromSegments(dir === "" ? [] : dir.split("/"));
};

const routeFromNextPages = (rel: string): string | null => {
  const match = /^(?:src\/)?pages\/(.+)\.(?:tsx|ts|jsx|js)$/.exec(rel);

  if (match?.[1] === undefined) return null;
  const raw = match[1];

  if (raw.startsWith("api/") || raw.startsWith("_")) return null;
  const segments = raw.split("/");

  if (segments.at(-1) === "index") segments.pop();

  return formatRouteFromSegments(segments);
};

const routeFromSvelteKit = (rel: string): string | null => {
  const match = /^src\/routes\/(?:(.+)\/)?\+page\.svelte$/.exec(rel);

  if (match === null) return null;
  const dir = match[1] ?? "";

  return formatRouteFromSegments(dir === "" ? [] : dir.split("/"));
};

const routeFromTanStack = (rel: string): string | null => {
  const match = /^src\/routes\/(.+)\.(?:tsx|ts)$/.exec(rel);

  if (match?.[1] === undefined) return null;
  const raw = match[1];
  const file = basename(raw, extname(raw));

  if (file.startsWith("__") || file.startsWith("_") || raw.includes(".test.")) return null;
  const segments = raw.split("/").flatMap((part) => (part === "index" ? [] : [part]));

  return formatRouteFromSegments(segments);
};

const extractRuneDemoScenes = (rustSource: string, relFile: string): StaticTarget[] => {
  const marker = "const DEMO_SCENES:";
  const start = rustSource.indexOf(marker);

  if (start === -1) return [];
  const end = rustSource.indexOf("\n];", start);

  if (end === -1) return [];
  const body = rustSource.slice(start, end);
  const targets: StaticTarget[] = [];

  for (const match of body.matchAll(/^ {4}\((?:\s*\n {8})?"([^"]+)",/gmu)) {
    const name = match[1];

    if (name !== undefined && name !== "") {
      targets.push({
        id: `scene:${name}`,
        kind: "scene",
        pattern: name,
        sourceFile: relFile,
      });
    }
  }

  return targets;
};

const tryReadDeclarativeInventory = async (sourceDir: string): Promise<StaticTarget[]> => {
  const candidatePath = join(sourceDir, "flowshot.inventory.json");

  try {
    const raw = await readFile(candidatePath, "utf8");
    const parsed = InventoryFile.parse(JSON.parse(raw));

    return parsed.targets;
  } catch (error) {
    if (error instanceof Error && "code" in error && error.code === "ENOENT") return [];
    throw error;
  }
};

const tryReadFeaturesMap = async (sourceDir: string): Promise<StaticTarget[]> => {
  const candidatePath = join(sourceDir, "docs", "features.map.json");

  try {
    const raw = await readFile(candidatePath, "utf8");
    const parsed = FeaturesMapFile.parse(JSON.parse(raw));
    const targets: StaticTarget[] = [];

    for (const feature of parsed.features) {
      for (const scene of feature.desktopScenes) {
        targets.push({
          id: `scene:${scene}`,
          kind: "scene",
          pattern: scene,
          sourceFile: "docs/features.map.json",
        });
      }
    }

    return targets;
  } catch (error) {
    if (error instanceof Error && "code" in error && error.code === "ENOENT") return [];
    throw error;
  }
};

/** Reads an optional declarative seed/fixture file for deterministic QA exploration. */
export const readSeedConfig = async (seedPath: string): Promise<SeedConfig> => {
  const raw = await readFile(seedPath, "utf8");

  return SeedConfig.parse(JSON.parse(raw));
};

/**
 * Extracts a deterministic static inventory of routes, pages, and native scenes from a local
 * repository (Next.js App/Pages Router, SvelteKit, TanStack Router, Rust/Anomaly Rune
 * `DEMO_SCENES`, `docs/features.map.json`, static HTML entry points, and `flowshot.inventory.json`).
 */
export const extractStaticInventory = async (sourceDir: string): Promise<StaticTarget[]> => {
  const files = await walkFiles(sourceDir);
  const discovered = new Map<string, StaticTarget>();

  const add = (target: StaticTarget): void => {
    if (!discovered.has(target.id)) discovered.set(target.id, target);
  };

  for (const target of await tryReadDeclarativeInventory(sourceDir)) {
    add(target);
  }

  for (const target of await tryReadFeaturesMap(sourceDir)) {
    add(target);
  }

  let hasFrameworkWebRoute = false;
  const htmlEntries: string[] = [];

  for (const absPath of files) {
    const rel = toPosix(relative(sourceDir, absPath));

    const route =
      routeFromNextApp(rel) ??
      routeFromNextPages(rel) ??
      routeFromSvelteKit(rel) ??
      routeFromTanStack(rel);

    if (route !== null) {
      hasFrameworkWebRoute = true;
      add({
        id: `route:${route}`,
        kind: "route",
        pattern: route,
        sourceFile: rel,
      });
    }

    if (rel.endsWith("/scenes.rs") || rel === "scenes.rs") {
      const rustSource = await readFile(absPath, "utf8");

      for (const scene of extractRuneDemoScenes(rustSource, rel)) {
        add(scene);
      }
    }

    if (rel === "index.html" || rel === "landing/index.html") {
      htmlEntries.push(rel);
    }
  }

  if (!hasFrameworkWebRoute) {
    for (const rel of htmlEntries) {
      add({
        id: "page:/",
        kind: "page",
        pattern: "/",
        sourceFile: rel,
      });
    }
  }

  return [...discovered.values()].toSorted((a, b) => a.id.localeCompare(b.id));
};

const webTargetKinds = new Set(["route", "page", "modal", "state"]);
const nativeTargetKinds = new Set(["scene", "screen", "modal", "state"]);

/** Filters auto-extracted static targets to those relevant for the active platform. */
export const filterInventoryForPlatform = (
  targets: readonly StaticTarget[],
  platform: "web" | "electron" | "mobile" | "desktop",
): StaticTarget[] => {
  const allowed =
    platform === "web" || platform === "electron" ? webTargetKinds : nativeTargetKinds;

  return targets.filter((target) => allowed.has(target.kind));
};
