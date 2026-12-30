import { readdir, readFile } from "node:fs/promises";
import { basename, extname, join, relative, sep } from "node:path";
import { z } from "zod";
import { StaticTarget } from "./lean-engine.ts";

const InventoryFile = z.object({
  targets: z.array(StaticTarget),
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
  ".next",
  ".svelte-kit",
  ".turbo",
  "dist",
  "build",
  "coverage",
  ".lake",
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

/** Reads an optional declarative seed/fixture file for deterministic QA exploration. */
export const readSeedConfig = async (seedPath: string): Promise<SeedConfig> => {
  const raw = await readFile(seedPath, "utf8");

  return SeedConfig.parse(JSON.parse(raw));
};

/**
 * Extracts a deterministic static inventory of routes/screens from a local repository
 * (Next.js App/Pages Router, SvelteKit, TanStack Router, and `flowshot.inventory.json`).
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

  for (const absPath of files) {
    const rel = toPosix(relative(sourceDir, absPath));

    const route =
      routeFromNextApp(rel) ??
      routeFromNextPages(rel) ??
      routeFromSvelteKit(rel) ??
      routeFromTanStack(rel);

    if (route !== null) {
      add({
        id: `route:${route}`,
        kind: "route",
        pattern: route,
        sourceFile: rel,
      });
    }
  }

  return [...discovered.values()].toSorted((a, b) => a.id.localeCompare(b.id));
};
