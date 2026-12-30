import { readdir, readFile } from "node:fs/promises";
import { basename, dirname, extname, join, relative, sep } from "node:path";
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
  ".astro",
  ".turbo",
  ".cache",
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
  const match = /(?:^|\/)(?:src\/)?app\/(?:(.+)\/)?page\.(?:tsx|ts|jsx|js)$/.exec(rel);

  if (match === null) return null;
  const dir = match[1] ?? "";

  return formatRouteFromSegments(dir === "" ? [] : dir.split("/"));
};

const routeFromNextPages = (rel: string): string | null => {
  const match = /(?:^|\/)(?:src\/)?pages\/(.+)\.(?:tsx|ts|jsx|js)$/.exec(rel);

  if (match?.[1] === undefined) return null;
  const raw = match[1];

  // Skip API routes, Next internals, and non-HTML endpoint files (robots.txt.ts, sitemap.xml.ts).
  if (
    raw.startsWith("api/") ||
    raw.startsWith("_") ||
    /\.(?:txt|xml|json|rss|atom|ico|png|svg|css|js)$/i.test(raw)
  )
    return null;
  const segments = raw.split("/");

  if (segments.at(-1) === "index") segments.pop();

  return formatRouteFromSegments(segments);
};

const routeFromSvelteKit = (rel: string): string | null => {
  const match = /(?:^|\/)src\/routes\/(?:(.+)\/)?\+page\.svelte$/.exec(rel);

  if (match === null) return null;
  const dir = match[1] ?? "";

  return formatRouteFromSegments(dir === "" ? [] : dir.split("/"));
};

const routeFromAstro = (rel: string): string | null => {
  const match = /(?:^|\/)src\/pages\/(.+)\.astro$/.exec(rel);

  if (match?.[1] === undefined) return null;
  const raw = match[1];
  const segments = raw.split("/");
  const leaf = segments.at(-1) ?? "";

  if (leaf === "404" || leaf === "500" || segments.some((part) => part.startsWith("_")))
    return null;

  if (leaf === "index") segments.pop();

  return formatRouteFromSegments(segments);
};

/**
 * Parses both nested (`src/routes/items/$itemId.tsx`) and flat dot-delimited
 * (`src/routes/_app.courses.$courseId.tsx`, `src/routes/_signin.sign-in.tsx`, `src/routes/s.$slug.tsx`)
 * TanStack Router file routes while skipping pure layout files (`__root.tsx`, `_app.tsx`).
 */
const routeFromTanStack = (rel: string): string | null => {
  const match = /(?:^|\/)src\/routes\/(.+)\.(?:tsx|ts)$/.exec(rel);

  if (match?.[1] === undefined) return null;
  const raw = match[1];

  if (raw.includes(".test.") || raw.includes(".spec.")) return null;

  const dirSegments = raw.split("/");
  const filePart = dirSegments.pop() ?? "";

  // Skip SvelteKit companion files (+page.ts, +page.server.ts, +layout.ts, +server.ts).
  if (filePart.startsWith("+")) return null;

  const dotParts = filePart.split(".");

  // Pure layout files (`__root`, `_app`, `_signin`) have no non-underscore route segment.
  if (dotParts.every((part) => part.startsWith("_"))) return null;

  const combined = [...dirSegments, ...dotParts].flatMap((part) => {
    if (part === "" || part === "index" || part.startsWith("_")) return [];

    return [part];
  });

  return formatRouteFromSegments(combined);
};

/** Extracts code-defined TanStack Router routes (`createRoute({ ..., path: "/users/$userId" })`). */
const extractCodeTanStackRoutes = (source: string, relFile: string): StaticTarget[] => {
  if (!source.includes("createRoute")) return [];
  const targets: StaticTarget[] = [];

  for (const match of source.matchAll(
    /createRoute\s*\([\s\S]{0,400}?path\s*:\s*["']([^"']+)["']/gu,
  )) {
    const rawPath = match[1];

    if (rawPath === undefined || rawPath === "") continue;
    const normalized = formatRouteFromSegments(rawPath.split("/").filter((part) => part !== ""));

    targets.push({
      id: `route:${normalized}`,
      kind: "route",
      pattern: normalized,
      sourceFile: relFile,
    });
  }

  return targets;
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

const screenFromSwift = (rel: string): string | null => {
  if (!rel.endsWith("Screen.swift")) return null;
  const stem = basename(rel, extname(rel));

  return stem === "Screen" ? null : stem;
};

const screenFromKotlin = (rel: string): string | null => {
  if (!rel.endsWith("Screen.kt")) return null;
  const stem = basename(rel, extname(rel));

  return stem === "Screen" ? null : stem;
};

const screenFromReactNative = (rel: string, content: string): string | null => {
  if (!rel.endsWith("Screen.tsx") && !rel.endsWith("Screen.jsx")) return null;

  if (!/from\s+["'](?:react-native|expo-router|@react-navigation\/)/.test(content)) return null;
  const stem = basename(rel, extname(rel));

  return stem === "Screen" ? null : stem;
};

const resolveHtmlScriptEntry = (
  htmlRel: string,
  htmlContent: string,
  knownRelPaths: ReadonlySet<string>,
): string => {
  const htmlDir = dirname(htmlRel);

  for (const match of htmlContent.matchAll(/<script\b[^>]*\bsrc\s*=\s*["']([^"']+)["']/giu)) {
    const rawSrc = match[1]?.trim();

    if (rawSrc === undefined || rawSrc === "" || /^https?:\/\//i.test(rawSrc)) continue;

    const cleaned = rawSrc.replace(/^\.\//, "").replace(/^\/+/, "");
    const candidate = htmlDir === "." ? cleaned : toPosix(join(htmlDir, cleaned));

    if (knownRelPaths.has(candidate)) return candidate;

    if (knownRelPaths.has(cleaned)) return cleaned;
  }

  return htmlRel;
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
 * Extracts a deterministic static inventory of routes, pages, and native screens/scenes from a local
 * repository (Next.js App/Pages Router, SvelteKit, Astro, TanStack Router file & code routes,
 * Rust/Anomaly Rune `DEMO_SCENES`, `docs/features.map.json`, SwiftUI `*Screen.swift`,
 * static HTML entry points, and `flowshot.inventory.json`).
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
  const htmlEntries: { readonly rel: string; readonly absPath: string }[] = [];
  const knownRelPaths = new Set(files.map((absPath) => toPosix(relative(sourceDir, absPath))));

  for (const absPath of files) {
    const rel = toPosix(relative(sourceDir, absPath));

    const route =
      routeFromNextApp(rel) ??
      routeFromNextPages(rel) ??
      routeFromSvelteKit(rel) ??
      routeFromAstro(rel) ??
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

    if (/(?:^|\/)router\.(?:tsx|ts)$/.test(rel)) {
      const code = await readFile(absPath, "utf8");
      const codeRoutes = extractCodeTanStackRoutes(code, rel);

      if (codeRoutes.length > 0) hasFrameworkWebRoute = true;

      for (const target of codeRoutes) {
        add(target);
      }
    }

    if (rel.endsWith("/scenes.rs") || rel === "scenes.rs") {
      const rustSource = await readFile(absPath, "utf8");

      for (const scene of extractRuneDemoScenes(rustSource, rel)) {
        add(scene);
      }
    }

    const swiftScreen = screenFromSwift(rel);

    if (swiftScreen !== null) {
      add({
        id: `screen:${swiftScreen}`,
        kind: "screen",
        pattern: swiftScreen,
        sourceFile: rel,
      });
    }

    const kotlinScreen = screenFromKotlin(rel);

    if (kotlinScreen !== null) {
      add({
        id: `screen:${kotlinScreen}`,
        kind: "screen",
        pattern: kotlinScreen,
        sourceFile: rel,
      });
    }

    if (rel.endsWith("Screen.tsx") || rel.endsWith("Screen.jsx")) {
      const rnSource = await readFile(absPath, "utf8");
      const rnScreen = screenFromReactNative(rel, rnSource);

      if (rnScreen !== null) {
        add({
          id: `screen:${rnScreen}`,
          kind: "screen",
          pattern: rnScreen,
          sourceFile: rel,
        });
      }
    }

    if (rel === "index.html" || rel === "landing/index.html") {
      htmlEntries.push({ rel, absPath });
    }
  }

  if (!hasFrameworkWebRoute) {
    for (const entry of htmlEntries) {
      const htmlContent = await readFile(entry.absPath, "utf8");
      const resolvedSource = resolveHtmlScriptEntry(entry.rel, htmlContent, knownRelPaths);

      add({
        id: "page:/",
        kind: "page",
        pattern: "/",
        sourceFile: resolvedSource,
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
