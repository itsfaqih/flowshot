import { readdirSync, readFileSync, statSync } from "node:fs";
import path from "node:path";
import { analyzeFiles, createDefaultRegistry } from "./analyze.ts";
import { compareStrings, normalizePath } from "./id.ts";
import type { CodeflowIR, VirtualFile } from "./ir.ts";

const DEFAULT_IGNORED_DIRS = new Set([
  "node_modules",
  ".git",
  "dist",
  "dist-cli",
  "build",
  "coverage",
  ".next",
  ".nuxt",
  ".svelte-kit",
  ".vite",
  ".turbo",
  ".cache",
  ".lake",
  "__pycache__",
  ".venv",
  "venv",
  "target",
  "vendor",
  "flowshot-output",
  "e2e-artifacts",
]);

const DEFAULT_IGNORED_FILES = new Set([
  "pnpm-lock.yaml",
  "package-lock.json",
  "yarn.lock",
  "bun.lock",
  "composer.lock",
  "Cargo.lock",
  "manifest.json",
  "qa-report.json",
  "code-graph.json",
]);

const MAX_DATA_FILE_BYTES = 512 * 1024;

export interface LoadFilesOptions {
  readonly ignoredDirs?: ReadonlySet<string>;
  readonly excludePaths?: readonly string[];
}

export interface LoadedVirtualFiles {
  readonly projectName: string;
  readonly files: readonly VirtualFile[];
}

export interface AnalyzedWorkspace {
  readonly ir: CodeflowIR;
  readonly files: readonly VirtualFile[];
}

/**
 * Recursively loads supported source files from one or more file/directory paths
 * in strictly deterministic sorted order.
 */
export function loadVirtualFilesFromPaths(
  inputPaths: readonly string[],
  options: LoadFilesOptions = {},
): LoadedVirtualFiles {
  const ignored = options.ignoredDirs ?? DEFAULT_IGNORED_DIRS;
  const excludedAbsPaths = (options.excludePaths ?? []).map((p) => path.resolve(p));

  const isExcludedPath = (absPath: string): boolean =>
    excludedAbsPaths.some(
      (excluded) => absPath === excluded || absPath.startsWith(`${excluded}${path.sep}`),
    );

  const registry = createDefaultRegistry();
  const collected: VirtualFile[] = [];

  const resolvedInputs = inputPaths.map((p) => path.resolve(p));
  const firstInput = resolvedInputs[0] ?? process.cwd();
  const firstStat = statSync(firstInput);
  const rootDir = firstStat.isDirectory() ? firstInput : path.dirname(firstInput);
  const projectName = path.basename(rootDir) || "workspace";

  const visit = (targetPath: string): void => {
    if (isExcludedPath(targetPath)) return;
    const stat = statSync(targetPath);

    if (stat.isDirectory()) {
      const entries = readdirSync(targetPath, { withFileTypes: true }).sort((a, b) =>
        compareStrings(a.name, b.name),
      );

      for (const entry of entries) {
        if (entry.isDirectory()) {
          if (ignored.has(entry.name) || entry.name.startsWith(".")) {
            continue;
          }

          visit(path.join(targetPath, entry.name));
        } else if (entry.isFile()) {
          if (DEFAULT_IGNORED_FILES.has(entry.name)) continue;
          const full = path.join(targetPath, entry.name);

          if (isExcludedPath(full)) continue;
          const adapter = registry.resolveForFile(full);

          if (adapter) {
            if (
              (adapter.id === "json" || adapter.id === "yaml") &&
              statSync(full).size > MAX_DATA_FILE_BYTES
            ) {
              continue;
            }

            const rel = normalizePath(path.relative(rootDir, full));
            collected.push({
              path: rel,
              content: readFileSync(full, "utf8"),
            });
          }
        }
      }

      return;
    }

    if (stat.isFile() && !DEFAULT_IGNORED_FILES.has(path.basename(targetPath))) {
      const adapter = registry.resolveForFile(targetPath);

      if (adapter) {
        if ((adapter.id === "json" || adapter.id === "yaml") && stat.size > MAX_DATA_FILE_BYTES) {
          return;
        }

        const rel = normalizePath(path.relative(rootDir, targetPath));
        collected.push({
          path: rel || path.basename(targetPath),
          content: readFileSync(targetPath, "utf8"),
        });
      }
    }
  };

  for (const resolved of resolvedInputs) {
    visit(resolved);
  }

  collected.sort((a, b) => compareStrings(a.path, b.path));

  return { projectName, files: collected };
}

export function analyzePaths(
  inputPaths: readonly string[],
  options: LoadFilesOptions & { readonly projectName?: string } = {},
): AnalyzedWorkspace {
  const loaded = loadVirtualFilesFromPaths(inputPaths, options);

  const ir = analyzeFiles(loaded.files, {
    projectName: options.projectName ?? loaded.projectName,
  });

  return { ir, files: loaded.files };
}
