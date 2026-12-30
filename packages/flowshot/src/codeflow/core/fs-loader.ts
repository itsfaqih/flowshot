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
  "__pycache__",
  ".venv",
  "venv",
  "target",
  "vendor",
]);

export interface LoadFilesOptions {
  readonly ignoredDirs?: ReadonlySet<string>;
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
  const registry = createDefaultRegistry();
  const collected: VirtualFile[] = [];

  const resolvedInputs = inputPaths.map((p) => path.resolve(p));
  const firstInput = resolvedInputs[0] ?? process.cwd();
  const firstStat = statSync(firstInput);
  const rootDir = firstStat.isDirectory() ? firstInput : path.dirname(firstInput);
  const projectName = path.basename(rootDir) || "workspace";

  const visit = (targetPath: string): void => {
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
          const full = path.join(targetPath, entry.name);

          if (registry.resolveForFile(full)) {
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

    if (stat.isFile() && registry.resolveForFile(targetPath)) {
      const rel = normalizePath(path.relative(rootDir, targetPath));
      collected.push({
        path: rel || path.basename(targetPath),
        content: readFileSync(targetPath, "utf8"),
      });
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
