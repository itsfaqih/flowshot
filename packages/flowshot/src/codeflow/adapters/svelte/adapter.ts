import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeSvelteFiles } from "./parser.ts";

const SVELTE_EXTENSIONS = [".svelte"] as const;

export class SvelteAdapter implements LanguageAdapter {
  readonly id = "svelte";
  readonly displayName = "Svelte";
  readonly extensions: readonly string[] = SVELTE_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".svelte");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeSvelteFiles(files);
  }
}

export function createSvelteAdapter(): SvelteAdapter {
  return new SvelteAdapter();
}
