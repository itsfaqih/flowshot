import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeKotlinFiles } from "./parser.ts";

const KOTLIN_EXTENSIONS = [".kt", ".kts"] as const;

export class KotlinAdapter implements LanguageAdapter {
  readonly id = "kotlin";
  readonly displayName = "Kotlin";
  readonly extensions: readonly string[] = KOTLIN_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    return lower.endsWith(".kt") || lower.endsWith(".kts");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeKotlinFiles(files);
  }
}

export function createKotlinAdapter(): KotlinAdapter {
  return new KotlinAdapter();
}
