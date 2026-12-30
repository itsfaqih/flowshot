import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeGoFiles } from "./parser.ts";

const GO_EXTENSIONS = [".go"] as const;

export class GoAdapter implements LanguageAdapter {
  readonly id = "go";
  readonly displayName = "Go";
  readonly extensions: readonly string[] = GO_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".go");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeGoFiles(files);
  }
}

export function createGoAdapter(): GoAdapter {
  return new GoAdapter();
}
