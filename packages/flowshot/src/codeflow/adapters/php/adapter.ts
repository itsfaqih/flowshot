import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzePhpFiles } from "./parser.ts";

const PHP_EXTENSIONS = [".php", ".phtml"] as const;

export class PhpAdapter implements LanguageAdapter {
  readonly id = "php";
  readonly displayName = "PHP";
  readonly extensions: readonly string[] = PHP_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    return PHP_EXTENSIONS.some((ext) => lower.endsWith(ext));
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzePhpFiles(files);
  }
}

export function createPhpAdapter(): PhpAdapter {
  return new PhpAdapter();
}
