import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeTypeScriptFiles } from "./parser.ts";

const TS_JS_EXTENSIONS = [".ts", ".tsx", ".mts", ".cts", ".js", ".jsx", ".mjs", ".cjs"] as const;

export class TypeScriptAdapter implements LanguageAdapter {
  readonly id = "typescript";
  readonly displayName = "TypeScript & JavaScript";
  readonly extensions: readonly string[] = TS_JS_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    if (lower.endsWith(".d.ts") || lower.endsWith(".d.mts") || lower.endsWith(".d.cts")) {
      return false;
    }

    return TS_JS_EXTENSIONS.some((ext) => lower.endsWith(ext));
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeTypeScriptFiles(files);
  }
}

export function createTypeScriptAdapter(): TypeScriptAdapter {
  return new TypeScriptAdapter();
}
