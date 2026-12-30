import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeRustFiles } from "./parser.ts";

const RUST_EXTENSIONS = [".rs"] as const;

export class RustAdapter implements LanguageAdapter {
  readonly id = "rust";
  readonly displayName = "Rust";
  readonly extensions: readonly string[] = RUST_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".rs");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeRustFiles(files);
  }
}

export function createRustAdapter(): RustAdapter {
  return new RustAdapter();
}
