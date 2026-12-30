import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeSwiftFiles } from "./parser.ts";

const SWIFT_EXTENSIONS = [".swift"] as const;

export class SwiftAdapter implements LanguageAdapter {
  readonly id = "swift";
  readonly displayName = "Swift";
  readonly extensions: readonly string[] = SWIFT_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".swift");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeSwiftFiles(files);
  }
}

export function createSwiftAdapter(): SwiftAdapter {
  return new SwiftAdapter();
}
