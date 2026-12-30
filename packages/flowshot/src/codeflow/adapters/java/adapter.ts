import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeJavaFiles } from "./parser.ts";

const JAVA_EXTENSIONS = [".java"] as const;

export class JavaAdapter implements LanguageAdapter {
  readonly id = "java";
  readonly displayName = "Java";
  readonly extensions: readonly string[] = JAVA_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".java");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeJavaFiles(files);
  }
}

export function createJavaAdapter(): JavaAdapter {
  return new JavaAdapter();
}
