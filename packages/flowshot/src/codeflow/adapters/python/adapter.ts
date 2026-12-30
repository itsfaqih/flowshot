import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzePythonFiles } from "./parser.ts";

const PYTHON_EXTENSIONS = [".py", ".pyw"] as const;

export class PythonAdapter implements LanguageAdapter {
  readonly id = "python";
  readonly displayName = "Python";
  readonly extensions: readonly string[] = PYTHON_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    return PYTHON_EXTENSIONS.some((ext) => lower.endsWith(ext));
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzePythonFiles(files);
  }
}

export function createPythonAdapter(): PythonAdapter {
  return new PythonAdapter();
}
