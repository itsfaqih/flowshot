import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import type { VirtualFile } from "../../core/ir.ts";
import { analyzeVueFiles } from "./parser.ts";

const VUE_EXTENSIONS = [".vue"] as const;

export class VueAdapter implements LanguageAdapter {
  readonly id = "vue";
  readonly displayName = "Vue";
  readonly extensions: readonly string[] = VUE_EXTENSIONS;

  canHandle(filePath: string): boolean {
    return filePath.toLowerCase().endsWith(".vue");
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    return analyzeVueFiles(files);
  }
}

export function createVueAdapter(): VueAdapter {
  return new VueAdapter();
}
