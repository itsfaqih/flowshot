import type { LanguageAdapter, LanguageAnalysisResult } from "../../core/adapter.ts";
import { compareStrings, normalizePath } from "../../core/id.ts";
import type { AnalyzerDiagnostic, DataTreeDocument, VirtualFile } from "../../core/ir.ts";
import { parseJsonDocument } from "./json-parser.ts";
import { parseYamlDocument } from "./yaml-parser.ts";

const JSON_EXTENSIONS = [".json", ".jsonc"] as const;
const YAML_EXTENSIONS = [".yaml", ".yml"] as const;

export class JsonAdapter implements LanguageAdapter {
  readonly id = "json";
  readonly displayName = "JSON";
  readonly extensions: readonly string[] = JSON_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    return JSON_EXTENSIONS.some((ext) => lower.endsWith(ext));
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    const sorted = files
      .map((f) => ({ path: normalizePath(f.path), content: f.content }))
      .sort((a, b) => compareStrings(a.path, b.path));

    const dataTrees: DataTreeDocument[] = [];
    const diagnostics: AnalyzerDiagnostic[] = [];

    for (const file of sorted) {
      const res = parseJsonDocument(file);

      if (res.document) dataTrees.push(res.document);
      diagnostics.push(...res.diagnostics);
    }

    return {
      language: "json",
      modules: [],
      moduleEdges: [],
      symbols: [],
      callEdges: [],
      dataTrees,
      diagnostics,
    };
  }
}

export class YamlAdapter implements LanguageAdapter {
  readonly id = "yaml";
  readonly displayName = "YAML";
  readonly extensions: readonly string[] = YAML_EXTENSIONS;

  canHandle(filePath: string): boolean {
    const lower = filePath.toLowerCase();

    return YAML_EXTENSIONS.some((ext) => lower.endsWith(ext));
  }

  analyze(files: readonly VirtualFile[]): LanguageAnalysisResult {
    const sorted = files
      .map((f) => ({ path: normalizePath(f.path), content: f.content }))
      .sort((a, b) => compareStrings(a.path, b.path));

    const dataTrees: DataTreeDocument[] = [];
    const diagnostics: AnalyzerDiagnostic[] = [];

    for (const file of sorted) {
      const res = parseYamlDocument(file);

      if (res.document) dataTrees.push(res.document);
      diagnostics.push(...res.diagnostics);
    }

    return {
      language: "yaml",
      modules: [],
      moduleEdges: [],
      symbols: [],
      callEdges: [],
      dataTrees,
      diagnostics,
    };
  }
}

export function createJsonAdapter(): JsonAdapter {
  return new JsonAdapter();
}

export function createYamlAdapter(): YamlAdapter {
  return new YamlAdapter();
}
