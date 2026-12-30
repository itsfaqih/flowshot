import type { LanguageAnalysisResult } from "../../core/adapter.ts";
import {
  compareStrings,
  getBaseName,
  getDirectory,
  makeCallEdgeId,
  makeModuleEdgeId,
  makeModuleId,
  makeSymbolId,
  normalizePath,
} from "../../core/id.ts";
import type {
  AnalyzerDiagnostic,
  CallEdge,
  ModuleEdge,
  ModuleExport,
  ModuleImport,
  ModuleNode,
  SourceSpan,
  SymbolKind,
  SymbolNode,
  VirtualFile,
} from "../../core/ir.ts";
import { parseBraceStatements, type ResolvedBraceCall } from "../shared/brace-cfg.ts";
import {
  findMatchingDelimiter,
  lexBraceLanguage,
  makeUniqueId,
  sliceTokensText,
  type SourceToken,
} from "../shared/brace-scanner.ts";
import { buildGenericCfg, type SimpleCallRef } from "../shared/cfg-builder.ts";

interface GoFuncDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly parentSymbolId: string | null;
  readonly receiverType: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
}

interface ParsedGoFile {
  readonly path: string;
  readonly moduleId: string;
  readonly packageName: string;
  readonly directory: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: readonly ModuleImport[];
  readonly importedDirs: readonly { readonly alias: string; readonly importPath: string }[];
  readonly exports: readonly ModuleExport[];
  readonly drafts: readonly GoFuncDraft[];
  readonly localByName: ReadonlyMap<string, string>;
  readonly typeMethods: ReadonlyMap<string, ReadonlyMap<string, string>>;
}

const stripQuotes = (raw: string): string => raw.replace(/^["`]|["`]$/g, "");

const isGoExported = (name: string): boolean => /^[A-Z]/.test(name);

const makeSpan = (
  file: string,
  tokens: readonly SourceToken[],
  startIdx: number,
  endIdx: number,
): SourceSpan => {
  const first = tokens[Math.max(0, Math.min(startIdx, tokens.length - 1))];
  const last = tokens[Math.max(0, Math.min(endIdx, tokens.length - 1))];
  const startLine = first?.line ?? 1;
  const startCol = first?.col ?? 1;
  const endLine = Math.max(startLine, last?.line ?? startLine);

  return {
    file,
    startLine,
    startCol,
    endLine,
    endCol: (last?.col ?? startCol) + (last?.value.length ?? 0),
  };
};

const parseGoParams = (
  tokens: readonly SourceToken[],
  openParen: number,
  closeParen: number,
): string[] => {
  const raw = sliceTokensText(tokens, openParen + 1, closeParen);

  if (raw === "") return [];

  return raw
    .split(",")
    .map((part) => part.trim())
    .filter((part) => part !== "");
};

const extractReceiverType = (
  tokens: readonly SourceToken[],
  openParen: number,
  closeParen: number,
): string | null => {
  for (let i = closeParen - 1; i > openParen; i -= 1) {
    const tok = tokens[i];

    if (tok?.kind === "ident") return tok.value;
  }

  return null;
};

/**
 * Deterministic Go analyzer extracting packages, imports, structs/interfaces,
 * functions & receiver methods, cross-package call edges, and statement-level CFGs.
 */
export function analyzeGoFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const sortedFiles = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const filesByDir = new Map<string, string[]>();

  for (const file of sortedFiles) {
    const dir = getDirectory(file.path);
    const list = filesByDir.get(dir) ?? [];
    list.push(file.path);
    filesByDir.set(dir, list);
  }

  const GO_STDLIB_ROOTS = new Set([
    "bufio",
    "bytes",
    "context",
    "crypto",
    "database",
    "embed",
    "encoding",
    "errors",
    "expvar",
    "flag",
    "fmt",
    "hash",
    "html",
    "http",
    "image",
    "io",
    "iter",
    "log",
    "maps",
    "math",
    "mime",
    "net",
    "os",
    "path",
    "plugin",
    "reflect",
    "regexp",
    "runtime",
    "slices",
    "sort",
    "strconv",
    "strings",
    "sync",
    "syscall",
    "testing",
    "text",
    "time",
    "unicode",
    "unsafe",
  ]);

  const resolveImportToFiles = (importPath: string): string[] => {
    const clean = importPath.replace(/\/+$/, "");
    const firstSeg = clean.split("/")[0] ?? "";

    // Standard library imports (`context`, `net/http`, `encoding/json`) have no dot in the first segment
    if (GO_STDLIB_ROOTS.has(firstSeg)) return [];

    let bestDirLen = -1;
    let matched: string[] = [];

    for (const [dir, paths] of filesByDir.entries()) {
      if (dir !== "." && (clean === dir || clean.endsWith(`/${dir}`))) {
        if (dir.length > bestDirLen) {
          bestDirLen = dir.length;
          matched = [...paths];
        } else if (dir.length === bestDirLen) {
          matched.push(...paths);
        }
      }
    }

    return matched.sort(compareStrings);
  };

  const parsedFiles: ParsedGoFile[] = [];
  const diagnostics: AnalyzerDiagnostic[] = [];
  const moduleEdges: ModuleEdge[] = [];
  const moduleEdgeDedup = new Set<string>();

  for (const file of sortedFiles) {
    const filePath = file.path;
    const moduleId = makeModuleId(filePath);
    const directory = getDirectory(filePath);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    const tokens = lexBraceLanguage(file.content, {
      lineComments: ["//"],
      blockComments: true,
      backtickStrings: true,
    });

    let packageName = getBaseName(directory);
    const imports: ModuleImport[] = [];
    const importedDirs: { readonly alias: string; readonly importPath: string }[] = [];
    const exports: ModuleExport[] = [];
    const drafts: GoFuncDraft[] = [];
    const localByName = new Map<string, string>();
    const typeMethods = new Map<string, Map<string, string>>();
    const typeSymbolIds = new Map<string, string>();
    const seenSymbolIds = new Map<string, number>();

    const recordImport = (alias: string | null, rawSpec: string, span: SourceSpan): void => {
      const spec = stripQuotes(rawSpec);
      const targets = resolveImportToFiles(spec);
      const resolvedModuleId = targets[0] === undefined ? null : makeModuleId(targets[0]);
      const localAlias = alias ?? spec.split("/").at(-1) ?? spec;

      importedDirs.push({ alias: localAlias, importPath: spec });
      imports.push({
        specifier: spec,
        resolvedModuleId,
        isExternal: targets.length === 0,
        isTypeOnly: false,
        specifiers: [
          {
            imported: spec,
            local: localAlias,
            kind: "namespace",
            isTypeOnly: false,
          },
        ],
        span,
      });

      for (const targetFile of targets) {
        if (targetFile === filePath) continue;
        const toModId = makeModuleId(targetFile);
        const edgeId = makeModuleEdgeId(moduleId, toModId, "import");

        if (!moduleEdgeDedup.has(edgeId)) {
          moduleEdgeDedup.add(edgeId);
          moduleEdges.push({
            id: edgeId,
            fromModuleId: moduleId,
            toModuleId: toModId,
            kind: "import",
            specifiers: [localAlias],
            line: span.startLine,
          });
        }
      }
    };

    let i = 0;

    while (i < tokens.length) {
      const tok = tokens[i];

      if (tok === undefined || tok.kind === "eof") break;

      if (tok.kind === "ident" && tok.value === "package") {
        const nameTok = tokens[i + 1];

        if (nameTok?.kind === "ident") {
          packageName = nameTok.value;
          i += 2;
          continue;
        }
      }

      if (tok.kind === "ident" && tok.value === "import") {
        const next = tokens[i + 1];

        if (next?.value === "(") {
          const closeP = findMatchingDelimiter(tokens, i + 1, "(", ")");
          let cur = i + 2;

          while (cur < closeP) {
            const ct = tokens[cur];

            if (ct?.kind === "string") {
              recordImport(null, ct.value, makeSpan(filePath, tokens, cur, cur));
              cur += 1;
            } else if (
              (ct?.kind === "ident" || ct?.value === ".") &&
              tokens[cur + 1]?.kind === "string"
            ) {
              recordImport(
                ct.value,
                tokens[cur + 1]!.value,
                makeSpan(filePath, tokens, cur, cur + 1),
              );
              cur += 2;
            } else {
              cur += 1;
            }
          }

          i = closeP + 1;
          continue;
        }

        if (next?.kind === "string") {
          recordImport(null, next.value, makeSpan(filePath, tokens, i, i + 1));
          i += 2;
          continue;
        }

        if ((next?.kind === "ident" || next?.value === ".") && tokens[i + 2]?.kind === "string") {
          recordImport(next.value, tokens[i + 2]!.value, makeSpan(filePath, tokens, i, i + 2));
          i += 3;
          continue;
        }
      }

      // `type Name struct { ... }` or `type Name interface { ... }`
      if (tok.kind === "ident" && tok.value === "type") {
        const nameTok = tokens[i + 1];
        const kindTok = tokens[i + 2];

        if (
          nameTok?.kind === "ident" &&
          (kindTok?.value === "struct" || kindTok?.value === "interface")
        ) {
          const symKind: SymbolKind = kindTok.value === "struct" ? "struct" : "interface";
          const symId = makeUniqueId(makeSymbolId(filePath, nameTok.value), seenSymbolIds);
          const openB = tokens[i + 3]?.value === "{" ? i + 3 : -1;
          const endIdx = openB !== -1 ? findMatchingDelimiter(tokens, openB, "{", "}") : i + 2;
          const span = makeSpan(filePath, tokens, i, endIdx);
          const exported = isGoExported(nameTok.value);

          typeSymbolIds.set(nameTok.value, symId);
          localByName.set(nameTok.value, symId);

          drafts.push({
            id: symId,
            moduleId,
            name: nameTok.value,
            qualifiedName: nameTok.value,
            kind: symKind,
            exported,
            parentSymbolId: null,
            receiverType: null,
            parameters: [],
            returnType: null,
            span,
            bodyStart: -1,
            bodyEnd: -1,
          });

          if (exported) {
            exports.push({
              name: nameTok.value,
              localName: nameTok.value,
              symbolId: symId,
              kind: "named",
              fromSpecifier: null,
              span,
            });
          }

          i = endIdx + 1;
          continue;
        }
      }

      // `func (r *Recv) Name(params) ret { ... }` or `func Name(params) ret { ... }`
      if (tok.kind === "ident" && tok.value === "func") {
        let cur = i + 1;
        let receiverType: string | null = null;

        if (tokens[cur]?.value === "(") {
          const closeRecv = findMatchingDelimiter(tokens, cur, "(", ")");
          receiverType = extractReceiverType(tokens, cur, closeRecv);
          cur = closeRecv + 1;
        }

        const nameTok = tokens[cur];

        if (nameTok?.kind === "ident") {
          cur += 1;

          // Optional Go generic type params `[T any]`
          if (tokens[cur]?.value === "[") {
            cur = findMatchingDelimiter(tokens, cur, "[", "]") + 1;
          }

          if (tokens[cur]?.value === "(") {
            const closeParams = findMatchingDelimiter(tokens, cur, "(", ")");
            const parameters = parseGoParams(tokens, cur, closeParams);
            let openBrace = closeParams + 1;

            while (openBrace < tokens.length && tokens[openBrace]?.value !== "{") {
              const curVal = tokens[openBrace]?.value;

              if (
                curVal === ";" ||
                curVal === "func" ||
                curVal === "type" ||
                curVal === "var" ||
                curVal === "const"
              ) {
                openBrace = -1;
                break;
              }

              // Skip inline `struct{...}` or `interface{...}` return types without mistaking their `{` for the func body
              if (
                (curVal === "struct" || curVal === "interface") &&
                tokens[openBrace + 1]?.value === "{"
              ) {
                openBrace = findMatchingDelimiter(tokens, openBrace + 1, "{", "}") + 1;
                continue;
              }

              openBrace += 1;
            }

            if (openBrace !== -1 && tokens[openBrace]?.value === "{") {
              const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}");
              const returnType = sliceTokensText(tokens, closeParams + 1, openBrace) || null;

              const qualifiedName =
                receiverType === null ? nameTok.value : `${receiverType}.${nameTok.value}`;

              const symId = makeUniqueId(makeSymbolId(filePath, qualifiedName), seenSymbolIds);
              const span = makeSpan(filePath, tokens, i, closeBrace);
              const exported = isGoExported(nameTok.value);

              if (receiverType !== null) {
                const map = typeMethods.get(receiverType) ?? new Map<string, string>();
                map.set(nameTok.value, symId);
                typeMethods.set(receiverType, map);
              } else {
                localByName.set(nameTok.value, symId);
              }

              drafts.push({
                id: symId,
                moduleId,
                name: nameTok.value,
                qualifiedName,
                kind: receiverType === null ? "function" : "method",
                exported,
                parentSymbolId:
                  receiverType === null ? null : (typeSymbolIds.get(receiverType) ?? null),
                receiverType,
                parameters,
                returnType,
                span,
                bodyStart: openBrace + 1,
                bodyEnd: closeBrace,
              });

              if (exported) {
                exports.push({
                  name: qualifiedName,
                  localName: qualifiedName,
                  symbolId: symId,
                  kind: "named",
                  fromSpecifier: null,
                  span,
                });
              }

              i = closeBrace + 1;
              continue;
            }
          }
        }
      }

      i += 1;
    }

    parsedFiles.push({
      path: filePath,
      moduleId,
      packageName,
      directory,
      lineCount,
      tokens,
      imports,
      importedDirs,
      exports,
      drafts,
      localByName,
      typeMethods,
    });
  }

  // Build package-level lookup for same-package and cross-package symbol calls
  const packageSymbols = new Map<string, Map<string, { id: string; moduleId: string }>>();

  for (const pf of parsedFiles) {
    const pkgMap =
      packageSymbols.get(pf.directory) ?? new Map<string, { id: string; moduleId: string }>();

    for (const draft of pf.drafts) {
      if (draft.receiverType === null) {
        pkgMap.set(draft.name, { id: draft.id, moduleId: pf.moduleId });
      }
    }

    packageSymbols.set(pf.directory, pkgMap);
  }

  const modules: ModuleNode[] = [];
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const callEdgeDedup = new Set<string>();

  for (const pf of parsedFiles) {
    const aliasToDir = new Map<string, string>();

    for (const imp of pf.importedDirs) {
      const targets = resolveImportToFiles(imp.importPath);

      if (targets[0] !== undefined) {
        aliasToDir.set(imp.alias, getDirectory(targets[0]));
      }
    }

    const pkgMap = packageSymbols.get(pf.directory);

    for (const draft of pf.drafts) {
      if (draft.bodyStart === -1 || draft.bodyEnd === -1) {
        symbols.push({
          id: draft.id,
          moduleId: pf.moduleId,
          name: draft.name,
          qualifiedName: draft.qualifiedName,
          kind: draft.kind,
          exported: draft.exported,
          isDefaultExport: false,
          isAsync: false,
          parentSymbolId: draft.parentSymbolId,
          parameters: draft.parameters,
          returnType: draft.returnType,
          span: draft.span,
          hasControlFlow: false,
          cfg: null,
        });
        continue;
      }

      const resolveCall = (
        tokens: readonly SourceToken[],
        start: number,
        end: number,
      ): ResolvedBraceCall => {
        let best: SimpleCallRef | null = null;
        let isGoCall = false;

        for (let k = start; k < end; k += 1) {
          const tok = tokens[k]!;

          if (tok.kind === "ident" && tok.value === "go") {
            isGoCall = true;
            continue;
          }

          if (tok.kind === "ident" && tokens[k + 1]?.value === "(") {
            const prev = k > start ? tokens[k - 1] : null;
            const prevPrev = k > start + 1 ? tokens[k - 2] : null;
            let targetId: string | null = null;
            let targetModId: string | null = null;
            let callName = tok.value;

            if (prev?.value === "." && prevPrev?.kind === "ident") {
              callName = `${prevPrev.value}.${tok.value}`;
              const importedDir = aliasToDir.get(prevPrev.value);

              if (importedDir !== undefined) {
                const hit = packageSymbols.get(importedDir)?.get(tok.value);

                if (hit !== undefined) {
                  targetId = hit.id;
                  targetModId = hit.moduleId;
                }
              } else if (draft.receiverType !== null) {
                const ownMethod = pf.typeMethods.get(draft.receiverType)?.get(tok.value);

                if (ownMethod !== undefined) {
                  targetId = ownMethod;
                  targetModId = pf.moduleId;
                }
              }
            } else {
              const hit = pkgMap?.get(tok.value);

              if (hit !== undefined) {
                targetId = hit.id;
                targetModId = hit.moduleId;
              }
            }

            if (targetId !== null && targetModId !== null && targetId !== draft.id) {
              const edgeId = makeCallEdgeId(draft.id, targetId, tok.line, callName);

              if (!callEdgeDedup.has(edgeId)) {
                callEdgeDedup.add(edgeId);
                callEdges.push({
                  id: edgeId,
                  fromSymbolId: draft.id,
                  toSymbolId: targetId,
                  fromModuleId: pf.moduleId,
                  toModuleId: targetModId,
                  callSiteName: callName,
                  isCrossFile: targetModId !== pf.moduleId,
                  isAsync: isGoCall,
                  line: tok.line,
                });
              }

              if (best === null) best = { symbolId: targetId, name: callName };
            } else if (best === null) {
              best = { symbolId: null, name: callName };
            }
          }
        }

        return { call: best, isAwait: isGoCall };
      };

      const stmts = parseBraceStatements(pf.tokens, draft.bodyStart, draft.bodyEnd, {
        filePath: pf.path,
        switchKeywords: ["switch", "select"],
        loopKeywords: ["for"],
        tryKeywords: [],
        catchKeywords: [],
        throwKeywords: ["panic"],
        awaitKeywords: ["go"],
        resolveCall,
      });

      const cfg = buildGenericCfg({
        symbolId: draft.id,
        qualifiedName: draft.qualifiedName,
        parameters: draft.parameters,
        statements: stmts,
        span: draft.span,
      });

      symbols.push({
        id: draft.id,
        moduleId: pf.moduleId,
        name: draft.name,
        qualifiedName: draft.qualifiedName,
        kind: draft.kind,
        exported: draft.exported,
        isDefaultExport: false,
        isAsync: false,
        parentSymbolId: draft.parentSymbolId,
        parameters: draft.parameters,
        returnType: draft.returnType,
        span: draft.span,
        hasControlFlow: true,
        cfg,
      });
    }

    modules.push({
      id: pf.moduleId,
      path: pf.path,
      directory: pf.directory,
      name: getBaseName(pf.path),
      language: "go",
      lineCount: pf.lineCount,
      imports: pf.imports,
      exports: pf.exports,
      symbolIds: pf.drafts.map((d) => d.id),
    });
  }

  return {
    language: "go",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    diagnostics,
  };
}
