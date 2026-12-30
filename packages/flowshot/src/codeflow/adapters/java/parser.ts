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

interface JavaSymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly parentSymbolId: string | null;
  readonly ownerType: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
}

interface ParsedJavaFile {
  readonly path: string;
  readonly moduleId: string;
  readonly packageName: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: readonly ModuleImport[];
  readonly exports: readonly ModuleExport[];
  readonly drafts: readonly JavaSymbolDraft[];
  readonly typeMethods: ReadonlyMap<string, ReadonlyMap<string, string>>;
}

const JAVA_TYPE_KEYWORDS = new Set(["class", "interface", "enum", "record"]);

const JAVA_MODIFIERS = new Set([
  "public",
  "protected",
  "private",
  "static",
  "final",
  "abstract",
  "synchronized",
  "native",
  "default",
  "sealed",
  "non",
]);

const JAVA_CONTROL_KEYWORDS = new Set(["if", "for", "while", "switch", "catch", "synchronized"]);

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

  return {
    file,
    startLine,
    startCol,
    endLine: Math.max(startLine, last?.line ?? startLine),
    endCol: (last?.col ?? startCol) + (last?.value.length ?? 0),
  };
};

const parseJavaParams = (
  tokens: readonly SourceToken[],
  openParen: number,
  closeParen: number,
): string[] => {
  const raw = sliceTokensText(tokens, openParen + 1, closeParen);

  if (raw === "") return [];

  return raw
    .split(",")
    .map((p) => p.trim())
    .filter((p) => p !== "");
};

/**
 * Deterministic Java analyzer extracting packages, imports, classes/interfaces/records/enums,
 * constructors & methods, call graphs, and statement-level CFGs.
 */
export function analyzeJavaFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const sortedFiles = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const pathByClassName = new Map<string, string>();

  for (const file of sortedFiles) {
    const base = getBaseName(file.path).replace(/\.java$/i, "");
    pathByClassName.set(base, file.path);
  }

  const parsedFiles: ParsedJavaFile[] = [];
  const diagnostics: AnalyzerDiagnostic[] = [];
  const moduleEdges: ModuleEdge[] = [];
  const moduleEdgeDedup = new Set<string>();

  for (const file of sortedFiles) {
    const filePath = file.path;
    const moduleId = makeModuleId(filePath);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    const tokens = lexBraceLanguage(file.content, {
      lineComments: ["//"],
      blockComments: true,
      tripleQuoteStrings: true,
    });

    let packageName = "";
    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: JavaSymbolDraft[] = [];
    const typeMethods = new Map<string, Map<string, string>>();
    const seenSymbolIds = new Map<string, number>();

    let i = 0;

    while (i < tokens.length) {
      const tok = tokens[i];

      if (tok === undefined || tok.kind === "eof") break;

      if (tok.kind === "ident" && tok.value === "package") {
        let end = i + 1;

        while (end < tokens.length && tokens[end]?.value !== ";") end += 1;
        packageName = sliceTokensText(tokens, i + 1, end);
        i = end + 1;
        continue;
      }

      if (tok.kind === "ident" && tok.value === "import") {
        let cur = i + 1;

        if (tokens[cur]?.value === "static") cur += 1;
        let end = cur;

        while (end < tokens.length && tokens[end]?.value !== ";") end += 1;
        const spec = sliceTokensText(tokens, cur, end);
        const simple = spec.split(".").at(-1) ?? spec;
        const targetPath = pathByClassName.get(simple) ?? null;
        const resolvedModuleId = targetPath === null ? null : makeModuleId(targetPath);
        const span = makeSpan(filePath, tokens, i, end);

        imports.push({
          specifier: spec,
          resolvedModuleId,
          isExternal: targetPath === null,
          isTypeOnly: false,
          specifiers: [{ imported: simple, local: simple, kind: "named", isTypeOnly: false }],
          span,
        });

        if (targetPath !== null && targetPath !== filePath && resolvedModuleId !== null) {
          const edgeId = makeModuleEdgeId(moduleId, resolvedModuleId, "import");

          if (!moduleEdgeDedup.has(edgeId)) {
            moduleEdgeDedup.add(edgeId);
            moduleEdges.push({
              id: edgeId,
              fromModuleId: moduleId,
              toModuleId: resolvedModuleId,
              kind: "import",
              specifiers: [simple],
              line: span.startLine,
            });
          }
        }

        i = end + 1;
        continue;
      }

      // Skip annotations
      if (tok.kind === "punct" && tok.value === "@") {
        i += 1;

        if (tokens[i]?.kind === "ident") i += 1;

        if (tokens[i]?.value === "(") i = findMatchingDelimiter(tokens, i, "(", ")") + 1;
        continue;
      }

      // Type declarations (`class`, `interface`, `enum`, `record`)
      if (tok.kind === "ident" && JAVA_TYPE_KEYWORDS.has(tok.value)) {
        const nameTok = tokens[i + 1];

        if (nameTok?.kind === "ident") {
          const typeName = nameTok.value;
          let modIdx = i - 1;
          let isPublic = false;

          while (modIdx >= 0) {
            const prevTok = tokens[modIdx]!;

            if (
              (prevTok.kind === "ident" && JAVA_MODIFIERS.has(prevTok.value)) ||
              prevTok.value === "-"
            ) {
              if (prevTok.value === "public") isPublic = true;
              modIdx -= 1;
              continue;
            }

            if (prevTok.value === ")") {
              let depth = 1;
              modIdx -= 1;

              while (modIdx >= 0 && depth > 0) {
                if (tokens[modIdx]?.value === ")") depth += 1;
                else if (tokens[modIdx]?.value === "(") depth -= 1;
                modIdx -= 1;
              }

              continue;
            }

            if (
              (prevTok.kind === "ident" && modIdx > 0 && tokens[modIdx - 1]?.value === "@") ||
              prevTok.value === "@"
            ) {
              modIdx -= 1;
              continue;
            }

            break;
          }

          const symKind: SymbolKind =
            tok.value === "interface" ? "interface" : tok.value === "enum" ? "enum" : "class";

          const typeId = makeUniqueId(makeSymbolId(filePath, typeName), seenSymbolIds);
          let openBrace = i + 2;

          while (openBrace < tokens.length && tokens[openBrace]?.value !== "{") openBrace += 1;

          const closeBrace =
            openBrace < tokens.length ? findMatchingDelimiter(tokens, openBrace, "{", "}") : i + 1;

          const typeSpan = makeSpan(filePath, tokens, i, closeBrace);

          drafts.push({
            id: typeId,
            moduleId,
            name: typeName,
            qualifiedName: typeName,
            kind: symKind,
            exported: isPublic,
            parentSymbolId: null,
            ownerType: null,
            parameters: [],
            returnType: null,
            span: typeSpan,
            bodyStart: -1,
            bodyEnd: -1,
          });

          if (isPublic) {
            exports.push({
              name: typeName,
              localName: typeName,
              symbolId: typeId,
              kind: "named",
              fromSpecifier: null,
              span: typeSpan,
            });
          }

          // Parse methods & constructors inside class body
          const methodMap = typeMethods.get(typeName) ?? new Map<string, string>();
          let m = openBrace + 1;

          while (m < closeBrace) {
            const mt = tokens[m];

            if (mt === undefined) break;

            if (mt.value === "@") {
              m += 1;

              if (tokens[m]?.kind === "ident") m += 1;

              if (tokens[m]?.value === "(") m = findMatchingDelimiter(tokens, m, "(", ")") + 1;
              continue;
            }

            if (
              mt.kind === "ident" &&
              !JAVA_CONTROL_KEYWORDS.has(mt.value) &&
              tokens[m - 1]?.value !== "new" &&
              tokens[m + 1]?.value === "("
            ) {
              const closeP = findMatchingDelimiter(tokens, m + 1, "(", ")", closeBrace);
              let afterP = closeP + 1;

              // Optional `throws ...`
              if (tokens[afterP]?.value === "throws") {
                while (
                  afterP < closeBrace &&
                  tokens[afterP]?.value !== "{" &&
                  tokens[afterP]?.value !== ";"
                ) {
                  afterP += 1;
                }
              }

              if (tokens[afterP]?.value === "{") {
                const bodyClose = findMatchingDelimiter(tokens, afterP, "{", "}", closeBrace);
                let declStart = m;
                let hasAssignInHeader = false;
                let headerParenDepth = 0;

                while (
                  declStart > openBrace + 1 &&
                  tokens[declStart - 1]?.value !== ";" &&
                  tokens[declStart - 1]?.value !== "}" &&
                  tokens[declStart - 1]?.value !== "{"
                ) {
                  const prevVal = tokens[declStart - 1]?.value;

                  if (prevVal === ")") headerParenDepth += 1;
                  else if (prevVal === "(") headerParenDepth = Math.max(0, headerParenDepth - 1);
                  else if (prevVal === "=" && headerParenDepth === 0) hasAssignInHeader = true;
                  declStart -= 1;
                }

                if (hasAssignInHeader) {
                  m = bodyClose + 1;
                  continue;
                }

                const isCtor = mt.value === typeName;
                const qualified = `${typeName}.${mt.value}`;
                const mId = makeUniqueId(makeSymbolId(filePath, qualified), seenSymbolIds);

                const headerText = sliceTokensText(tokens, declStart, m);
                const exported = /\b(public|protected)\b/.test(headerText);

                const returnType = isCtor
                  ? null
                  : headerText
                      .split(/\s+/)
                      .filter((w) => !JAVA_MODIFIERS.has(w) && !w.startsWith("@"))
                      .join(" ") || null;

                methodMap.set(mt.value, mId);

                drafts.push({
                  id: mId,
                  moduleId,
                  name: mt.value,
                  qualifiedName: qualified,
                  kind: isCtor ? "constructor" : "method",
                  exported,
                  parentSymbolId: typeId,
                  ownerType: typeName,
                  parameters: parseJavaParams(tokens, m + 1, closeP),
                  returnType,
                  span: makeSpan(filePath, tokens, declStart, bodyClose),
                  bodyStart: afterP + 1,
                  bodyEnd: bodyClose,
                });
                m = bodyClose + 1;
                continue;
              }
            }

            if (mt.value === "{") {
              m = findMatchingDelimiter(tokens, m, "{", "}") + 1;
              continue;
            }

            m += 1;
          }

          typeMethods.set(typeName, methodMap);
          i = closeBrace + 1;
          continue;
        }
      }

      i += 1;
    }

    parsedFiles.push({
      path: filePath,
      moduleId,
      packageName,
      lineCount,
      tokens,
      imports,
      exports,
      drafts,
      typeMethods,
    });
  }

  const methodByNameGlobal = new Map<string, { id: string; moduleId: string }>();

  for (const pf of parsedFiles) {
    for (const draft of pf.drafts) {
      if (draft.kind === "method" && !methodByNameGlobal.has(draft.name)) {
        methodByNameGlobal.set(draft.name, { id: draft.id, moduleId: pf.moduleId });
      }
    }
  }

  const modules: ModuleNode[] = [];
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const callEdgeDedup = new Set<string>();

  for (const pf of parsedFiles) {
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

        for (let k = start; k < end; k += 1) {
          const tok = tokens[k]!;

          if (
            tok.kind === "ident" &&
            !JAVA_CONTROL_KEYWORDS.has(tok.value) &&
            tokens[k + 1]?.value === "("
          ) {
            const ownHit =
              draft.ownerType === null
                ? undefined
                : pf.typeMethods.get(draft.ownerType)?.get(tok.value);

            const globalHit = methodByNameGlobal.get(tok.value);
            const targetId = ownHit ?? globalHit?.id ?? null;
            const targetModId = ownHit !== undefined ? pf.moduleId : (globalHit?.moduleId ?? null);

            if (targetId !== null && targetModId !== null && targetId !== draft.id) {
              const edgeId = makeCallEdgeId(draft.id, targetId, tok.line, tok.value);

              if (!callEdgeDedup.has(edgeId)) {
                callEdgeDedup.add(edgeId);
                callEdges.push({
                  id: edgeId,
                  fromSymbolId: draft.id,
                  toSymbolId: targetId,
                  fromModuleId: pf.moduleId,
                  toModuleId: targetModId,
                  callSiteName: tok.value,
                  isCrossFile: targetModId !== pf.moduleId,
                  isAsync: false,
                  line: tok.line,
                });
              }

              if (best === null) best = { symbolId: targetId, name: tok.value };
            } else if (best === null) {
              best = { symbolId: null, name: tok.value };
            }
          }
        }

        return { call: best, isAwait: false };
      };

      const stmts = parseBraceStatements(pf.tokens, draft.bodyStart, draft.bodyEnd, {
        filePath: pf.path,
        switchKeywords: ["switch"],
        loopKeywords: ["for", "while"],
        tryKeywords: ["try"],
        catchKeywords: ["catch"],
        throwKeywords: ["throw"],
        awaitKeywords: [],
        allowBracelessControl: true,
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
      directory: getDirectory(pf.path),
      name: getBaseName(pf.path),
      language: "java",
      lineCount: pf.lineCount,
      imports: pf.imports,
      exports: pf.exports,
      symbolIds: pf.drafts.map((d) => d.id),
    });
  }

  return {
    language: "java",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    diagnostics,
  };
}
