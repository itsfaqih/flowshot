import type { LanguageAnalysisResult } from "../../core/adapter.ts";
import {
  compareStrings,
  getBaseName,
  getDirectory,
  makeCallEdgeId,
  makeComponentEdgeId,
  makeComponentId,
  makeComponentRenderNodeId,
  makeModuleEdgeId,
  makeModuleId,
  makeSymbolId,
  normalizePath,
} from "../../core/id.ts";
import type {
  AnalyzerDiagnostic,
  CallEdge,
  ComponentEdge,
  ComponentNode,
  ComponentRenderEdge,
  ComponentRenderNode,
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
  skipAngleBrackets,
  sliceTokensText,
  type SourceToken,
} from "../shared/brace-scanner.ts";
import { buildGenericCfg, type SimpleCallRef } from "../shared/cfg-builder.ts";

interface SwiftSymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isAsync: boolean;
  readonly parentSymbolId: string | null;
  readonly ownerType: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
}

interface SwiftViewDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly symbolId: string;
  readonly exported: boolean;
  readonly props: readonly string[];
  readonly hooks: readonly string[];
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
}

interface ParsedSwiftFile {
  readonly path: string;
  readonly moduleId: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: readonly ModuleImport[];
  readonly exports: readonly ModuleExport[];
  readonly drafts: readonly SwiftSymbolDraft[];
  readonly views: readonly SwiftViewDraft[];
  readonly typeMethods: ReadonlyMap<string, ReadonlyMap<string, string>>;
}

const SWIFT_TYPE_KEYWORDS = new Set(["struct", "class", "enum", "protocol", "actor"]);

const SWIFTUI_HOOK_ATTRS = new Set([
  "State",
  "Binding",
  "ObservedObject",
  "StateObject",
  "Environment",
  "EnvironmentObject",
  "FocusState",
  "AppStorage",
  "Bindable",
]);

const SWIFTUI_PRIMITIVES = new Set([
  "VStack",
  "HStack",
  "ZStack",
  "LazyVStack",
  "LazyHStack",
  "Text",
  "Image",
  "Button",
  "Spacer",
  "Divider",
  "List",
  "ScrollView",
  "NavigationStack",
  "NavigationView",
  "NavigationLink",
  "Group",
  "Section",
  "Form",
  "ForEach",
  "Color",
  "Rectangle",
  "RoundedRectangle",
  "Circle",
  "Capsule",
  "ProgressView",
  "TextField",
  "SecureField",
  "Toggle",
  "Picker",
  "Label",
  "EmptyView",
  "GeometryReader",
  "AsyncImage",
]);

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

const parseSwiftParams = (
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
 * Deterministic Swift + SwiftUI analyzer extracting imports, structs/classes/actors/enums/protocols,
 * functions & initializers, call graphs, statement-level CFGs, and SwiftUI `View` component trees.
 */
export function analyzeSwiftFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const sortedFiles = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const parsedFiles: ParsedSwiftFile[] = [];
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
      nestedBlockComments: true,
      tripleQuoteStrings: true,
    });

    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: SwiftSymbolDraft[] = [];
    const views: SwiftViewDraft[] = [];
    const typeMethods = new Map<string, Map<string, string>>();
    const seenSymbolIds = new Map<string, number>();
    const seenComponentIds = new Map<string, number>();
    const typeIdsByName = new Map<string, string>();

    const parseSwiftFuncAt = (
      funcIdx: number,
      endLimit: number,
      ownerType: string | null,
      parentSymbolId: string | null,
      isPrivate: boolean,
    ): number => {
      const isInit = tokens[funcIdx]?.value === "init";
      let cur = isInit ? funcIdx + 1 : funcIdx + 1;
      const funcName = isInit ? "init" : (tokens[cur]?.value ?? "");

      if (!isInit) {
        if (tokens[cur]?.kind !== "ident") return funcIdx + 1;
        cur += 1;
      }

      if (tokens[cur]?.value === "?") cur += 1;

      if (tokens[cur]?.value === "<") {
        cur = skipAngleBrackets(tokens, cur, endLimit);
      }

      if (tokens[cur]?.value !== "(") return cur;
      const closeP = findMatchingDelimiter(tokens, cur, "(", ")", endLimit);
      const parameters = parseSwiftParams(tokens, cur, closeP);
      let openBrace = closeP + 1;
      let isAsync = false;

      while (openBrace < endLimit && tokens[openBrace]?.value !== "{") {
        if (tokens[openBrace]?.value === "async") isAsync = true;

        if (
          tokens[openBrace]?.value === "func" ||
          tokens[openBrace]?.value === "var" ||
          tokens[openBrace]?.value === "let"
        ) {
          openBrace = -1;
          break;
        }

        openBrace += 1;
      }

      if (openBrace === -1 || tokens[openBrace]?.value !== "{") return closeP + 1;
      const closeB = findMatchingDelimiter(tokens, openBrace, "{", "}", endLimit);

      const returnType =
        sliceTokensText(tokens, closeP + 1, openBrace)
          .replace(/\b(async|throws|rethrows)\b/g, "")
          .replace(/^->/, "")
          .trim() || null;

      const qualified = ownerType === null ? funcName : `${ownerType}.${funcName}`;
      const symId = makeUniqueId(makeSymbolId(filePath, qualified), seenSymbolIds);
      const span = makeSpan(filePath, tokens, funcIdx, closeB);
      const exported = !isPrivate;

      if (ownerType !== null) {
        const m = typeMethods.get(ownerType) ?? new Map<string, string>();
        m.set(funcName, symId);
        typeMethods.set(ownerType, m);
      }

      drafts.push({
        id: symId,
        moduleId,
        name: funcName,
        qualifiedName: qualified,
        kind: isInit ? "constructor" : ownerType === null ? "function" : "method",
        exported,
        isAsync,
        parentSymbolId,
        ownerType,
        parameters,
        returnType,
        span,
        bodyStart: openBrace + 1,
        bodyEnd: closeB,
      });

      if (exported && ownerType === null) {
        exports.push({
          name: funcName,
          localName: funcName,
          symbolId: symId,
          kind: "named",
          fromSpecifier: null,
          span,
        });
      }

      return closeB + 1;
    };

    let i = 0;
    let pendingPrivate = false;

    while (i < tokens.length) {
      const tok = tokens[i];

      if (tok === undefined || tok.kind === "eof") break;

      if (tok.kind === "ident" && tok.value === "import") {
        const modTok = tokens[i + 1];

        if (modTok?.kind === "ident") {
          const span = makeSpan(filePath, tokens, i, i + 1);
          imports.push({
            specifier: modTok.value,
            resolvedModuleId: null,
            isExternal: true,
            isTypeOnly: false,
            specifiers: [
              { imported: modTok.value, local: modTok.value, kind: "namespace", isTypeOnly: false },
            ],
            span,
          });
          i += 2;
          continue;
        }
      }

      if (tok.kind === "ident" && (tok.value === "private" || tok.value === "fileprivate")) {
        pendingPrivate = true;
        i += 1;
        continue;
      }

      if (tok.kind === "ident" && tok.value === "func") {
        i = parseSwiftFuncAt(i, tokens.length, null, null, pendingPrivate);
        pendingPrivate = false;
        continue;
      }

      if (
        tok.kind === "ident" &&
        (SWIFT_TYPE_KEYWORDS.has(tok.value) || tok.value === "extension")
      ) {
        const nameTok = tokens[i + 1];

        if (nameTok?.kind === "ident") {
          const typeName = nameTok.value;
          let openBrace = i + 2;

          while (openBrace < tokens.length && tokens[openBrace]?.value !== "{") openBrace += 1;

          if (openBrace >= tokens.length) {
            i += 2;
            continue;
          }

          const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}");
          const headerText = sliceTokensText(tokens, i + 2, openBrace);

          const isSwiftUiView = tok.value === "struct" && /:\s*[^={]*\bView\b/.test(headerText);

          const symKind: SymbolKind = isSwiftUiView
            ? "component"
            : tok.value === "protocol"
              ? "interface"
              : tok.value === "enum"
                ? "enum"
                : tok.value === "struct"
                  ? "struct"
                  : "class";

          const typeId =
            tok.value === "extension"
              ? (typeIdsByName.get(typeName) ?? null)
              : makeUniqueId(makeSymbolId(filePath, typeName), seenSymbolIds);

          const span = makeSpan(filePath, tokens, i, closeBrace);
          const exported = !pendingPrivate;

          if (tok.value !== "extension" && typeId !== null) {
            typeIdsByName.set(typeName, typeId);
            drafts.push({
              id: typeId,
              moduleId,
              name: typeName,
              qualifiedName: typeName,
              kind: symKind,
              exported,
              isAsync: false,
              parentSymbolId: null,
              ownerType: null,
              parameters: [],
              returnType: null,
              span,
              bodyStart: -1,
              bodyEnd: -1,
            });

            if (exported) {
              exports.push({
                name: typeName,
                localName: typeName,
                symbolId: typeId,
                kind: "named",
                fromSpecifier: null,
                span,
              });
            }
          }

          const viewProps: string[] = [];
          const viewHooks = new Set<string>();
          let viewBodyStart = -1;
          let viewBodyEnd = -1;

          let m = openBrace + 1;
          let mPrivate = false;
          let lastAttr = "";

          while (m < closeBrace) {
            const mt = tokens[m];

            if (mt === undefined) break;

            if (mt.value === "@") {
              lastAttr = tokens[m + 1]?.value ?? "";

              if (SWIFTUI_HOOK_ATTRS.has(lastAttr)) viewHooks.add(`@${lastAttr}`);
              m += 2;

              if (tokens[m]?.value === "(") m = findMatchingDelimiter(tokens, m, "(", ")") + 1;
              continue;
            }

            if (mt.value === "private" || mt.value === "fileprivate") {
              mPrivate = true;
              m += 1;
              continue;
            }

            if (mt.value === "func" || mt.value === "init") {
              m = parseSwiftFuncAt(m, closeBrace, typeName, typeId, mPrivate);
              mPrivate = false;
              lastAttr = "";
              continue;
            }

            // Detect SwiftUI `var body: some View { ... }` and stored properties
            if (isSwiftUiView && (mt.value === "var" || mt.value === "let")) {
              const propTok = tokens[m + 1];

              if (propTok?.kind === "ident") {
                if (propTok.value === "body") {
                  let bOpen = m + 2;

                  while (bOpen < closeBrace && tokens[bOpen]?.value !== "{") bOpen += 1;

                  if (bOpen < closeBrace && tokens[bOpen]?.value === "{") {
                    const bClose = findMatchingDelimiter(tokens, bOpen, "{", "}");
                    viewBodyStart = bOpen + 1;
                    viewBodyEnd = bClose;
                    m = bClose + 1;
                    mPrivate = false;
                    lastAttr = "";
                    continue;
                  }
                } else if (!mPrivate && !SWIFTUI_HOOK_ATTRS.has(lastAttr)) {
                  viewProps.push(propTok.value);
                }
              }

              mPrivate = false;
              lastAttr = "";
            }

            if (mt.value === "{") {
              m = findMatchingDelimiter(tokens, m, "{", "}") + 1;
              continue;
            }

            m += 1;
          }

          if (isSwiftUiView && typeId !== null) {
            views.push({
              id: makeUniqueId(makeComponentId(filePath, typeName), seenComponentIds),
              moduleId,
              filePath,
              name: typeName,
              symbolId: typeId,
              exported,
              props: viewProps,
              hooks: [...viewHooks].sort(compareStrings),
              span,
              bodyStart: viewBodyStart,
              bodyEnd: viewBodyEnd,
            });
          }

          pendingPrivate = false;
          i = closeBrace + 1;
          continue;
        }
      }

      i += 1;
    }

    parsedFiles.push({
      path: filePath,
      moduleId,
      lineCount,
      tokens,
      imports,
      exports,
      drafts,
      views,
      typeMethods,
    });
  }

  const symbolByNameGlobal = new Map<string, { id: string; moduleId: string }>();
  const viewByName = new Map<string, { id: string; moduleId: string }>();

  for (const pf of parsedFiles) {
    for (const draft of pf.drafts) {
      if (
        (draft.kind === "function" || draft.kind === "method") &&
        draft.name !== "init" &&
        !symbolByNameGlobal.has(draft.name)
      ) {
        symbolByNameGlobal.set(draft.name, { id: draft.id, moduleId: pf.moduleId });
      }
    }

    for (const v of pf.views) {
      viewByName.set(v.name, { id: v.id, moduleId: pf.moduleId });
    }
  }

  const modules: ModuleNode[] = [];
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const components: ComponentNode[] = [];
  const componentEdges: ComponentEdge[] = [];
  const callEdgeDedup = new Set<string>();
  const compEdgeDedup = new Set<string>();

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
          isAsync: draft.isAsync,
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
        let hasAwait = false;

        for (let k = start; k < end; k += 1) {
          const tok = tokens[k]!;

          if (tok.kind === "ident" && tok.value === "await") {
            hasAwait = true;
            continue;
          }

          if (tok.kind === "ident" && tokens[k + 1]?.value === "(") {
            const ownHit =
              draft.ownerType === null
                ? undefined
                : pf.typeMethods.get(draft.ownerType)?.get(tok.value);

            const globalHit = symbolByNameGlobal.get(tok.value);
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
                  isAsync: hasAwait,
                  line: tok.line,
                });
              }

              if (best === null) best = { symbolId: targetId, name: tok.value };
            } else if (best === null) {
              best = { symbolId: null, name: tok.value };
            }
          }
        }

        return { call: best, isAwait: hasAwait };
      };

      const stmts = parseBraceStatements(pf.tokens, draft.bodyStart, draft.bodyEnd, {
        filePath: pf.path,
        switchKeywords: ["switch"],
        loopKeywords: ["for", "while", "repeat"],
        tryKeywords: ["do"],
        catchKeywords: ["catch"],
        throwKeywords: ["throw"],
        awaitKeywords: ["await"],
        guardKeyword: "guard",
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
        isAsync: draft.isAsync,
        parentSymbolId: draft.parentSymbolId,
        parameters: draft.parameters,
        returnType: draft.returnType,
        span: draft.span,
        hasControlFlow: true,
        cfg,
      });
    }

    // Build SwiftUI component trees and synthesize cross-file module edges between SwiftUI views
    for (const view of pf.views) {
      const renderNodes: ComponentRenderNode[] = [];
      const renderEdges: ComponentRenderEdge[] = [];
      const rootRenderId = makeComponentRenderNodeId(view.id, 0, "root");

      renderNodes.push({
        id: rootRenderId,
        kind: "root",
        label: `View ${view.name}`,
        targetComponentId: view.id,
        targetComponentName: view.name,
        detail: null,
        span: view.span,
      });

      if (view.bodyStart !== -1 && view.bodyEnd !== -1) {
        for (let k = view.bodyStart; k < view.bodyEnd; k += 1) {
          const tok = pf.tokens[k]!;

          if (
            tok.kind === "ident" &&
            /^[A-Z][A-Za-z0-9_]*$/.test(tok.value) &&
            !SWIFTUI_PRIMITIVES.has(tok.value) &&
            pf.tokens[k + 1]?.value === "("
          ) {
            const targetView = viewByName.get(tok.value);

            if (targetView?.id === view.id) continue;

            if (targetView !== undefined && targetView.moduleId !== pf.moduleId) {
              const mEdgeId = makeModuleEdgeId(pf.moduleId, targetView.moduleId, "import");

              if (!moduleEdgeDedup.has(mEdgeId)) {
                moduleEdgeDedup.add(mEdgeId);
                moduleEdges.push({
                  id: mEdgeId,
                  fromModuleId: pf.moduleId,
                  toModuleId: targetView.moduleId,
                  kind: "import",
                  specifiers: [tok.value],
                  line: tok.line,
                });
              }
            }

            if (targetView !== undefined) {
              const childNodeId = makeComponentRenderNodeId(view.id, renderNodes.length, "child");

              renderNodes.push({
                id: childNodeId,
                kind: "child",
                label: `<${tok.value} />`,
                targetComponentId: targetView.id,
                targetComponentName: tok.value,
                detail: null,
                span: makeSpan(pf.path, pf.tokens, k, k),
              });
              renderEdges.push({
                id: `cre:${rootRenderId}->${childNodeId}:${renderEdges.length}`,
                from: rootRenderId,
                to: childNodeId,
                label: null,
                style: "solid",
              });

              const cEdgeId = makeComponentEdgeId(view.id, targetView.id, tok.line, "direct");

              if (!compEdgeDedup.has(cEdgeId)) {
                compEdgeDedup.add(cEdgeId);
                componentEdges.push({
                  id: cEdgeId,
                  fromComponentId: view.id,
                  toComponentId: targetView.id,
                  toComponentName: tok.value,
                  kind: "direct",
                  condition: null,
                  propsPassed: [],
                  line: tok.line,
                  isExternal: false,
                });
              }
            }
          }
        }
      }

      components.push({
        id: view.id,
        moduleId: pf.moduleId,
        name: view.name,
        framework: "swiftui",
        props: view.props,
        emits: [],
        slots: [],
        hooks: view.hooks,
        symbolId: view.symbolId,
        exported: view.exported,
        isDefaultExport: false,
        span: view.span,
        renderNodes,
        renderEdges,
      });
    }

    modules.push({
      id: pf.moduleId,
      path: pf.path,
      directory: getDirectory(pf.path),
      name: getBaseName(pf.path),
      language: "swift",
      lineCount: pf.lineCount,
      imports: pf.imports,
      exports: pf.exports,
      symbolIds: pf.drafts.map((d) => d.id),
    });
  }

  return {
    language: "swift",
    languages: components.length > 0 ? ["swift", "swiftui"] : ["swift"],
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    diagnostics,
  };
}
