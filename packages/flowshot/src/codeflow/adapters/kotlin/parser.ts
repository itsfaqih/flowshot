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

interface KotlinSymbolDraft {
  readonly id: string;
  readonly componentId: string | null;
  readonly moduleId: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isAsync: boolean;
  readonly isComposable: boolean;
  readonly parentSymbolId: string | null;
  readonly ownerType: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
  readonly exprStart: number;
  readonly exprEnd: number;
}

interface ParsedKotlinFile {
  readonly path: string;
  readonly moduleId: string;
  readonly packageName: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: readonly ModuleImport[];
  readonly exports: readonly ModuleExport[];
  readonly drafts: readonly KotlinSymbolDraft[];
  readonly typeMethods: ReadonlyMap<string, ReadonlyMap<string, string>>;
}

const KOTLIN_TYPE_KEYWORDS = new Set(["class", "interface", "object"]);

const COMPOSE_HOOKS = new Set([
  "remember",
  "rememberSaveable",
  "mutableStateOf",
  "derivedStateOf",
  "LaunchedEffect",
  "DisposableEffect",
  "SideEffect",
  "collectAsState",
  "collectAsStateWithLifecycle",
]);

const COMPOSE_IGNORED_CALLS = new Set([
  "Column",
  "Row",
  "Box",
  "Text",
  "Spacer",
  "Surface",
  "Scaffold",
  "Button",
  "Icon",
  "Image",
  "Card",
  "Modifier",
  "PaddingValues",
  "LazyColumn",
  "LazyRow",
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

const parseKotlinParams = (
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
 * Deterministic Kotlin + Jetpack Compose analyzer extracting packages, imports,
 * classes/objects/interfaces, functions & `suspend fun`s, call edges, CFGs,
 * and `@Composable` UI component trees.
 */
export function analyzeKotlinFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const sortedFiles = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const pathBySymbolHint = new Map<string, string>();

  for (const file of sortedFiles) {
    const stem = getBaseName(file.path).replace(/\.kts?$/i, "");
    pathBySymbolHint.set(stem, file.path);
  }

  const parsedFiles: ParsedKotlinFile[] = [];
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
      tripleQuoteNoEscape: true,
    });

    let packageName = "";
    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: KotlinSymbolDraft[] = [];
    const typeMethods = new Map<string, Map<string, string>>();
    const seenSymbolIds = new Map<string, number>();
    const seenComponentIds = new Map<string, number>();

    const parseFunctionAt = (
      funIdx: number,
      endLimit: number,
      ownerType: string | null,
      parentSymbolId: string | null,
      isComposable: boolean,
      isSuspend: boolean,
      isPrivate: boolean,
    ): number => {
      let cur = funIdx + 1;

      // Optional nested generic `<T : Comparable<T>>`
      if (tokens[cur]?.value === "<") {
        cur = skipAngleBrackets(tokens, cur, endLimit);
      }

      // Optional extension receiver `Type.name` or `Type<A>.name`
      let receiverType: string | null = null;
      let nameTok = tokens[cur];

      if (nameTok?.kind === "ident") {
        let probe = cur + 1;

        if (tokens[probe]?.value === "<") {
          probe = skipAngleBrackets(tokens, probe, endLimit);
        }

        if (tokens[probe]?.value === "?") probe += 1;

        if (tokens[probe]?.value === "." && tokens[probe + 1]?.kind === "ident") {
          receiverType = nameTok.value;
          cur = probe + 1;
          nameTok = tokens[cur];
        }
      }

      if (nameTok?.kind !== "ident") return funIdx + 1;
      cur += 1;

      if (tokens[cur]?.value !== "(") return cur;
      const closeP = findMatchingDelimiter(tokens, cur, "(", ")", endLimit);
      const parameters = parseKotlinParams(tokens, cur, closeP);
      let afterP = closeP + 1;

      while (
        afterP < endLimit &&
        tokens[afterP]?.value !== "{" &&
        tokens[afterP]?.value !== "=" &&
        tokens[afterP]?.line === tokens[closeP]?.line
      ) {
        afterP += 1;
      }

      // Scan onto next line if `{` or `=` starts on following line
      if (tokens[afterP]?.value !== "{" && tokens[afterP]?.value !== "=") {
        let probe = afterP;

        while (probe < endLimit && tokens[probe]?.value !== "{" && tokens[probe]?.value !== "=") {
          if (
            tokens[probe]?.value === "fun" ||
            tokens[probe]?.value === "class" ||
            tokens[probe]?.value === "interface" ||
            tokens[probe]?.value === "object" ||
            tokens[probe]?.value === "@"
          ) {
            probe = endLimit;
            break;
          }

          probe += 1;
        }

        if (probe < endLimit && (tokens[probe]?.value === "{" || tokens[probe]?.value === "=")) {
          afterP = probe;
        }
      }

      const returnType =
        sliceTokensText(tokens, closeP + 1, afterP)
          .replace(/^:/, "")
          .trim() || null;

      let bodyStart = -1;
      let bodyEnd = -1;
      let exprStart = -1;
      let exprEnd = -1;
      let endIdx = afterP;

      if (tokens[afterP]?.value === "{") {
        const closeB = findMatchingDelimiter(tokens, afterP, "{", "}", endLimit);
        bodyStart = afterP + 1;
        bodyEnd = closeB;
        endIdx = closeB;
      } else if (tokens[afterP]?.value === "=") {
        exprStart = afterP + 1;
        let scanExpr = exprStart;
        let parenDepth = 0;
        let bracketDepth = 0;
        let braceDepth = 0;
        const eqLine = tokens[afterP]?.line ?? 1;

        while (scanExpr < endLimit) {
          const et = tokens[scanExpr]!;

          if (et.kind === "eof") break;

          if (et.value === "(") parenDepth += 1;
          else if (et.value === ")") parenDepth = Math.max(0, parenDepth - 1);
          else if (et.value === "[") bracketDepth += 1;
          else if (et.value === "]") bracketDepth = Math.max(0, bracketDepth - 1);
          else if (et.value === "{") braceDepth += 1;
          else if (et.value === "}") {
            if (braceDepth === 0) break;
            braceDepth -= 1;
          }

          const nextTok = tokens[scanExpr + 1];

          if (
            parenDepth === 0 &&
            bracketDepth === 0 &&
            braceDepth === 0 &&
            nextTok !== undefined &&
            nextTok.line > et.line &&
            et.line >= eqLine &&
            et.value !== "=" &&
            et.value !== "." &&
            et.value !== "+" &&
            et.value !== "-" &&
            nextTok.value !== "." &&
            nextTok.value !== "{"
          ) {
            scanExpr += 1;
            break;
          }

          scanExpr += 1;
        }

        exprEnd = scanExpr;
        endIdx = Math.max(afterP, scanExpr - 1);
      } else {
        endIdx = Math.max(closeP, afterP - 1);
      }

      const qualified =
        ownerType !== null
          ? `${ownerType}.${nameTok.value}`
          : receiverType !== null
            ? `${receiverType}.${nameTok.value}`
            : nameTok.value;

      const symId = makeUniqueId(makeSymbolId(filePath, qualified), seenSymbolIds);

      const componentId = isComposable
        ? makeUniqueId(makeComponentId(filePath, nameTok.value), seenComponentIds)
        : null;

      const span = makeSpan(filePath, tokens, funIdx, endIdx);
      const exported = !isPrivate;

      const kind: SymbolKind = isComposable
        ? "component"
        : ownerType === null
          ? "function"
          : "method";

      if (ownerType !== null) {
        const m = typeMethods.get(ownerType) ?? new Map<string, string>();
        m.set(nameTok.value, symId);
        typeMethods.set(ownerType, m);
      }

      drafts.push({
        id: symId,
        componentId,
        moduleId,
        name: nameTok.value,
        qualifiedName: qualified,
        kind,
        exported,
        isAsync: isSuspend,
        isComposable,
        parentSymbolId,
        ownerType,
        parameters,
        returnType,
        span,
        bodyStart,
        bodyEnd,
        exprStart,
        exprEnd,
      });

      if (exported && ownerType === null) {
        exports.push({
          name: nameTok.value,
          localName: nameTok.value,
          symbolId: symId,
          kind: "named",
          fromSpecifier: null,
          span,
        });
      }

      return endIdx + 1;
    };

    let i = 0;
    let pendingComposable = false;
    let pendingSuspend = false;
    let pendingPrivate = false;

    while (i < tokens.length) {
      const tok = tokens[i];

      if (tok === undefined || tok.kind === "eof") break;

      if (tok.kind === "ident" && tok.value === "package") {
        const lineNum = tok.line;
        let end = i + 1;

        while (end < tokens.length && tokens[end]?.line === lineNum && tokens[end]?.value !== ";") {
          end += 1;
        }

        packageName = sliceTokensText(tokens, i + 1, end);
        i = end;
        continue;
      }

      if (tok.kind === "ident" && tok.value === "import") {
        const lineNum = tok.line;
        let end = i + 1;

        while (end < tokens.length && tokens[end]?.line === lineNum && tokens[end]?.value !== ";") {
          end += 1;
        }

        const spec = sliceTokensText(tokens, i + 1, end);
        const simple = spec.split(".").at(-1) ?? spec;
        const targetPath = pathBySymbolHint.get(simple) ?? null;
        const resolvedModuleId = targetPath === null ? null : makeModuleId(targetPath);
        const span = makeSpan(filePath, tokens, i, end - 1);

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

        i = end;
        continue;
      }

      if (tok.value === "@") {
        const annName = tokens[i + 1]?.value ?? "";

        if (annName === "Composable") pendingComposable = true;
        i += 2;

        if (tokens[i]?.value === "(") i = findMatchingDelimiter(tokens, i, "(", ")") + 1;
        continue;
      }

      if (tok.kind === "ident" && tok.value === "suspend") {
        pendingSuspend = true;
        i += 1;
        continue;
      }

      if (tok.kind === "ident" && (tok.value === "private" || tok.value === "internal")) {
        pendingPrivate = true;
        i += 1;
        continue;
      }

      if (tok.kind === "ident" && tok.value === "fun") {
        i = parseFunctionAt(
          i,
          tokens.length,
          null,
          null,
          pendingComposable,
          pendingSuspend,
          pendingPrivate,
        );
        pendingComposable = false;
        pendingSuspend = false;
        pendingPrivate = false;
        continue;
      }

      if (tok.kind === "ident" && KOTLIN_TYPE_KEYWORDS.has(tok.value)) {
        const nameTok = tokens[i + 1];

        if (nameTok?.kind === "ident") {
          const typeName = nameTok.value;
          const isEnum = i > 0 && tokens[i - 1]?.value === "enum";

          const symKind: SymbolKind =
            tok.value === "interface" ? "interface" : isEnum ? "enum" : "class";

          const typeId = makeUniqueId(makeSymbolId(filePath, typeName), seenSymbolIds);
          let scan = i + 2;

          // Optional generic `<T>` on class/interface
          if (tokens[scan]?.value === "<") {
            scan = skipAngleBrackets(tokens, scan, tokens.length);
          }

          // Optional primary constructor (may span multiple lines) and modifiers like `private constructor(...)`
          let ctorModScan = scan;

          while (
            ctorModScan < tokens.length &&
            tokens[ctorModScan]?.kind === "ident" &&
            (tokens[ctorModScan]?.value === "private" ||
              tokens[ctorModScan]?.value === "internal" ||
              tokens[ctorModScan]?.value === "protected" ||
              tokens[ctorModScan]?.value === "public" ||
              tokens[ctorModScan]?.value === "constructor")
          ) {
            ctorModScan += 1;
          }

          if (tokens[ctorModScan]?.value === "(") {
            scan = findMatchingDelimiter(tokens, ctorModScan, "(", ")") + 1;
          }

          // Optional `: SuperType(...), Interface` clause (may span multiple lines)
          if (tokens[scan]?.value === ":") {
            scan += 1;

            while (scan < tokens.length) {
              const st = tokens[scan]!;

              if (st.kind === "eof" || st.value === "{") break;

              if (st.value === "(") {
                scan = findMatchingDelimiter(tokens, scan, "(", ")") + 1;
                continue;
              }

              if (st.value === "<") {
                scan = skipAngleBrackets(tokens, scan, tokens.length);
                continue;
              }

              const prevTok = tokens[scan - 1];

              if (
                prevTok !== undefined &&
                st.line > prevTok.line &&
                prevTok.value !== ":" &&
                prevTok.value !== "," &&
                st.value !== ","
              ) {
                break;
              }

              scan += 1;
            }
          }

          const hasBody = tokens[scan]?.value === "{";

          const closeB = hasBody
            ? findMatchingDelimiter(tokens, scan, "{", "}")
            : Math.max(i + 1, scan - 1);

          const span = makeSpan(filePath, tokens, i, closeB);
          const exported = !pendingPrivate;

          drafts.push({
            id: typeId,
            componentId: null,
            moduleId,
            name: typeName,
            qualifiedName: typeName,
            kind: symKind,
            exported,
            isAsync: false,
            isComposable: false,
            parentSymbolId: null,
            ownerType: null,
            parameters: [],
            returnType: null,
            span,
            bodyStart: -1,
            bodyEnd: -1,
            exprStart: -1,
            exprEnd: -1,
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

          if (hasBody) {
            let m = scan + 1;
            let mComp = false;
            let mSusp = false;
            let mPriv = false;

            while (m < closeB) {
              const mt = tokens[m];

              if (mt === undefined) break;

              if (mt.value === "@") {
                if (tokens[m + 1]?.value === "Composable") mComp = true;
                m += 2;

                if (tokens[m]?.value === "(")
                  m = findMatchingDelimiter(tokens, m, "(", ")", closeB) + 1;
                continue;
              }

              if (mt.value === "suspend") {
                mSusp = true;
                m += 1;
                continue;
              }

              if (mt.value === "private" || mt.value === "internal") {
                mPriv = true;
                m += 1;
                continue;
              }

              if (mt.value === "fun") {
                m = parseFunctionAt(m, closeB, typeName, typeId, mComp, mSusp, mPriv);
                mComp = false;
                mSusp = false;
                mPriv = false;
                continue;
              }

              m += 1;
            }
          }

          pendingComposable = false;
          pendingSuspend = false;
          pendingPrivate = false;
          i = hasBody ? closeB + 1 : Math.max(i + 2, scan);
          continue;
        }
      }

      if (tok.value === "{" || tok.value === ";") {
        pendingComposable = false;
        pendingSuspend = false;
        pendingPrivate = false;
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

  const funcByNameGlobal = new Map<string, { id: string; moduleId: string }>();
  const composableByName = new Map<string, { id: string; moduleId: string }>();

  for (const pf of parsedFiles) {
    for (const draft of pf.drafts) {
      if (!funcByNameGlobal.has(draft.name)) {
        funcByNameGlobal.set(draft.name, { id: draft.id, moduleId: pf.moduleId });
      }

      if (draft.isComposable && draft.componentId !== null && !composableByName.has(draft.name)) {
        composableByName.set(draft.name, { id: draft.componentId, moduleId: pf.moduleId });
      }
    }
  }

  const modules: ModuleNode[] = [];
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const components: ComponentNode[] = [];
  const componentEdges: ComponentEdge[] = [];
  const callEdgeDedup = new Set<string>();
  const compEdgeDedup = new Set<string>();

  const emitComposeComponent = (
    pf: ParsedKotlinFile,
    draft: KotlinSymbolDraft,
    scanStart: number,
    scanEnd: number,
  ): void => {
    const cmpId = draft.componentId ?? makeComponentId(pf.path, draft.name);
    const hooks = new Set<string>();
    const renderNodes: ComponentRenderNode[] = [];
    const renderEdges: ComponentRenderEdge[] = [];
    const rootRenderId = makeComponentRenderNodeId(cmpId, 0, "root");

    renderNodes.push({
      id: rootRenderId,
      kind: "root",
      label: `@Composable ${draft.name}`,
      targetComponentId: cmpId,
      targetComponentName: draft.name,
      detail: null,
      span: draft.span,
    });

    if (scanStart >= 0 && scanEnd > scanStart) {
      for (let k = scanStart; k < scanEnd; k += 1) {
        const tok = pf.tokens[k]!;

        if (tok.kind === "ident" && COMPOSE_HOOKS.has(tok.value)) {
          hooks.add(tok.value);
        }

        if (
          tok.kind === "ident" &&
          /^[A-Z][A-Za-z0-9_]*$/.test(tok.value) &&
          !COMPOSE_IGNORED_CALLS.has(tok.value) &&
          (pf.tokens[k + 1]?.value === "(" || pf.tokens[k + 1]?.value === "{")
        ) {
          const targetCmp = composableByName.get(tok.value) ?? null;
          const targetCmpId = targetCmp?.id ?? null;

          if (targetCmpId === cmpId) continue;
          const childNodeId = makeComponentRenderNodeId(cmpId, renderNodes.length, "child");

          renderNodes.push({
            id: childNodeId,
            kind: "child",
            label: `<${tok.value} />`,
            targetComponentId: targetCmpId,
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

          const edgeId = makeComponentEdgeId(cmpId, targetCmpId ?? tok.value, tok.line, "direct");

          if (!compEdgeDedup.has(edgeId)) {
            compEdgeDedup.add(edgeId);
            componentEdges.push({
              id: edgeId,
              fromComponentId: cmpId,
              toComponentId: targetCmpId,
              toComponentName: tok.value,
              kind: "direct",
              condition: null,
              propsPassed: [],
              line: tok.line,
              isExternal: targetCmpId === null,
            });
          }

          // Synthesize same-package cross-file ModuleEdge so Lean 4 change-impact tracks Compose dependencies
          if (targetCmp !== null && targetCmp.moduleId !== pf.moduleId) {
            const mEdgeId = makeModuleEdgeId(pf.moduleId, targetCmp.moduleId, "import");

            if (!moduleEdgeDedup.has(mEdgeId)) {
              moduleEdgeDedup.add(mEdgeId);
              moduleEdges.push({
                id: mEdgeId,
                fromModuleId: pf.moduleId,
                toModuleId: targetCmp.moduleId,
                kind: "import",
                specifiers: [tok.value],
                line: tok.line,
              });
            }
          }
        }
      }
    }

    components.push({
      id: cmpId,
      moduleId: pf.moduleId,
      name: draft.name,
      framework: "compose",
      props: draft.parameters.map((p) => p.split(":")[0]?.trim() ?? p),
      emits: [],
      slots: [],
      hooks: [...hooks].sort(compareStrings),
      symbolId: draft.id,
      exported: draft.exported,
      isDefaultExport: false,
      span: draft.span,
      renderNodes,
      renderEdges,
    });
  };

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

        if (draft.isComposable) {
          emitComposeComponent(pf, draft, draft.exprStart, draft.exprEnd);
        }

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

          if (tok.kind === "ident" && tokens[k + 1]?.value === "(") {
            const ownHit =
              draft.ownerType === null
                ? undefined
                : pf.typeMethods.get(draft.ownerType)?.get(tok.value);

            const globalHit = funcByNameGlobal.get(tok.value);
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
                  isAsync: draft.isAsync,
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
        switchKeywords: ["when"],
        loopKeywords: ["for", "while"],
        tryKeywords: ["try"],
        catchKeywords: ["catch"],
        throwKeywords: ["throw"],
        awaitKeywords: ["await"],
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
        isAsync: draft.isAsync,
        parentSymbolId: draft.parentSymbolId,
        parameters: draft.parameters,
        returnType: draft.returnType,
        span: draft.span,
        hasControlFlow: true,
        cfg,
      });

      // Extract Jetpack Compose UI component node & rendered child composables
      if (draft.isComposable) {
        emitComposeComponent(pf, draft, draft.bodyStart, draft.bodyEnd);
      }
    }

    modules.push({
      id: pf.moduleId,
      path: pf.path,
      directory: getDirectory(pf.path),
      name: getBaseName(pf.path),
      language: "kotlin",
      lineCount: pf.lineCount,
      imports: pf.imports,
      exports: pf.exports,
      symbolIds: pf.drafts.map((d) => d.id),
    });
  }

  return {
    language: "kotlin",
    languages: components.length > 0 ? ["kotlin", "compose"] : ["kotlin"],
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    diagnostics,
  };
}
