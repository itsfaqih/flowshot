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
  ImportSpecifier,
  ModuleEdge,
  ModuleExport,
  ModuleImport,
  ModuleNode,
  SourceSpan,
  SymbolKind,
  SymbolNode,
  VirtualFile,
} from "../../core/ir.ts";
import {
  findMatchingDelimiter,
  lexBraceLanguage,
  sliceTokensText,
  type SourceToken,
} from "../shared/brace-scanner.ts";
import { buildGenericCfg, type GenericStmt, type SimpleCallRef } from "../shared/cfg-builder.ts";

interface PhpSymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly parentSymbolId: string | null;
  readonly parameters: readonly string[];
  readonly paramTypes: ReadonlyMap<string, string>;
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number; // exclusive inside { ... }
}

interface PhpFileContext {
  readonly path: string;
  readonly moduleId: string;
  readonly namespaceName: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: ModuleImport[];
  readonly exports: ModuleExport[];
  readonly drafts: PhpSymbolDraft[];
  readonly localByName: Map<string, string>;
  readonly classMethods: Map<string, Map<string, string>>;
  readonly classFieldTypes: Map<string, Map<string, string>>;
  readonly useAliasToFqn: Map<string, string>;
}

function makeSpan(filePath: string, startLine: number, endLine: number): SourceSpan {
  return {
    file: filePath,
    startLine,
    startCol: 1,
    endLine: Math.max(startLine, endLine),
    endCol: 1,
  };
}

function stripPhpTagsPreserveLines(content: string): string {
  // Keep line numbers identical while blanking out `<?php`, `<?=`, `?>`
  return content.replace(/<\?(?:php|=)?|\?>/gi, (m) => " ".repeat(m.length));
}

interface PhpParamsResult {
  readonly labels: string[];
  readonly types: Map<string, string>;
}

interface PhpNameMatch {
  readonly name: string;
  readonly next: number;
}

interface PhpIfChainResult {
  readonly stmt: GenericStmt;
  readonly next: number;
}

function parsePhpParams(
  tokens: readonly SourceToken[],
  start: number,
  end: number,
): PhpParamsResult {
  const labels: string[] = [];
  const types = new Map<string, string>();
  let depth = 0;
  let segStart = start;

  const flush = (segEnd: number) => {
    const raw = sliceTokensText(tokens, segStart, segEnd);

    if (!raw) return;
    labels.push(raw);

    // Find type hint right before $varName
    for (let i = segStart; i < segEnd; i += 1) {
      const tok = tokens[i]!;

      if (tok.kind === "ident" && tok.value.startsWith("$")) {
        const varName = tok.value;

        // Look back for type identifier
        for (let k = i - 1; k >= segStart; k -= 1) {
          const prev = tokens[k]!;

          if (
            prev.kind === "ident" &&
            !["public", "protected", "private", "readonly"].includes(prev.value.toLowerCase())
          ) {
            types.set(varName, prev.value);
            break;
          }
        }

        break;
      }
    }
  };

  for (let i = start; i < end; i += 1) {
    const t = tokens[i]!;

    if (t.value === "(" || t.value === "[") depth += 1;
    else if (t.value === ")" || t.value === "]") depth -= 1;
    else if (t.value === "," && depth === 0) {
      flush(i);
      segStart = i + 1;
    }
  }

  flush(end);

  return { labels, types };
}

function resolvePhpRelativeFile(
  fromFilePath: string,
  spec: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  const cleaned = spec.replace(/^['"]|['"]$/g, "").replace(/^\.\//, "");
  const dir = getDirectory(fromFilePath);
  const candidates = [dir === "." ? cleaned : `${dir}/${cleaned}`, cleaned, `src/${cleaned}`];

  for (const c of candidates) {
    const norm = normalizePath(c);

    if (knownPaths.has(norm)) return norm;
  }

  return null;
}

const PHP_KEYWORDS = new Set([
  "if",
  "elseif",
  "else",
  "switch",
  "match",
  "for",
  "foreach",
  "while",
  "do",
  "try",
  "catch",
  "finally",
  "return",
  "throw",
  "echo",
  "print",
  "isset",
  "empty",
  "unset",
  "array",
  "list",
  "fn",
  "function",
  "require",
  "require_once",
  "include",
  "include_once",
  "sprintf",
  "count",
  "array_map",
  "array_filter",
  "json_encode",
  "json_decode",
]);

export function analyzePhpFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const canonical = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonical) fileByPath.set(f.path, f);
  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const contexts = new Map<string, PhpFileContext>();
  const contextByModuleId = new Map<string, PhpFileContext>();
  // Map FQN (e.g. App\Services\TaxCalculator) and short class name -> { moduleId, symbolId }
  const fqnToSymbol = new Map<string, { readonly moduleId: string; readonly symbolId: string }>();

  // Pass 1: Parse files, namespaces, uses, requires, classes, functions
  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath)!;
    const moduleId = makeModuleId(filePath);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    const tokens = lexBraceLanguage(stripPhpTagsPreserveLines(file.content), {
      lineComments: ["//"],
      blockComments: true,
      allowHashComment: true,
      dollarIdent: true,
      singleQuoteStrings: true,
    });

    let namespaceName = "";
    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: PhpSymbolDraft[] = [];
    const localByName = new Map<string, string>();
    const classMethods = new Map<string, Map<string, string>>();
    const classFieldTypes = new Map<string, Map<string, string>>();
    const useAliasToFqn = new Map<string, string>();

    const parseQualifiedName = (idx: number): PhpNameMatch => {
      const parts: string[] = [];
      let cur = idx;

      while (cur < tokens.length) {
        const t = tokens[cur]!;

        if (t.value === "\\") {
          cur += 1;
          continue;
        }

        if (t.kind === "ident") {
          parts.push(t.value);
          cur += 1;

          if (tokens[cur]?.value === "\\") {
            cur += 1;
            continue;
          }
        }

        break;
      }

      return { name: parts.join("\\"), next: cur };
    };

    const parseClassBody = (classDraft: PhpSymbolDraft, openBrace: number, closeBrace: number) => {
      const methods = classMethods.get(classDraft.id) ?? new Map<string, string>();
      const fields = classFieldTypes.get(classDraft.id) ?? new Map<string, string>();
      classMethods.set(classDraft.id, methods);
      classFieldTypes.set(classDraft.id, fields);

      let i = openBrace + 1;
      let visibility: "public" | "protected" | "private" = "public";

      while (i < closeBrace) {
        const tok = tokens[i]!;
        const lower = tok.value.toLowerCase();

        if (lower === "public" || lower === "protected" || lower === "private") {
          visibility = lower;
          i += 1;
          continue;
        }

        if (
          lower === "static" ||
          lower === "final" ||
          lower === "abstract" ||
          lower === "readonly"
        ) {
          i += 1;
          continue;
        }

        // Skip PHP 8 attributes #[...]
        if (tok.value === "#" && tokens[i + 1]?.value === "[") {
          i = findMatchingDelimiter(tokens, i + 1, "[", "]") + 1;
          continue;
        }

        if (lower === "function" && tokens[i + 1]?.kind === "ident") {
          const fnName = tokens[i + 1]!.value;
          const startLine = tok.line;
          let cur = i + 2;
          let params: string[] = [];
          let paramTypes = new Map<string, string>();

          if (tokens[cur]?.value === "(") {
            const closeParen = findMatchingDelimiter(tokens, cur, "(", ")");
            const parsed = parsePhpParams(tokens, cur + 1, closeParen);
            params = parsed.labels;
            paramTypes = parsed.types;

            // Promoted constructor properties (public TaxCalculator $tax)
            if (fnName === "__construct") {
              for (const [varName, typeName] of parsed.types) {
                fields.set(varName.replace(/^\$/, ""), typeName);
              }
            }

            cur = closeParen + 1;
          }

          let returnType: string | null = null;

          if (tokens[cur]?.value === ":") {
            cur += 1;
            const rtStart = cur;

            while (cur < closeBrace && tokens[cur]?.value !== "{" && tokens[cur]?.value !== ";") {
              cur += 1;
            }

            returnType = sliceTokensText(tokens, rtStart, cur) || null;
          }

          if (tokens[cur]?.value === "{") {
            const mClose = findMatchingDelimiter(tokens, cur, "{", "}");
            const qualifiedName = `${classDraft.name}.${fnName}`;
            const symId = makeSymbolId(filePath, qualifiedName);
            const kind: SymbolKind = fnName === "__construct" ? "constructor" : "method";
            drafts.push({
              id: symId,
              moduleId,
              filePath,
              name: fnName,
              qualifiedName,
              kind,
              exported: visibility === "public",
              parentSymbolId: classDraft.id,
              parameters: params,
              paramTypes,
              returnType,
              span: makeSpan(filePath, startLine, tokens[mClose]?.line ?? startLine),
              bodyStart: cur + 1,
              bodyEnd: mClose,
            });
            methods.set(fnName, symId);
            i = mClose + 1;
          } else {
            i = cur + 1;
          }

          visibility = "public";
          continue;
        }

        // Typed property: `private TaxCalculator $tax;`
        if (
          tok.kind === "ident" &&
          !tok.value.startsWith("$") &&
          tokens[i + 1]?.value.startsWith("$")
        ) {
          const propType = tok.value;
          const propName = tokens[i + 1]!.value.replace(/^\$/, "");
          fields.set(propName, propType);

          while (i < closeBrace && tokens[i]?.value !== ";") i += 1;
          i += 1;
          visibility = "public";
          continue;
        }

        i += 1;
      }
    };

    let i = 0;

    while (i < tokens.length && tokens[i]!.kind !== "eof") {
      const tok = tokens[i]!;
      const lower = tok.value.toLowerCase();

      // Skip attributes #[...]
      if (tok.value === "#" && tokens[i + 1]?.value === "[") {
        i = findMatchingDelimiter(tokens, i + 1, "[", "]") + 1;
        continue;
      }

      if (lower === "namespace") {
        const parsed = parseQualifiedName(i + 1);
        namespaceName = parsed.name;
        i = parsed.next;

        if (tokens[i]?.value === ";") i += 1;
        continue;
      }

      if (lower === "use") {
        const startLine = tok.line;
        const parsed = parseQualifiedName(i + 1);
        let cur = parsed.next;
        const baseName = parsed.name;
        const specifiers: ImportSpecifier[] = [];

        if (tokens[cur]?.value === "{") {
          const close = findMatchingDelimiter(tokens, cur, "{", "}");
          let k = cur + 1;

          while (k < close) {
            const sub = parseQualifiedName(k);

            if (!sub.name) {
              k += 1;
              continue;
            }

            k = sub.next;
            let local = sub.name.split("\\").pop() ?? sub.name;

            if (tokens[k]?.value.toLowerCase() === "as" && tokens[k + 1]?.kind === "ident") {
              local = tokens[k + 1]!.value;
              k += 2;
            }

            const fullFqn = baseName ? `${baseName}\\${sub.name}` : sub.name;
            useAliasToFqn.set(local, fullFqn);
            specifiers.push({ imported: fullFqn, local, kind: "named", isTypeOnly: false });

            if (tokens[k]?.value === ",") k += 1;
          }

          cur = close + 1;
        } else if (baseName) {
          let local = baseName.split("\\").pop() ?? baseName;

          if (tokens[cur]?.value.toLowerCase() === "as" && tokens[cur + 1]?.kind === "ident") {
            local = tokens[cur + 1]!.value;
            cur += 2;
          }

          useAliasToFqn.set(local, baseName);
          specifiers.push({ imported: baseName, local, kind: "named", isTypeOnly: false });
        }

        while (cur < tokens.length && tokens[cur]?.value !== ";") cur += 1;

        for (const spec of specifiers) {
          imports.push({
            specifier: spec.imported,
            resolvedModuleId: null, // resolved in Pass 2
            isExternal: true,
            isTypeOnly: false,
            specifiers: [spec],
            span: makeSpan(filePath, startLine, tokens[cur]?.line ?? startLine),
          });
        }

        i = cur + 1;
        continue;
      }

      if (
        lower === "require" ||
        lower === "require_once" ||
        lower === "include" ||
        lower === "include_once"
      ) {
        const startLine = tok.line;
        let cur = i + 1;
        let stringArg: string | null = null;

        while (cur < tokens.length && tokens[cur]?.value !== ";") {
          if (tokens[cur]!.kind === "string") {
            stringArg = tokens[cur]!.value.replace(/^['"]|['"]$/g, "");
          }

          cur += 1;
        }

        if (stringArg) {
          const resolved = resolvePhpRelativeFile(filePath, stringArg, knownPaths);
          imports.push({
            specifier: stringArg,
            resolvedModuleId: resolved ? makeModuleId(resolved) : null,
            isExternal: resolved === null,
            isTypeOnly: false,
            specifiers: [],
            span: makeSpan(filePath, startLine, tokens[cur]?.line ?? startLine),
          });
        }

        i = cur + 1;
        continue;
      }

      if (lower === "class" || lower === "interface" || lower === "trait" || lower === "enum") {
        const startLine = tok.line;
        const nameTok = tokens[i + 1];

        if (nameTok?.kind === "ident") {
          const name = nameTok.value;

          const kind: SymbolKind =
            lower === "interface"
              ? "interface"
              : lower === "trait"
                ? "trait"
                : lower === "enum"
                  ? "enum"
                  : "class";

          let cur = i + 2;

          while (cur < tokens.length && tokens[cur]?.value !== "{" && tokens[cur]?.kind !== "eof") {
            cur += 1;
          }

          if (tokens[cur]?.value === "{") {
            const closeBrace = findMatchingDelimiter(tokens, cur, "{", "}");
            const symId = makeSymbolId(filePath, name);

            const classDraft: PhpSymbolDraft = {
              id: symId,
              moduleId,
              filePath,
              name,
              qualifiedName: name,
              kind,
              exported: true,
              parentSymbolId: null,
              parameters: [],
              paramTypes: new Map(),
              returnType: null,
              span: makeSpan(filePath, startLine, tokens[closeBrace]?.line ?? startLine),
              bodyStart: cur + 1,
              bodyEnd: closeBrace,
            };

            drafts.push(classDraft);
            localByName.set(name, symId);
            const fqn = namespaceName ? `${namespaceName}\\${name}` : name;
            fqnToSymbol.set(fqn, { moduleId, symbolId: symId });
            fqnToSymbol.set(name, { moduleId, symbolId: symId });
            exports.push({
              name,
              localName: name,
              symbolId: symId,
              kind: "named",
              fromSpecifier: null,
              span: classDraft.span,
            });
            parseClassBody(classDraft, cur, closeBrace);
            i = closeBrace + 1;
            continue;
          }
        }
      }

      if (lower === "function" && tokens[i + 1]?.kind === "ident") {
        const startLine = tok.line;
        const fnName = tokens[i + 1]!.value;
        let cur = i + 2;
        let params: string[] = [];
        let paramTypes = new Map<string, string>();

        if (tokens[cur]?.value === "(") {
          const closeParen = findMatchingDelimiter(tokens, cur, "(", ")");
          const parsed = parsePhpParams(tokens, cur + 1, closeParen);
          params = parsed.labels;
          paramTypes = parsed.types;
          cur = closeParen + 1;
        }

        let returnType: string | null = null;

        if (tokens[cur]?.value === ":") {
          cur += 1;
          const rtStart = cur;

          while (cur < tokens.length && tokens[cur]?.value !== "{" && tokens[cur]?.value !== ";") {
            cur += 1;
          }

          returnType = sliceTokensText(tokens, rtStart, cur) || null;
        }

        if (tokens[cur]?.value === "{") {
          const closeBrace = findMatchingDelimiter(tokens, cur, "{", "}");
          const symId = makeSymbolId(filePath, fnName);
          drafts.push({
            id: symId,
            moduleId,
            filePath,
            name: fnName,
            qualifiedName: fnName,
            kind: "function",
            exported: true,
            parentSymbolId: null,
            parameters: params,
            paramTypes,
            returnType,
            span: makeSpan(filePath, startLine, tokens[closeBrace]?.line ?? startLine),
            bodyStart: cur + 1,
            bodyEnd: closeBrace,
          });
          localByName.set(fnName, symId);
          const fqn = namespaceName ? `${namespaceName}\\${fnName}` : fnName;
          fqnToSymbol.set(fqn, { moduleId, symbolId: symId });
          exports.push({
            name: fnName,
            localName: fnName,
            symbolId: symId,
            kind: "named",
            fromSpecifier: null,
            span: makeSpan(filePath, startLine, tokens[closeBrace]?.line ?? startLine),
          });
          i = closeBrace + 1;
          continue;
        }
      }

      i += 1;
    }

    const ctx: PhpFileContext = {
      path: filePath,
      moduleId,
      namespaceName,
      lineCount,
      tokens,
      imports,
      exports,
      drafts,
      localByName,
      classMethods,
      classFieldTypes,
      useAliasToFqn,
    };

    contexts.set(filePath, ctx);
    contextByModuleId.set(moduleId, ctx);
  }

  // Pass 2: Resolve `use` imports to workspace modules and build moduleEdges
  const moduleEdgeMap = new Map<string, ModuleEdge>();

  for (const ctx of contexts.values()) {
    for (let idx = 0; idx < ctx.imports.length; idx += 1) {
      const imp = ctx.imports[idx]!;
      let resolvedModId = imp.resolvedModuleId;

      if (!resolvedModId) {
        const hit =
          fqnToSymbol.get(imp.specifier) ??
          fqnToSymbol.get(imp.specifier.split("\\").pop() ?? imp.specifier);

        if (hit && hit.moduleId !== ctx.moduleId) {
          resolvedModId = hit.moduleId;
          ctx.imports[idx] = {
            ...imp,
            resolvedModuleId: resolvedModId,
            isExternal: false,
          };
        }
      }

      if (!resolvedModId || resolvedModId === ctx.moduleId) continue;
      const edgeId = makeModuleEdgeId(ctx.moduleId, resolvedModId, "import");
      const names = imp.specifiers.map((s) => s.local);
      const existing = moduleEdgeMap.get(edgeId);

      if (existing) {
        moduleEdgeMap.set(edgeId, {
          ...existing,
          specifiers: [...new Set([...existing.specifiers, ...names])].sort(compareStrings),
          line: Math.min(existing.line, imp.span.startLine),
        });
      } else {
        moduleEdgeMap.set(edgeId, {
          id: edgeId,
          fromModuleId: ctx.moduleId,
          toModuleId: resolvedModId,
          kind: "import",
          specifiers: [...new Set(names)].sort(compareStrings),
          line: imp.span.startLine,
        });
      }
    }
  }

  const draftById = new Map<string, PhpSymbolDraft>();

  for (const ctx of contexts.values()) {
    for (const d of ctx.drafts) draftById.set(d.id, d);
  }

  // Pass 3: Parse statement blocks into GenericStmt[] + resolve calls
  const symbols: SymbolNode[] = [];
  const callEdgeMap = new Map<string, CallEdge>();

  for (const filePath of sortedPaths) {
    const ctx = contexts.get(filePath)!;

    const resolveClassByName = (name: string): PhpSymbolDraft | null => {
      const localId = ctx.localByName.get(name);

      if (localId) return draftById.get(localId) ?? null;

      const fqn =
        ctx.useAliasToFqn.get(name) ?? (ctx.namespaceName ? `${ctx.namespaceName}\\${name}` : name);

      const hit = fqnToSymbol.get(fqn) ?? fqnToSymbol.get(name);

      return hit ? (draftById.get(hit.symbolId) ?? null) : null;
    };

    for (const draft of ctx.drafts) {
      if (
        draft.kind === "class" ||
        draft.kind === "interface" ||
        draft.kind === "trait" ||
        draft.kind === "enum"
      ) {
        symbols.push({
          id: draft.id,
          moduleId: draft.moduleId,
          name: draft.name,
          qualifiedName: draft.qualifiedName,
          kind: draft.kind,
          exported: draft.exported,
          isDefaultExport: false,
          isAsync: false,
          parentSymbolId: null,
          parameters: [],
          returnType: null,
          span: draft.span,
          hasControlFlow: false,
          cfg: null,
        });
        continue;
      }

      const localVarTypes = new Map<string, string>(draft.paramTypes);

      // Scan local `$x = new ClassName(...)` assignments
      for (let t = draft.bodyStart; t < draft.bodyEnd - 3; t += 1) {
        if (
          ctx.tokens[t]!.value.startsWith("$") &&
          ctx.tokens[t + 1]?.value === "=" &&
          ctx.tokens[t + 2]?.value.toLowerCase() === "new" &&
          ctx.tokens[t + 3]?.kind === "ident"
        ) {
          localVarTypes.set(ctx.tokens[t]!.value, ctx.tokens[t + 3]!.value);
        }
      }

      const recordCall = (targetId: string, line: number, displayName: string): SimpleCallRef => {
        const target = draftById.get(targetId);

        if (target && target.id !== draft.id) {
          const edgeId = makeCallEdgeId(draft.id, target.id, line, displayName);

          if (!callEdgeMap.has(edgeId)) {
            callEdgeMap.set(edgeId, {
              id: edgeId,
              fromSymbolId: draft.id,
              toSymbolId: target.id,
              fromModuleId: draft.moduleId,
              toModuleId: target.moduleId,
              callSiteName: displayName,
              isCrossFile: draft.moduleId !== target.moduleId,
              isAsync: false,
              line,
            });
          }
        }

        return { symbolId: target?.id ?? null, name: displayName };
      };

      const findCallInRange = (start: number, end: number): SimpleCallRef | null => {
        let best: SimpleCallRef | null = null;

        for (let i = start; i < end; i += 1) {
          const tok = ctx.tokens[i]!;
          const next = ctx.tokens[i + 1];

          // `new ClassName(...)`
          if (tok.value.toLowerCase() === "new" && next?.kind === "ident") {
            const cls = resolveClassByName(next.value);

            if (cls) {
              const clsCtx = contextByModuleId.get(cls.moduleId);
              const ctorId = clsCtx?.classMethods.get(cls.id)?.get("__construct") ?? cls.id;
              const ref = recordCall(ctorId, tok.line, `new ${next.value}`);

              if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            }

            continue;
          }

          // `$this->method(...)` or `$this->field->method(...)` or `$var->method(...)`
          if (
            (tok.value === "->" || tok.value === "?->") &&
            next?.kind === "ident" &&
            ctx.tokens[i + 2]?.value === "("
          ) {
            const methodName = next.value;
            const prev = ctx.tokens[i - 1];
            let resolvedId: string | null = null;
            let display = methodName;

            if (prev?.value === "$this" && draft.parentSymbolId) {
              resolvedId = ctx.classMethods.get(draft.parentSymbolId)?.get(methodName) ?? null;
              display = `$this->${methodName}`;
            } else if (
              prev?.kind === "ident" &&
              ctx.tokens[i - 2]?.value === "->" &&
              ctx.tokens[i - 3]?.value === "$this" &&
              draft.parentSymbolId
            ) {
              const fieldType = ctx.classFieldTypes.get(draft.parentSymbolId)?.get(prev.value);

              if (fieldType) {
                const cls = resolveClassByName(fieldType);

                if (cls) {
                  resolvedId =
                    contextByModuleId
                      .get(cls.moduleId)
                      ?.classMethods.get(cls.id)
                      ?.get(methodName) ?? null;
                }
              }

              display = `$this->${prev.value}->${methodName}`;
            } else if (prev?.value.startsWith("$")) {
              const varType = localVarTypes.get(prev.value);

              if (varType) {
                const cls = resolveClassByName(varType);

                if (cls) {
                  resolvedId =
                    contextByModuleId
                      .get(cls.moduleId)
                      ?.classMethods.get(cls.id)
                      ?.get(methodName) ?? null;
                }
              }

              display = `${prev.value}->${methodName}`;
            }

            const ref = resolvedId
              ? recordCall(resolvedId, next.line, display)
              : { symbolId: null, name: display };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            continue;
          }

          // `ClassName::method(...)` / `self::method(...)` / `static::method(...)`
          if (tok.value === "::" && next?.kind === "ident" && ctx.tokens[i + 2]?.value === "(") {
            const methodName = next.value;
            const prev = ctx.tokens[i - 1];
            let resolvedId: string | null = null;
            const clsName = prev?.value ?? "";

            if ((clsName === "self" || clsName === "static") && draft.parentSymbolId) {
              resolvedId = ctx.classMethods.get(draft.parentSymbolId)?.get(methodName) ?? null;
            } else if (clsName) {
              const cls = resolveClassByName(clsName);

              if (cls) {
                resolvedId =
                  contextByModuleId.get(cls.moduleId)?.classMethods.get(cls.id)?.get(methodName) ??
                  null;
              }
            }

            const display = `${clsName}::${methodName}`;

            const ref = resolvedId
              ? recordCall(resolvedId, next.line, display)
              : { symbolId: null, name: display };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            continue;
          }

          // Standalone function call `foo(...)`
          if (
            tok.kind === "ident" &&
            !tok.value.startsWith("$") &&
            next?.value === "(" &&
            ctx.tokens[i - 1]?.value !== "->" &&
            ctx.tokens[i - 1]?.value !== "?->" &&
            ctx.tokens[i - 1]?.value !== "::" &&
            ctx.tokens[i - 1]?.value.toLowerCase() !== "new" &&
            !PHP_KEYWORDS.has(tok.value.toLowerCase())
          ) {
            const fnDraft = resolveClassByName(tok.value);

            const ref = fnDraft
              ? recordCall(fnDraft.id, tok.line, tok.value)
              : { symbolId: null, name: tok.value };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
          }
        }

        return best;
      };

      const parseBlock = (start: number, end: number): GenericStmt[] => {
        const out: GenericStmt[] = [];
        let i = start;

        while (i < end) {
          const tok = ctx.tokens[i]!;
          const lower = tok.value.toLowerCase();

          if (tok.value === ";" || tok.kind === "eof") {
            i += 1;
            continue;
          }

          if (lower === "break") {
            const endStmt = findStmtEnd(ctx.tokens, i, end);
            out.push({
              kind: "break",
              span: makeSpan(filePath, tok.line, ctx.tokens[endStmt]?.line ?? tok.line),
            });
            i = endStmt + 1;
            continue;
          }

          if (lower === "continue") {
            const endStmt = findStmtEnd(ctx.tokens, i, end);
            out.push({
              kind: "continue",
              span: makeSpan(filePath, tok.line, ctx.tokens[endStmt]?.line ?? tok.line),
            });
            i = endStmt + 1;
            continue;
          }

          if (lower === "return") {
            const endStmt = findStmtEnd(ctx.tokens, i, end);
            const call = findCallInRange(i + 1, endStmt);
            out.push({
              kind: "return",
              label: sliceTokensText(ctx.tokens, i, endStmt),
              span: makeSpan(filePath, tok.line, ctx.tokens[endStmt]?.line ?? tok.line),
              call,
            });
            i = endStmt + 1;
            continue;
          }

          if (lower === "throw") {
            const endStmt = findStmtEnd(ctx.tokens, i, end);
            out.push({
              kind: "throw",
              label: sliceTokensText(ctx.tokens, i, endStmt),
              span: makeSpan(filePath, tok.line, ctx.tokens[endStmt]?.line ?? tok.line),
            });
            i = endStmt + 1;
            continue;
          }

          // if / elseif / else
          if (lower === "if" && ctx.tokens[i + 1]?.value === "(") {
            const parsed = parseIfChain(i, end);
            out.push(parsed.stmt);
            i = parsed.next;
            continue;
          }

          // switch
          if (lower === "switch" && ctx.tokens[i + 1]?.value === "(") {
            const closeP = findMatchingDelimiter(ctx.tokens, i + 1, "(", ")");
            const expr = sliceTokensText(ctx.tokens, i + 2, closeP);
            let cur = closeP + 1;

            if (ctx.tokens[cur]?.value === "{") {
              const closeB = findMatchingDelimiter(ctx.tokens, cur, "{", "}");
              const cases = parseSwitchCases(cur + 1, closeB);
              out.push({
                kind: "switch",
                expression: expr,
                span: makeSpan(filePath, tok.line, ctx.tokens[closeB]?.line ?? tok.line),
                cases,
              });
              i = closeB + 1;
              continue;
            }
          }

          // for / foreach / while
          if (
            (lower === "for" || lower === "foreach" || lower === "while") &&
            ctx.tokens[i + 1]?.value === "("
          ) {
            const closeP = findMatchingDelimiter(ctx.tokens, i + 1, "(", ")");
            const header = `${lower} (${sliceTokensText(ctx.tokens, i + 2, closeP)})`;
            const body = parseSingleOrBlock(closeP + 1, end);
            out.push({
              kind: "loop",
              header,
              span: makeSpan(filePath, tok.line, ctx.tokens[body.next - 1]?.line ?? tok.line),
              body: body.stmts,
            });
            i = body.next;
            continue;
          }

          // do { ... } while (...);
          if (lower === "do" && ctx.tokens[i + 1]?.value === "{") {
            const closeB = findMatchingDelimiter(ctx.tokens, i + 1, "{", "}");
            let cur = closeB + 1;
            let header = "do..while";

            if (
              ctx.tokens[cur]?.value.toLowerCase() === "while" &&
              ctx.tokens[cur + 1]?.value === "("
            ) {
              const closeP = findMatchingDelimiter(ctx.tokens, cur + 1, "(", ")");
              header = `while (${sliceTokensText(ctx.tokens, cur + 2, closeP)})`;
              cur = closeP + 1;

              if (ctx.tokens[cur]?.value === ";") cur += 1;
            }

            out.push({
              kind: "loop",
              header,
              span: makeSpan(filePath, tok.line, ctx.tokens[cur - 1]?.line ?? tok.line),
              body: parseBlock(i + 2, closeB),
              isDoWhile: true,
            });
            i = cur;
            continue;
          }

          // try / catch / finally
          if (lower === "try" && ctx.tokens[i + 1]?.value === "{") {
            const closeTry = findMatchingDelimiter(ctx.tokens, i + 1, "{", "}");
            const tryBody = parseBlock(i + 2, closeTry);
            let cur = closeTry + 1;
            let catchLabel: string | null = null;
            let catchSpan: SourceSpan | null = null;
            const catchBody: GenericStmt[] = [];
            let finallySpan: SourceSpan | null = null;
            let finallyBody: GenericStmt[] = [];

            while (ctx.tokens[cur]?.value.toLowerCase() === "catch") {
              const cLine = ctx.tokens[cur]!.line;
              cur += 1;
              let labelPart = "catch";

              if (ctx.tokens[cur]?.value === "(") {
                const closeP = findMatchingDelimiter(ctx.tokens, cur, "(", ")");
                labelPart = `catch (${sliceTokensText(ctx.tokens, cur + 1, closeP)})`;
                cur = closeP + 1;
              }

              if (ctx.tokens[cur]?.value === "{") {
                const closeC = findMatchingDelimiter(ctx.tokens, cur, "{", "}");
                catchLabel = catchLabel ? `${catchLabel} | ${labelPart}` : labelPart;
                catchSpan =
                  catchSpan ?? makeSpan(filePath, cLine, ctx.tokens[closeC]?.line ?? cLine);
                catchBody.push(...parseBlock(cur + 1, closeC));
                cur = closeC + 1;
              }
            }

            if (
              ctx.tokens[cur]?.value.toLowerCase() === "finally" &&
              ctx.tokens[cur + 1]?.value === "{"
            ) {
              const fLine = ctx.tokens[cur]!.line;
              const closeF = findMatchingDelimiter(ctx.tokens, cur + 1, "{", "}");
              finallySpan = makeSpan(filePath, fLine, ctx.tokens[closeF]?.line ?? fLine);
              finallyBody = parseBlock(cur + 2, closeF);
              cur = closeF + 1;
            }

            out.push({
              kind: "try",
              span: makeSpan(filePath, tok.line, ctx.tokens[closeTry]?.line ?? tok.line),
              tryBody,
              catchLabel,
              catchSpan,
              catchBody,
              finallySpan,
              finallyBody,
            });
            i = cur;
            continue;
          }

          // Generic statement up to `;`
          const endStmt = findStmtEnd(ctx.tokens, i, end);
          const label = sliceTokensText(ctx.tokens, i, endStmt);

          if (label) {
            const call = findCallInRange(i, endStmt);
            out.push({
              kind: "process",
              label,
              span: makeSpan(filePath, tok.line, ctx.tokens[endStmt]?.line ?? tok.line),
              call,
            });
          }

          i = endStmt + 1;
        }

        return out;
      };

      const parseSingleOrBlock = (start: number, end: number) => {
        if (ctx.tokens[start]?.value === "{") {
          const closeB = findMatchingDelimiter(ctx.tokens, start, "{", "}");

          return { stmts: parseBlock(start + 1, closeB), next: closeB + 1 };
        }

        const stmtEnd = findStmtEnd(ctx.tokens, start, end);

        return { stmts: parseBlock(start, Math.min(end, stmtEnd + 1)), next: stmtEnd + 1 };
      };

      const parseIfChain = (start: number, end: number): PhpIfChainResult => {
        const startLine = ctx.tokens[start]!.line;
        const closeP = findMatchingDelimiter(ctx.tokens, start + 1, "(", ")");
        const condition = sliceTokensText(ctx.tokens, start + 2, closeP);
        const thenRes = parseSingleOrBlock(closeP + 1, end);
        let cur = thenRes.next;
        let elseBranch: GenericStmt[] = [];

        const nextLower = ctx.tokens[cur]?.value.toLowerCase();

        if (nextLower === "elseif" && ctx.tokens[cur + 1]?.value === "(") {
          const sub = parseIfChain(cur, end);
          elseBranch = [sub.stmt];
          cur = sub.next;
        } else if (nextLower === "else") {
          if (
            ctx.tokens[cur + 1]?.value.toLowerCase() === "if" &&
            ctx.tokens[cur + 2]?.value === "("
          ) {
            const sub = parseIfChain(cur + 1, end);
            elseBranch = [sub.stmt];
            cur = sub.next;
          } else {
            const elseRes = parseSingleOrBlock(cur + 1, end);
            elseBranch = elseRes.stmts;
            cur = elseRes.next;
          }
        }

        return {
          stmt: {
            kind: "if",
            condition,
            span: makeSpan(filePath, startLine, ctx.tokens[closeP]?.line ?? startLine),
            thenBranch: thenRes.stmts,
            elseBranch,
          },
          next: cur,
        };
      };

      const parseSwitchCases = (
        start: number,
        end: number,
      ): Array<{ label: string; isDefault: boolean; body: GenericStmt[] }> => {
        const cases: Array<{ label: string; isDefault: boolean; body: GenericStmt[] }> = [];
        let i = start;

        while (i < end) {
          const lower = ctx.tokens[i]?.value.toLowerCase();

          if (lower === "case" || lower === "default") {
            const isDefault = lower === "default";
            let cur = i + 1;
            const lblStart = cur;

            while (cur < end && ctx.tokens[cur]?.value !== ":") cur += 1;

            const label = isDefault
              ? "default"
              : `case ${sliceTokensText(ctx.tokens, lblStart, cur)}`;

            const bodyStart = cur + 1;
            let bodyEnd = bodyStart;
            let depth = 0;

            while (bodyEnd < end) {
              const v = ctx.tokens[bodyEnd]!.value;

              if (v === "{") depth += 1;
              else if (v === "}") depth -= 1;
              else if (
                depth === 0 &&
                (v.toLowerCase() === "case" || v.toLowerCase() === "default")
              ) {
                break;
              }

              bodyEnd += 1;
            }

            cases.push({ label, isDefault, body: parseBlock(bodyStart, bodyEnd) });
            i = bodyEnd;
          } else {
            i += 1;
          }
        }

        return cases;
      };

      const stmts = parseBlock(draft.bodyStart, draft.bodyEnd);

      const cfg = buildGenericCfg({
        symbolId: draft.id,
        qualifiedName: draft.qualifiedName,
        parameters: draft.parameters,
        statements: stmts,
        span: draft.span,
      });

      symbols.push({
        id: draft.id,
        moduleId: draft.moduleId,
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
  }

  const modules: ModuleNode[] = sortedPaths.map((filePath) => {
    const ctx = contexts.get(filePath)!;

    return {
      id: ctx.moduleId,
      path: ctx.path,
      directory: getDirectory(ctx.path),
      name: getBaseName(ctx.path),
      language: "php",
      lineCount: ctx.lineCount,
      imports: ctx.imports.sort(
        (a, b) => compareStrings(a.specifier, b.specifier) || a.span.startLine - b.span.startLine,
      ),
      exports: ctx.exports.sort(
        (a, b) => compareStrings(a.name, b.name) || a.span.startLine - b.span.startLine,
      ),
      symbolIds: ctx.drafts
        .slice()
        .sort((a, b) => a.span.startLine - b.span.startLine || compareStrings(a.id, b.id))
        .map((d) => d.id),
    };
  });

  const moduleEdges = [...moduleEdgeMap.values()].sort(
    (a, b) =>
      compareStrings(a.fromModuleId, b.fromModuleId) ||
      compareStrings(a.toModuleId, b.toModuleId) ||
      a.line - b.line,
  );

  symbols.sort((a, b) => compareStrings(a.id, b.id));

  const callEdges = [...callEdgeMap.values()].sort(
    (a, b) =>
      compareStrings(a.fromSymbolId, b.fromSymbolId) ||
      compareStrings(a.toSymbolId, b.toSymbolId) ||
      a.line - b.line ||
      compareStrings(a.callSiteName, b.callSiteName),
  );

  return {
    language: "php",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    diagnostics,
  };
}

function findStmtEnd(tokens: readonly SourceToken[], start: number, limit: number): number {
  let parenDepth = 0;
  let braceDepth = 0;
  let bracketDepth = 0;

  for (let i = start; i < limit; i += 1) {
    const v = tokens[i]!.value;

    if (v === "(") parenDepth += 1;
    else if (v === ")") parenDepth -= 1;
    else if (v === "{") braceDepth += 1;
    else if (v === "}") braceDepth -= 1;
    else if (v === "[") bracketDepth += 1;
    else if (v === "]") bracketDepth -= 1;
    else if (v === ";" && parenDepth <= 0 && braceDepth <= 0 && bracketDepth <= 0) {
      return i;
    }
  }

  return Math.max(start, limit - 1);
}
