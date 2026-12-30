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
import {
  findMatchingDelimiter,
  lexBraceLanguage,
  sliceTokensText,
  type SourceToken,
} from "../shared/brace-scanner.ts";
import { buildGenericCfg, type GenericStmt, type SimpleCallRef } from "../shared/cfg-builder.ts";

interface RustSymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isAsync: boolean;
  readonly parentSymbolId: string | null;
  readonly ownerTypeName: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly bodyStart: number;
  readonly bodyEnd: number;
}

interface RustFileContext {
  readonly path: string;
  readonly moduleId: string;
  readonly lineCount: number;
  readonly tokens: readonly SourceToken[];
  readonly imports: ModuleImport[];
  readonly exports: ModuleExport[];
  readonly drafts: RustSymbolDraft[];
  readonly localByName: Map<string, string>;
  readonly typeMethods: Map<string, Map<string, string>>; // TypeName -> methodName -> symbolId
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

function resolveRustModFile(
  fromFilePath: string,
  modName: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  const dir = getDirectory(fromFilePath);
  const base = getBaseName(fromFilePath);
  const stem = base.replace(/\.rs$/i, "");

  const candidates: string[] = [];

  if (base === "main.rs" || base === "lib.rs" || base === "mod.rs") {
    candidates.push(
      dir === "." ? `${modName}.rs` : `${dir}/${modName}.rs`,
      dir === "." ? `${modName}/mod.rs` : `${dir}/${modName}/mod.rs`,
    );
  } else {
    candidates.push(
      dir === "." ? `${stem}/${modName}.rs` : `${dir}/${stem}/${modName}.rs`,
      dir === "." ? `${stem}/${modName}/mod.rs` : `${dir}/${stem}/${modName}/mod.rs`,
      dir === "." ? `${modName}.rs` : `${dir}/${modName}.rs`,
    );
  }

  for (const c of candidates) {
    const norm = normalizePath(c);

    if (knownPaths.has(norm)) return norm;
  }

  return null;
}

interface RustUseTarget {
  readonly modulePath: string | null;
  readonly itemName: string | null;
}

function resolveRustUsePath(
  fromFilePath: string,
  segments: readonly string[],
  knownPaths: ReadonlySet<string>,
): RustUseTarget {
  if (segments.length === 0) return { modulePath: null, itemName: null };

  const first = segments[0]!;
  let rest = segments.slice(1);
  let baseDir = "src";

  if (first === "crate") {
    baseDir = fromFilePath.startsWith("src/") ? "src" : ".";
  } else if (first === "self") {
    baseDir = getDirectory(fromFilePath);
  } else if (first === "super") {
    const dir = getDirectory(fromFilePath);
    baseDir = dir === "." ? "." : getDirectory(dir);
  } else {
    // Could be a sibling module or crate root module
    rest = [...segments];
    baseDir = fromFilePath.startsWith("src/") ? "src" : getDirectory(fromFilePath);
  }

  // Try matching longest prefix as a module file (e.g. `crate::pricing::calculate` -> `src/pricing.rs`, item `calculate`)
  for (let len = rest.length; len >= 1; len -= 1) {
    const prefix = rest.slice(0, len).join("/");
    const joined = baseDir === "." ? prefix : `${baseDir}/${prefix}`;
    const candidates = [`${joined}.rs`, `${joined}/mod.rs`];

    for (const c of candidates) {
      const norm = normalizePath(c);

      if (knownPaths.has(norm)) {
        const item = len < rest.length ? (rest[len] ?? null) : null;

        return { modulePath: norm, itemName: item };
      }
    }
  }

  return { modulePath: null, itemName: null };
}

function parseRustParams(tokens: readonly SourceToken[], start: number, end: number): string[] {
  const params: string[] = [];
  let depth = 0;
  let segStart = start;

  const flush = (segEnd: number) => {
    const txt = sliceTokensText(tokens, segStart, segEnd);

    if (txt && !/^&?(?:mut\s+)?self$/.test(txt)) {
      params.push(txt);
    }
  };

  for (let i = start; i < end; i += 1) {
    const v = tokens[i]!.value;

    if (v === "(" || v === "<" || v === "[" || v === "{") depth += 1;
    else if (v === ")" || v === ">" || v === "]" || v === "}") depth -= 1;
    else if (v === "," && depth === 0) {
      flush(i);
      segStart = i + 1;
    }
  }

  flush(end);

  return params;
}

const RUST_KEYWORDS = new Set([
  "if",
  "else",
  "match",
  "loop",
  "while",
  "for",
  "in",
  "return",
  "break",
  "continue",
  "let",
  "mut",
  "fn",
  "async",
  "await",
  "pub",
  "struct",
  "enum",
  "trait",
  "impl",
  "mod",
  "use",
  "Some",
  "None",
  "Ok",
  "Err",
  "Box",
  "Vec",
  "String",
]);

function skipGenerics(tokens: readonly SourceToken[], idx: number): number {
  if (tokens[idx]?.value !== "<") return idx;
  let depth = 0;

  for (let i = idx; i < tokens.length; i += 1) {
    if (tokens[i]!.value === "<") depth += 1;
    else if (tokens[i]!.value === ">") {
      depth -= 1;

      if (depth === 0) return i + 1;
    }
  }

  return idx;
}

export function analyzeRustFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const canonical = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonical) fileByPath.set(f.path, f);
  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const contexts = new Map<string, RustFileContext>();
  const contextByModuleId = new Map<string, RustFileContext>();

  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath)!;
    const moduleId = makeModuleId(filePath);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    const tokens = lexBraceLanguage(file.content, {
      lineComments: ["//"],
      blockComments: true,
      nestedBlockComments: true,
      rustRawStrings: true,
    });

    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: RustSymbolDraft[] = [];
    const localByName = new Map<string, string>();
    const typeMethods = new Map<string, Map<string, string>>();

    const parseFnAt = (
      fnIdx: number,
      isPub: boolean,
      isAsync: boolean,
      ownerTypeName: string | null,
      parentSymbolId: string | null,
      startLine: number,
    ): number => {
      const nameTok = tokens[fnIdx + 1];

      if (nameTok?.kind !== "ident") return fnIdx + 1;
      const fnName = nameTok.value;
      let cur = skipGenerics(tokens, fnIdx + 2);
      let params: string[] = [];

      if (tokens[cur]?.value === "(") {
        const closeP = findMatchingDelimiter(tokens, cur, "(", ")");
        params = parseRustParams(tokens, cur + 1, closeP);
        cur = closeP + 1;
      }

      let returnType: string | null = null;

      if (tokens[cur]?.value === "->") {
        cur += 1;
        const rtStart = cur;

        while (
          cur < tokens.length &&
          tokens[cur]?.value !== "{" &&
          tokens[cur]?.value !== ";" &&
          tokens[cur]?.value !== "where"
        ) {
          cur += 1;
        }

        returnType = sliceTokensText(tokens, rtStart, cur) || null;
      }

      while (cur < tokens.length && tokens[cur]?.value !== "{" && tokens[cur]?.value !== ";") {
        cur += 1;
      }

      if (tokens[cur]?.value === "{") {
        const closeB = findMatchingDelimiter(tokens, cur, "{", "}");
        const qualifiedName = ownerTypeName ? `${ownerTypeName}.${fnName}` : fnName;
        const symId = makeSymbolId(filePath, qualifiedName);

        const kind: SymbolKind = ownerTypeName
          ? fnName === "new"
            ? "constructor"
            : "method"
          : "function";

        const span = makeSpan(filePath, startLine, tokens[closeB]?.line ?? startLine);
        drafts.push({
          id: symId,
          moduleId,
          filePath,
          name: fnName,
          qualifiedName,
          kind,
          exported: isPub,
          isAsync,
          parentSymbolId,
          ownerTypeName,
          parameters: params,
          returnType,
          span,
          bodyStart: cur + 1,
          bodyEnd: closeB,
        });

        if (ownerTypeName) {
          const map = typeMethods.get(ownerTypeName) ?? new Map<string, string>();
          map.set(fnName, symId);
          typeMethods.set(ownerTypeName, map);
        } else {
          localByName.set(fnName, symId);

          if (isPub) {
            exports.push({
              name: fnName,
              localName: fnName,
              symbolId: symId,
              kind: "named",
              fromSpecifier: null,
              span,
            });
          }
        }

        return closeB + 1;
      }

      return cur + 1;
    };

    const parseUseTree = (
      start: number,
      end: number,
      prefix: string[],
    ): Array<{ path: string[]; alias: string }> => {
      const results: Array<{ path: string[]; alias: string }> = [];
      let i = start;
      let segs: string[] = [...prefix];

      while (i < end) {
        const t = tokens[i]!;

        if (t.value === "{") {
          const close = findMatchingDelimiter(tokens, i, "{", "}");
          // Split comma-separated subtrees inside { ... }
          let subStart = i + 1;
          let depth = 0;

          for (let k = i + 1; k <= close; k += 1) {
            const v = tokens[k]?.value;

            if (v === "{") depth += 1;
            else if (v === "}") {
              if (depth === 0) {
                if (k > subStart) results.push(...parseUseTree(subStart, k, segs));
              } else {
                depth -= 1;
              }
            } else if (v === "," && depth === 0) {
              if (k > subStart) results.push(...parseUseTree(subStart, k, segs));
              subStart = k + 1;
            }
          }

          return results;
        }

        if (t.value === "::") {
          i += 1;
          continue;
        }

        if (t.value === "as" && tokens[i + 1]?.kind === "ident") {
          const alias = tokens[i + 1]!.value;
          results.push({ path: segs, alias });

          return results;
        }

        if (t.kind === "ident" || t.value === "*") {
          segs.push(t.value);
          i += 1;
          continue;
        }

        i += 1;
      }

      if (segs.length > prefix.length) {
        const last = segs[segs.length - 1]!;
        const effective = last === "self" ? segs.slice(0, -1) : segs;

        if (effective.length > 0) {
          results.push({ path: effective, alias: effective[effective.length - 1]! });
        }
      }

      return results;
    };

    let i = 0;
    let pendingPub = false;
    let pendingAsync = false;
    let declStartLine = 1;

    while (i < tokens.length && tokens[i]!.kind !== "eof") {
      const tok = tokens[i]!;

      // Skip attributes `#[...]` or `#![...]`
      if (tok.value === "#") {
        let k = i + 1;

        if (tokens[k]?.value === "!") k += 1;

        if (tokens[k]?.value === "[") {
          i = findMatchingDelimiter(tokens, k, "[", "]") + 1;
          continue;
        }
      }

      if (tok.value === "pub") {
        if (!pendingPub) declStartLine = tok.line;
        pendingPub = true;
        i += 1;

        if (tokens[i]?.value === "(") {
          i = findMatchingDelimiter(tokens, i, "(", ")") + 1;
        }

        continue;
      }

      if (tok.value === "async") {
        if (!pendingPub) declStartLine = tok.line;
        pendingAsync = true;
        i += 1;
        continue;
      }

      if (tok.value === "unsafe" || tok.value === "const" || tok.value === "extern") {
        i += 1;

        if (tok.value === "extern" && tokens[i]?.kind === "string") i += 1;
        continue;
      }

      // `mod foo;`
      if (tok.value === "mod" && tokens[i + 1]?.kind === "ident") {
        const modName = tokens[i + 1]!.value;
        const startLine = pendingPub ? declStartLine : tok.line;

        if (tokens[i + 2]?.value === ";") {
          const resolved = resolveRustModFile(filePath, modName, knownPaths);
          imports.push({
            specifier: `mod ${modName}`,
            resolvedModuleId: resolved ? makeModuleId(resolved) : null,
            isExternal: resolved === null,
            isTypeOnly: false,
            specifiers: [{ imported: "*", local: modName, kind: "namespace", isTypeOnly: false }],
            span: makeSpan(filePath, startLine, tokens[i + 2]!.line),
          });
          i += 3;
        } else if (tokens[i + 2]?.value === "{") {
          i = findMatchingDelimiter(tokens, i + 2, "{", "}") + 1;
        } else {
          i += 2;
        }

        pendingPub = false;
        pendingAsync = false;
        continue;
      }

      // `use ...;`
      if (tok.value === "use") {
        const startLine = pendingPub ? declStartLine : tok.line;
        let semi = i + 1;

        while (
          semi < tokens.length &&
          tokens[semi]?.value !== ";" &&
          tokens[semi]?.kind !== "eof"
        ) {
          semi += 1;
        }

        const entries = parseUseTree(i + 1, semi, []);

        for (const entry of entries) {
          const resolved = resolveRustUsePath(filePath, entry.path, knownPaths);
          const specText = entry.path.join("::");
          const imported = resolved.itemName ?? "*";
          imports.push({
            specifier: specText,
            resolvedModuleId: resolved.modulePath ? makeModuleId(resolved.modulePath) : null,
            isExternal: resolved.modulePath === null,
            isTypeOnly: false,
            specifiers: [
              {
                imported,
                local: entry.alias,
                kind: imported === "*" ? "namespace" : "named",
                isTypeOnly: false,
              },
            ],
            span: makeSpan(filePath, startLine, tokens[semi]?.line ?? startLine),
          });
        }

        i = semi + 1;
        pendingPub = false;
        pendingAsync = false;
        continue;
      }

      // `struct`, `enum`, `trait`
      if (
        (tok.value === "struct" || tok.value === "enum" || tok.value === "trait") &&
        tokens[i + 1]?.kind === "ident"
      ) {
        const startLine = pendingPub ? declStartLine : tok.line;
        const name = tokens[i + 1]!.value;
        const kind: SymbolKind = tok.value;
        let cur = i + 2;

        while (cur < tokens.length && tokens[cur]?.value !== "{" && tokens[cur]?.value !== ";") {
          cur += 1;
        }

        let endLine = tokens[cur]?.line ?? startLine;

        if (tokens[cur]?.value === "{") {
          const closeB = findMatchingDelimiter(tokens, cur, "{", "}");
          endLine = tokens[closeB]?.line ?? endLine;
          cur = closeB + 1;
        } else {
          cur += 1;
        }

        const symId = makeSymbolId(filePath, name);
        const span = makeSpan(filePath, startLine, endLine);
        drafts.push({
          id: symId,
          moduleId,
          filePath,
          name,
          qualifiedName: name,
          kind,
          exported: pendingPub,
          isAsync: false,
          parentSymbolId: null,
          ownerTypeName: null,
          parameters: [],
          returnType: null,
          span,
          bodyStart: 0,
          bodyEnd: 0,
        });
        localByName.set(name, symId);

        if (pendingPub) {
          exports.push({
            name,
            localName: name,
            symbolId: symId,
            kind: "named",
            fromSpecifier: null,
            span,
          });
        }

        i = cur;
        pendingPub = false;
        pendingAsync = false;
        continue;
      }

      // `impl [Trait for] Type { ... }`
      if (tok.value === "impl") {
        let cur = skipGenerics(tokens, i + 1);
        let typeName = "";

        while (cur < tokens.length && tokens[cur]?.value !== "{" && tokens[cur]?.kind !== "eof") {
          if (tokens[cur]!.value === "for" && tokens[cur + 1]?.kind === "ident") {
            typeName = tokens[cur + 1]!.value;
            cur += 2;
            continue;
          }

          if (!typeName && tokens[cur]!.kind === "ident") {
            typeName = tokens[cur]!.value;
          }

          cur += 1;
        }

        if (tokens[cur]?.value === "{") {
          const closeB = findMatchingDelimiter(tokens, cur, "{", "}");
          const parentSymId = typeName ? (localByName.get(typeName) ?? null) : null;
          let m = cur + 1;
          let mPub = false;
          let mAsync = false;
          let mLine = tok.line;

          while (m < closeB) {
            const mt = tokens[m]!;

            if (mt.value === "#") {
              let k = m + 1;

              if (tokens[k]?.value === "!") k += 1;

              if (tokens[k]?.value === "[") {
                m = findMatchingDelimiter(tokens, k, "[", "]") + 1;
                continue;
              }
            }

            if (mt.value === "pub") {
              if (!mPub) mLine = mt.line;
              mPub = true;
              m += 1;

              if (tokens[m]?.value === "(") m = findMatchingDelimiter(tokens, m, "(", ")") + 1;
              continue;
            }

            if (mt.value === "async") {
              if (!mPub) mLine = mt.line;
              mAsync = true;
              m += 1;
              continue;
            }

            if (mt.value === "fn") {
              m = parseFnAt(
                m,
                mPub,
                mAsync,
                typeName || null,
                parentSymId,
                mPub || mAsync ? mLine : mt.line,
              );
              mPub = false;
              mAsync = false;
              continue;
            }

            m += 1;
          }

          i = closeB + 1;
        } else {
          i = cur + 1;
        }

        pendingPub = false;
        pendingAsync = false;
        continue;
      }

      // Free function `fn foo(...)`
      if (tok.value === "fn") {
        const startLine = pendingPub || pendingAsync ? declStartLine : tok.line;
        i = parseFnAt(i, pendingPub, pendingAsync, null, null, startLine);
        pendingPub = false;
        pendingAsync = false;
        continue;
      }

      pendingPub = false;
      pendingAsync = false;
      i += 1;
    }

    const ctx: RustFileContext = {
      path: filePath,
      moduleId,
      lineCount,
      tokens,
      imports,
      exports,
      drafts,
      localByName,
      typeMethods,
    };

    contexts.set(filePath, ctx);
    contextByModuleId.set(moduleId, ctx);
  }

  // Build moduleEdges
  const moduleEdgeMap = new Map<string, ModuleEdge>();

  for (const ctx of contexts.values()) {
    for (const imp of ctx.imports) {
      if (!imp.resolvedModuleId || imp.resolvedModuleId === ctx.moduleId) continue;
      const edgeId = makeModuleEdgeId(ctx.moduleId, imp.resolvedModuleId, "import");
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
          toModuleId: imp.resolvedModuleId,
          kind: "import",
          specifiers: [...new Set(names)].sort(compareStrings),
          line: imp.span.startLine,
        });
      }
    }
  }

  const draftById = new Map<string, RustSymbolDraft>();
  const globalTypeMethods = new Map<string, Map<string, string>>();

  for (const ctx of contexts.values()) {
    for (const d of ctx.drafts) draftById.set(d.id, d);

    for (const [typeName, methods] of ctx.typeMethods) {
      const merged = globalTypeMethods.get(typeName) ?? new Map<string, string>();

      for (const [mName, sId] of methods) merged.set(mName, sId);
      globalTypeMethods.set(typeName, merged);
    }
  }

  // Build symbols, CFGs, and callEdges
  const symbols: SymbolNode[] = [];
  const callEdgeMap = new Map<string, CallEdge>();

  for (const filePath of sortedPaths) {
    const ctx = contexts.get(filePath)!;

    const importedSymbolByLocal = new Map<string, string>();
    const importedModuleByAlias = new Map<string, RustFileContext>();

    for (const imp of ctx.imports) {
      if (!imp.resolvedModuleId) continue;
      const targetCtx = contextByModuleId.get(imp.resolvedModuleId);

      if (!targetCtx) continue;

      for (const spec of imp.specifiers) {
        if (spec.kind === "namespace") {
          importedModuleByAlias.set(spec.local, targetCtx);
        } else {
          const sym = targetCtx.localByName.get(spec.imported);

          if (sym) importedSymbolByLocal.set(spec.local, sym);
        }
      }
    }

    for (const draft of ctx.drafts) {
      if (draft.kind === "struct" || draft.kind === "enum" || draft.kind === "trait") {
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

      const recordCall = (
        targetId: string,
        line: number,
        displayName: string,
        isAsync: boolean,
      ): SimpleCallRef => {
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
              isAsync,
              line,
            });
          }
        }

        return { symbolId: target?.id ?? null, name: displayName };
      };

      const findCallInRange = (start: number, end: number) => {
        let best: SimpleCallRef | null = null;
        let hasAwait = false;

        for (let i = start; i < end; i += 1) {
          const tok = ctx.tokens[i]!;

          if (tok.value === "." && ctx.tokens[i + 1]?.value === "await") {
            hasAwait = true;
            continue;
          }

          // `mod::func(...)` or `Type::method(...)`
          if (
            tok.value === "::" &&
            ctx.tokens[i + 1]?.kind === "ident" &&
            ctx.tokens[i + 2]?.value === "("
          ) {
            const left = ctx.tokens[i - 1]?.value ?? "";
            const right = ctx.tokens[i + 1]!.value;
            let targetId: string | null = null;
            const modCtx = importedModuleByAlias.get(left);

            if (modCtx) {
              targetId = modCtx.localByName.get(right) ?? null;
            } else if (left === "Self" && draft.ownerTypeName) {
              targetId = ctx.typeMethods.get(draft.ownerTypeName)?.get(right) ?? null;
            } else {
              targetId =
                ctx.typeMethods.get(left)?.get(right) ??
                globalTypeMethods.get(left)?.get(right) ??
                null;
            }

            const display = `${left}::${right}`;

            const ref = targetId
              ? recordCall(targetId, tok.line, display, hasAwait)
              : { symbolId: null, name: display };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            continue;
          }

          // `self.method(...)`
          if (
            tok.value === "." &&
            ctx.tokens[i + 1]?.kind === "ident" &&
            ctx.tokens[i + 2]?.value === "("
          ) {
            const prev = ctx.tokens[i - 1]?.value ?? "";
            const methodName = ctx.tokens[i + 1]!.value;
            let targetId: string | null = null;

            if (prev === "self" && draft.ownerTypeName) {
              targetId = ctx.typeMethods.get(draft.ownerTypeName)?.get(methodName) ?? null;
            }

            const display = `${prev}.${methodName}`;

            const ref = targetId
              ? recordCall(targetId, tok.line, display, hasAwait)
              : { symbolId: null, name: display };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            continue;
          }

          // `func(...)` (skip macros `foo!(...)`)
          if (
            tok.kind === "ident" &&
            ctx.tokens[i + 1]?.value === "(" &&
            ctx.tokens[i - 1]?.value !== "::" &&
            ctx.tokens[i - 1]?.value !== "." &&
            !RUST_KEYWORDS.has(tok.value)
          ) {
            const targetId =
              ctx.localByName.get(tok.value) ?? importedSymbolByLocal.get(tok.value) ?? null;

            const ref = targetId
              ? recordCall(targetId, tok.line, tok.value, hasAwait)
              : { symbolId: null, name: tok.value };

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
          }
        }

        return { call: best, isAwait: hasAwait };
      };

      const findBraceBefore = (start: number, end: number): number => {
        let paren = 0;

        for (let k = start; k < end; k += 1) {
          const v = ctx.tokens[k]!.value;

          if (v === "(") paren += 1;
          else if (v === ")") paren -= 1;
          else if (v === "{" && paren <= 0) return k;
        }

        return -1;
      };

      const parseBlock = (start: number, end: number): GenericStmt[] => {
        const out: GenericStmt[] = [];
        let i = start;

        while (i < end) {
          const tok = ctx.tokens[i]!;

          if (tok.value === ";" || tok.kind === "eof") {
            i += 1;
            continue;
          }

          if (tok.value === "break") {
            const endS = findRustStmtEnd(ctx.tokens, i, end);
            out.push({
              kind: "break",
              span: makeSpan(filePath, tok.line, ctx.tokens[endS]?.line ?? tok.line),
            });
            i = endS + 1;
            continue;
          }

          if (tok.value === "continue") {
            const endS = findRustStmtEnd(ctx.tokens, i, end);
            out.push({
              kind: "continue",
              span: makeSpan(filePath, tok.line, ctx.tokens[endS]?.line ?? tok.line),
            });
            i = endS + 1;
            continue;
          }

          if (tok.value === "return") {
            const endS = findRustStmtEnd(ctx.tokens, i, end);
            const { call, isAwait } = findCallInRange(i + 1, endS);
            out.push({
              kind: "return",
              label: sliceTokensText(ctx.tokens, i, endS),
              span: makeSpan(filePath, tok.line, ctx.tokens[endS]?.line ?? tok.line),
              call,
              isAwait,
            });
            i = endS + 1;
            continue;
          }

          // if / else if / else
          if (tok.value === "if") {
            const parsed = parseIfChain(i, end);

            if (parsed) {
              out.push(parsed.stmt);
              i = parsed.next;
              continue;
            }
          }

          // match expr { pat => ... }
          if (tok.value === "match") {
            const openB = findBraceBefore(i + 1, end);

            if (openB > i) {
              const closeB = findMatchingDelimiter(ctx.tokens, openB, "{", "}");
              const expr = sliceTokensText(ctx.tokens, i + 1, openB);
              const cases = parseMatchArms(openB + 1, closeB);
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

          // loop / while / for
          if (tok.value === "loop" || tok.value === "while" || tok.value === "for") {
            const openB = findBraceBefore(i + 1, end);

            if (openB > i) {
              const closeB = findMatchingDelimiter(ctx.tokens, openB, "{", "}");
              const header = tok.value === "loop" ? "loop" : sliceTokensText(ctx.tokens, i, openB);
              out.push({
                kind: "loop",
                header,
                span: makeSpan(filePath, tok.line, ctx.tokens[closeB]?.line ?? tok.line),
                body: parseBlock(openB + 1, closeB),
              });
              i = closeB + 1;
              continue;
            }
          }

          const endS = findRustStmtEnd(ctx.tokens, i, end);
          const hasSemi = ctx.tokens[endS]?.value === ";";
          const sliceEnd = hasSemi ? endS : end;
          const label = sliceTokensText(ctx.tokens, i, sliceEnd);

          if (label) {
            const { call, isAwait } = findCallInRange(i, sliceEnd);
            // Implicit tail expression return at end of function block
            const isTailReturn = !hasSemi && sliceEnd >= end && !label.startsWith("let ");

            if (isTailReturn) {
              out.push({
                kind: "return",
                label: `return ${label}`,
                span: makeSpan(filePath, tok.line, ctx.tokens[sliceEnd - 1]?.line ?? tok.line),
                call,
                isAwait,
              });
            } else {
              out.push({
                kind: "process",
                label,
                span: makeSpan(filePath, tok.line, ctx.tokens[sliceEnd - 1]?.line ?? tok.line),
                call,
                isAwait,
              });
            }
          }

          i = hasSemi ? endS + 1 : end;
        }

        return out;
      };

      const parseIfChain = (
        start: number,
        end: number,
      ): { stmt: GenericStmt; next: number } | null => {
        const startLine = ctx.tokens[start]!.line;
        const openB = findBraceBefore(start + 1, end);

        if (openB < 0) return null;
        const closeB = findMatchingDelimiter(ctx.tokens, openB, "{", "}");
        const condition = sliceTokensText(ctx.tokens, start + 1, openB);
        const thenBranch = parseBlock(openB + 1, closeB);
        let cur = closeB + 1;
        let elseBranch: GenericStmt[] = [];

        if (ctx.tokens[cur]?.value === "else") {
          if (ctx.tokens[cur + 1]?.value === "if") {
            const sub = parseIfChain(cur + 1, end);

            if (sub) {
              elseBranch = [sub.stmt];
              cur = sub.next;
            }
          } else if (ctx.tokens[cur + 1]?.value === "{") {
            const elseClose = findMatchingDelimiter(ctx.tokens, cur + 1, "{", "}");
            elseBranch = parseBlock(cur + 2, elseClose);
            cur = elseClose + 1;
          }
        }

        return {
          stmt: {
            kind: "if",
            condition,
            span: makeSpan(filePath, startLine, ctx.tokens[openB]?.line ?? startLine),
            thenBranch,
            elseBranch,
          },
          next: cur,
        };
      };

      const parseMatchArms = (
        start: number,
        end: number,
      ): Array<{ label: string; isDefault: boolean; body: GenericStmt[] }> => {
        const arms: Array<{ label: string; isDefault: boolean; body: GenericStmt[] }> = [];
        let i = start;

        while (i < end) {
          let arrow = i;
          let depth = 0;

          while (arrow < end) {
            const v = ctx.tokens[arrow]!.value;

            if (v === "(" || v === "{" || v === "[") depth += 1;
            else if (v === ")" || v === "}" || v === "]") depth -= 1;
            else if (v === "=>" && depth === 0) break;
            arrow += 1;
          }

          if (arrow >= end) break;
          const pattern = sliceTokensText(ctx.tokens, i, arrow);
          const isDefault = pattern === "_";
          const bodyStart = arrow + 1;

          if (ctx.tokens[bodyStart]?.value === "{") {
            const closeB = findMatchingDelimiter(ctx.tokens, bodyStart, "{", "}");
            arms.push({
              label: isDefault ? "default" : pattern,
              isDefault,
              body: parseBlock(bodyStart + 1, closeB),
            });
            i = closeB + 1;

            if (ctx.tokens[i]?.value === ",") i += 1;
          } else {
            let comma = bodyStart;
            let bDepth = 0;

            while (comma < end) {
              const v = ctx.tokens[comma]!.value;

              if (v === "(" || v === "{" || v === "[") bDepth += 1;
              else if (v === ")" || v === "}" || v === "]") bDepth -= 1;
              else if (v === "," && bDepth === 0) break;
              comma += 1;
            }

            const armText = sliceTokensText(ctx.tokens, bodyStart, comma);
            const { call, isAwait } = findCallInRange(bodyStart, comma);

            const armSpan = makeSpan(
              filePath,
              ctx.tokens[bodyStart]?.line ?? 1,
              ctx.tokens[Math.max(bodyStart, comma - 1)]?.line ?? 1,
            );

            const armStmt: GenericStmt = armText.startsWith("return ")
              ? { kind: "return", label: armText, span: armSpan, call, isAwait }
              : { kind: "process", label: armText || "()", span: armSpan, call, isAwait };

            arms.push({
              label: isDefault ? "default" : pattern,
              isDefault,
              body: [armStmt],
            });
            i = comma + 1;
          }
        }

        return arms;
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
        isAsync: draft.isAsync,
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
      language: "rust",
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
    language: "rust",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    diagnostics,
  };
}

function findRustStmtEnd(tokens: readonly SourceToken[], start: number, limit: number): number {
  let paren = 0;
  let brace = 0;
  let bracket = 0;

  for (let i = start; i < limit; i += 1) {
    const v = tokens[i]!.value;

    if (v === "(") paren += 1;
    else if (v === ")") paren -= 1;
    else if (v === "{") brace += 1;
    else if (v === "}") brace -= 1;
    else if (v === "[") bracket += 1;
    else if (v === "]") bracket -= 1;
    else if (v === ";" && paren <= 0 && brace <= 0 && bracket <= 0) {
      return i;
    }
  }

  return Math.max(start, limit - 1);
}
