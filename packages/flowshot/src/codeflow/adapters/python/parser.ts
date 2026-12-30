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
import { buildGenericCfg, type GenericStmt, type SimpleCallRef } from "../shared/cfg-builder.ts";

interface LogicalLine {
  readonly indent: number;
  readonly startLine: number;
  readonly endLine: number;
  readonly text: string;
}

interface PyBlock {
  readonly line: LogicalLine;
  readonly children: PyBlock[];
}

interface PySymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isAsync: boolean;
  readonly parentSymbolId: string | null;
  readonly parameters: readonly string[];
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly body: readonly PyBlock[];
}

interface PyFileContext {
  readonly path: string;
  readonly moduleId: string;
  readonly lineCount: number;
  readonly imports: ModuleImport[];
  readonly exports: ModuleExport[];
  readonly drafts: PySymbolDraft[];
  readonly localByName: Map<string, string>;
  readonly classMethods: Map<string, Map<string, string>>;
}

function stripPythonComment(line: string): string {
  let inQuote: string | null = null;

  for (let i = 0; i < line.length; i += 1) {
    const ch = line[i]!;

    if (inQuote) {
      if (ch === "\\") {
        i += 1;
        continue;
      }

      if (ch === inQuote) {
        inQuote = null;
      }
    } else {
      if (ch === '"' || ch === "'") {
        inQuote = ch;
      } else if (ch === "#") {
        return line.slice(0, i);
      }
    }
  }

  return line;
}

function countBracketDelta(line: string): number {
  let delta = 0;
  let inQuote: string | null = null;

  for (let i = 0; i < line.length; i += 1) {
    const ch = line[i]!;

    if (inQuote) {
      if (ch === "\\") {
        i += 1;
        continue;
      }

      if (ch === inQuote) inQuote = null;
    } else if (ch === '"' || ch === "'") {
      inQuote = ch;
    } else if (ch === "#") {
      break;
    } else if (ch === "(" || ch === "[" || ch === "{") {
      delta += 1;
    } else if (ch === ")" || ch === "]" || ch === "}") {
      delta -= 1;
    }
  }

  return delta;
}

function tokenizeLogicalLines(content: string): LogicalLine[] {
  const rawLines = content.split(/\r?\n/);
  const result: LogicalLine[] = [];
  let inTriple: '"""' | "'''" | null = null;
  let buffer = "";
  let bufferIndent = 0;
  let bufferStart = 1;
  let bracketDepth = 0;

  for (let idx = 0; idx < rawLines.length; idx += 1) {
    const lineNo = idx + 1;
    const raw = rawLines[idx] ?? "";

    // Track triple-quoted docstrings/strings cleanly
    if (inTriple) {
      const endPos = raw.indexOf(inTriple);

      if (endPos >= 0) {
        inTriple = null;
      }

      continue;
    }

    const trimmed = raw.trim();

    if (bracketDepth === 0 && buffer.length === 0) {
      if (trimmed.length === 0 || trimmed.startsWith("#")) {
        continue;
      }

      // Skip standalone triple-quoted docstrings
      if (trimmed.startsWith('"""') || trimmed.startsWith("'''")) {
        const delim = trimmed.startsWith('"""') ? '"""' : "'''";
        const rest = trimmed.slice(3);

        if (!rest.includes(delim)) {
          inTriple = delim;
        }

        continue;
      }
    }

    const stripped = stripPythonComment(raw);
    const cleaned = stripped.trimEnd();

    if (buffer.length === 0 && cleaned.trim().length === 0) {
      continue;
    }

    const continued = cleaned.endsWith("\\");
    const piece = continued ? cleaned.slice(0, -1).trimEnd() : cleaned;

    if (buffer.length === 0) {
      const leading = raw.match(/^[ \t]*/)?.[0] ?? "";
      bufferIndent = leading.replace(/\t/g, "    ").length;
      bufferStart = lineNo;
      buffer = piece.trim();
    } else {
      buffer = `${buffer} ${piece.trim()}`.trim();
    }

    bracketDepth += countBracketDelta(piece);

    if (bracketDepth < 0) bracketDepth = 0;

    if (!continued && bracketDepth === 0) {
      if (buffer.length > 0) {
        result.push({
          indent: bufferIndent,
          startLine: bufferStart,
          endLine: lineNo,
          text: buffer,
        });
      }

      buffer = "";
    }
  }

  if (buffer.length > 0) {
    result.push({
      indent: bufferIndent,
      startLine: bufferStart,
      endLine: rawLines.length,
      text: buffer,
    });
  }

  return result;
}

function buildIndentTree(lines: readonly LogicalLine[]): PyBlock[] {
  const roots: PyBlock[] = [];
  const stack: Array<{ indent: number; children: PyBlock[] }> = [{ indent: -1, children: roots }];

  for (const line of lines) {
    while (stack.length > 1 && line.indent <= stack[stack.length - 1]!.indent) {
      stack.pop();
    }

    const block: PyBlock = { line, children: [] };
    stack[stack.length - 1]!.children.push(block);

    if (line.text.endsWith(":")) {
      stack.push({ indent: line.indent, children: block.children });
    }
  }

  return roots;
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

function computeEndLine(block: PyBlock): number {
  let max = block.line.endLine;

  for (const ch of block.children) {
    const sub = computeEndLine(ch);

    if (sub > max) max = sub;
  }

  return max;
}

function resolvePythonModule(
  fromFilePath: string,
  specifier: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  const leadingDots = specifier.match(/^\.+/)?.[0].length ?? 0;
  const modulePart = specifier.slice(leadingDots);
  const segments = modulePart.length > 0 ? modulePart.split(".") : [];

  const candidates: string[] = [];

  if (leadingDots > 0) {
    let baseDir = getDirectory(fromFilePath);

    for (let i = 1; i < leadingDots; i += 1) {
      baseDir = baseDir === "." ? ".." : getDirectory(baseDir);
    }

    const joined =
      segments.length === 0
        ? baseDir
        : baseDir === "."
          ? segments.join("/")
          : `${baseDir}/${segments.join("/")}`;

    const norm = normalizePath(joined);
    candidates.push(`${norm}.py`, `${norm}/__init__.py`);
  } else if (segments.length > 0) {
    const joined = segments.join("/");
    candidates.push(
      `${joined}.py`,
      `${joined}/__init__.py`,
      `src/${joined}.py`,
      `src/${joined}/__init__.py`,
    );
    // Also check relative to same top-level package directory
    const firstDir = fromFilePath.includes("/") ? fromFilePath.split("/")[0] : null;

    if (firstDir) {
      candidates.push(`${firstDir}/${joined}.py`, `${firstDir}/${joined}/__init__.py`);
    }
  }

  for (const c of candidates) {
    const norm = normalizePath(c);

    if (knownPaths.has(norm)) return norm;
  }

  return null;
}

function splitParams(raw: string): string[] {
  const params: string[] = [];
  let depth = 0;
  let current = "";

  for (let i = 0; i < raw.length; i += 1) {
    const ch = raw[i]!;

    if (ch === "(" || ch === "[" || ch === "{") depth += 1;
    else if (ch === ")" || ch === "]" || ch === "}") depth -= 1;

    if (ch === "," && depth === 0) {
      const p = current.trim();

      if (p) params.push(p);
      current = "";
    } else {
      current += ch;
    }
  }

  const last = current.trim();

  if (last) params.push(last);

  return params.filter((p) => p !== "self" && p !== "cls" && p !== "/" && p !== "*");
}

const PY_KEYWORDS = new Set([
  "if",
  "elif",
  "else",
  "for",
  "while",
  "def",
  "async",
  "class",
  "return",
  "raise",
  "try",
  "except",
  "finally",
  "with",
  "match",
  "case",
  "assert",
  "del",
  "yield",
  "lambda",
  "not",
  "and",
  "or",
  "in",
  "is",
  "print",
  "len",
  "range",
  "enumerate",
  "isinstance",
  "str",
  "int",
  "float",
  "bool",
  "list",
  "dict",
  "set",
  "tuple",
  "super",
]);

function extractCallSites(text: string): string[] {
  const calls: string[] = [];
  // Strip string literals before matching calls
  const scrubbed = text.replace(/(['"])(?:\\.|(?!\1).)*\1/g, '""');
  const regex = /\b([A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_]*)*)\s*\(/g;
  let match: RegExpExecArray | null;

  while ((match = regex.exec(scrubbed)) !== null) {
    const full = match[1]!;
    const first = full.split(".")[0] ?? full;

    if (!PY_KEYWORDS.has(first)) {
      calls.push(full);
    }
  }

  return calls;
}

export function analyzePythonFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const canonical = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonical) fileByPath.set(f.path, f);
  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const contexts = new Map<string, PyFileContext>();
  const contextByModuleId = new Map<string, PyFileContext>();

  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath)!;
    const moduleId = makeModuleId(filePath);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;
    const logicalLines = tokenizeLogicalLines(file.content);
    const blocks = buildIndentTree(logicalLines);

    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const drafts: PySymbolDraft[] = [];
    const localByName = new Map<string, string>();
    const classMethods = new Map<string, Map<string, string>>();

    const visitTopLevel = (topBlocks: readonly PyBlock[], parentClass: PySymbolDraft | null) => {
      for (const blk of topBlocks) {
        const text = blk.line.text;
        const span = makeSpan(filePath, blk.line.startLine, computeEndLine(blk));

        if (!parentClass) {
          // `from X import a, b as c`
          const fromMatch = text.match(/^from\s+(\.*[A-Za-z0-9_.]*)\s+import\s+(.+)$/);

          if (fromMatch) {
            const rawMod = fromMatch[1]!.trim();
            const rawSpecs = fromMatch[2]!.replace(/[()]/g, "").trim();
            const specifiers: ImportSpecifier[] = [];

            for (const part of rawSpecs.split(",")) {
              const cleaned = part.trim();

              if (!cleaned) continue;

              const asMatch = cleaned.match(
                /^([A-Za-z_*][A-Za-z0-9_]*)\s+as\s+([A-Za-z_][A-Za-z0-9_]*)$/,
              );

              if (asMatch) {
                specifiers.push({
                  imported: asMatch[1]!,
                  local: asMatch[2]!,
                  kind: asMatch[1] === "*" ? "namespace" : "named",
                  isTypeOnly: false,
                });
              } else {
                specifiers.push({
                  imported: cleaned,
                  local: cleaned,
                  kind: cleaned === "*" ? "namespace" : "named",
                  isTypeOnly: false,
                });
              }
            }

            // Try resolving module directly, or from . import submodule
            let resolvedPath = resolvePythonModule(filePath, rawMod, knownPaths);

            if (!resolvedPath && specifiers.length === 1 && rawMod.startsWith(".")) {
              const subSpec = `${rawMod}${rawMod.endsWith(".") ? "" : "."}${specifiers[0]!.imported}`;
              resolvedPath = resolvePythonModule(filePath, subSpec, knownPaths);
            }

            specifiers.sort((a, b) => compareStrings(a.local, b.local));
            imports.push({
              specifier: rawMod,
              resolvedModuleId: resolvedPath ? makeModuleId(resolvedPath) : null,
              isExternal: resolvedPath === null && !rawMod.startsWith("."),
              isTypeOnly: false,
              specifiers,
              span: makeSpan(filePath, blk.line.startLine, blk.line.endLine),
            });
            continue;
          }

          // `import a.b as c, d`
          const impMatch = text.match(/^import\s+(.+)$/);

          if (impMatch) {
            for (const part of impMatch[1]!.split(",")) {
              const cleaned = part.trim();

              if (!cleaned) continue;

              const asMatch = cleaned.match(
                /^([A-Za-z_][A-Za-z0-9_.]*)\s+as\s+([A-Za-z_][A-Za-z0-9_]*)$/,
              );

              const spec = asMatch ? asMatch[1]! : cleaned;
              const local = asMatch ? asMatch[2]! : (spec.split(".").pop() ?? spec);
              const resolvedPath = resolvePythonModule(filePath, spec, knownPaths);
              imports.push({
                specifier: spec,
                resolvedModuleId: resolvedPath ? makeModuleId(resolvedPath) : null,
                isExternal: resolvedPath === null,
                isTypeOnly: false,
                specifiers: [{ imported: "*", local, kind: "namespace", isTypeOnly: false }],
                span: makeSpan(filePath, blk.line.startLine, blk.line.endLine),
              });
            }

            continue;
          }
        }

        // `class Foo(Base):`
        const classMatch = text.match(/^class\s+([A-Za-z_][A-Za-z0-9_]*)\b.*:$/);

        if (classMatch && !parentClass) {
          const name = classMatch[1]!;
          const id = makeSymbolId(filePath, name);
          const exported = !name.startsWith("_");

          const classDraft: PySymbolDraft = {
            id,
            moduleId,
            filePath,
            name,
            qualifiedName: name,
            kind: "class",
            exported,
            isAsync: false,
            parentSymbolId: null,
            parameters: [],
            returnType: null,
            span,
            body: [],
          };

          drafts.push(classDraft);
          localByName.set(name, id);
          classMethods.set(id, new Map());

          if (exported) {
            exports.push({
              name,
              localName: name,
              symbolId: id,
              kind: "named",
              fromSpecifier: null,
              span,
            });
          }

          visitTopLevel(blk.children, classDraft);
          continue;
        }

        // `[async] def foo(a, b) -> Ret:`
        const fnMatch = text.match(
          /^(async\s+)?def\s+([A-Za-z_][A-Za-z0-9_]*)\s*\(([^)]*)\)\s*(?:->\s*([^:]+))?:$/,
        );

        if (fnMatch) {
          const isAsync = Boolean(fnMatch[1]);
          const name = fnMatch[2]!;
          const params = splitParams(fnMatch[3] ?? "");
          const retType = fnMatch[4]?.trim() || null;
          const qualifiedName = parentClass ? `${parentClass.name}.${name}` : name;
          const id = makeSymbolId(filePath, qualifiedName);

          const kind: SymbolKind = parentClass
            ? name === "__init__"
              ? "constructor"
              : "method"
            : "function";

          const exported = parentClass
            ? parentClass.exported && !name.startsWith("_")
            : !name.startsWith("_");

          const draft: PySymbolDraft = {
            id,
            moduleId,
            filePath,
            name,
            qualifiedName,
            kind,
            exported,
            isAsync,
            parentSymbolId: parentClass?.id ?? null,
            parameters: params,
            returnType: retType,
            span,
            body: blk.children,
          };

          drafts.push(draft);

          if (parentClass) {
            classMethods.get(parentClass.id)?.set(name, id);
          } else {
            localByName.set(name, id);

            if (exported) {
              exports.push({
                name,
                localName: name,
                symbolId: id,
                kind: "named",
                fromSpecifier: null,
                span,
              });
            }
          }
        }
      }
    };

    visitTopLevel(blocks, null);

    const ctx: PyFileContext = {
      path: filePath,
      moduleId,
      lineCount,
      imports,
      exports,
      drafts,
      localByName,
      classMethods,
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
        const merged = [...new Set([...existing.specifiers, ...names])].sort(compareStrings);
        moduleEdgeMap.set(edgeId, {
          ...existing,
          specifiers: merged,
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

  const draftById = new Map<string, PySymbolDraft>();

  for (const ctx of contexts.values()) {
    for (const d of ctx.drafts) draftById.set(d.id, d);
  }

  // Build callEdges and CFGs
  const symbols: SymbolNode[] = [];
  const callEdgeMap = new Map<string, CallEdge>();

  for (const filePath of sortedPaths) {
    const ctx = contexts.get(filePath)!;

    // Build import binding lookup for this module
    const importedSymbolByLocal = new Map<string, string>();
    const importedModuleByAlias = new Map<string, PyFileContext>();

    for (const imp of ctx.imports) {
      if (!imp.resolvedModuleId) continue;
      const targetCtx = contextByModuleId.get(imp.resolvedModuleId);

      if (!targetCtx) continue;

      for (const spec of imp.specifiers) {
        if (spec.kind === "namespace") {
          importedModuleByAlias.set(spec.local, targetCtx);
        } else {
          const targetSymId = targetCtx.localByName.get(spec.imported);

          if (targetSymId) {
            importedSymbolByLocal.set(spec.local, targetSymId);
          }
        }
      }
    }

    for (const draft of ctx.drafts) {
      if (draft.kind === "class") {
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

      const resolveCallName = (callName: string, line: number, isAwait: boolean): SimpleCallRef => {
        let targetId: string | null = null;
        const parts = callName.split(".");

        if (parts.length === 1) {
          const single = parts[0]!;
          const local = ctx.localByName.get(single) ?? importedSymbolByLocal.get(single) ?? null;

          if (local) {
            const targetDraft = draftById.get(local);

            if (targetDraft?.kind === "class") {
              const targetCtx = contextByModuleId.get(targetDraft.moduleId);
              targetId =
                targetCtx?.classMethods.get(targetDraft.id)?.get("__init__") ?? targetDraft.id;
            } else {
              targetId = local;
            }
          }
        } else if (parts.length >= 2) {
          const head = parts[0]!;
          const member = parts[1]!;

          if ((head === "self" || head === "cls") && draft.parentSymbolId) {
            targetId = ctx.classMethods.get(draft.parentSymbolId)?.get(member) ?? null;
          } else {
            const modCtx = importedModuleByAlias.get(head);

            if (modCtx) {
              targetId = modCtx.localByName.get(member) ?? null;
            } else {
              const clsId = ctx.localByName.get(head) ?? importedSymbolByLocal.get(head);

              if (clsId) {
                const clsDraft = draftById.get(clsId);
                const clsCtx = clsDraft ? contextByModuleId.get(clsDraft.moduleId) : undefined;
                targetId = clsCtx?.classMethods.get(clsId)?.get(member) ?? null;
              }
            }
          }
        }

        if (targetId && targetId !== draft.id) {
          const targetDraft = draftById.get(targetId);

          if (targetDraft) {
            const edgeId = makeCallEdgeId(draft.id, targetDraft.id, line, callName);

            if (!callEdgeMap.has(edgeId)) {
              callEdgeMap.set(edgeId, {
                id: edgeId,
                fromSymbolId: draft.id,
                toSymbolId: targetDraft.id,
                fromModuleId: draft.moduleId,
                toModuleId: targetDraft.moduleId,
                callSiteName: callName,
                isCrossFile: draft.moduleId !== targetDraft.moduleId,
                isAsync: isAwait,
                line,
              });
            }
          }
        }

        return { symbolId: targetId, name: callName };
      };

      const convertBlocks = (blks: readonly PyBlock[]): GenericStmt[] => {
        const out: GenericStmt[] = [];

        for (let i = 0; i < blks.length; i += 1) {
          const blk = blks[i]!;
          const text = blk.line.text;
          const span = makeSpan(filePath, blk.line.startLine, blk.line.endLine);

          if (text === "pass" || text === "...") continue;

          if (text === "break") {
            out.push({ kind: "break", span });
            continue;
          }

          if (text === "continue") {
            out.push({ kind: "continue", span });
            continue;
          }

          if (text.startsWith("return ") || text === "return") {
            const isAwait = /\bawait\b/.test(text);
            const calls = extractCallSites(text);
            let best: SimpleCallRef | null = null;

            for (const c of calls) {
              const ref = resolveCallName(c, blk.line.startLine, isAwait);

              if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            }

            out.push({ kind: "return", label: text, span, call: best, isAwait });
            continue;
          }

          if (text.startsWith("raise ") || text === "raise") {
            out.push({ kind: "throw", label: text, span });
            continue;
          }

          // if / elif / else chain
          const ifMatch = text.match(/^if\s+(.+):$/);

          if (ifMatch) {
            type PyIfChainResult = { readonly stmt: GenericStmt; readonly consumedTo: number };

            const buildIfChain = (
              condition: string,
              thenBlocks: readonly PyBlock[],
              ifSpan: SourceSpan,
              nextIdx: number,
            ): PyIfChainResult => {
              const condIsAwait = /\bawait\b/.test(condition);

              for (const c of extractCallSites(condition)) {
                resolveCallName(c, ifSpan.startLine, condIsAwait);
              }

              let idx = nextIdx;
              let elseBranch: GenericStmt[] = [];

              if (idx < blks.length) {
                const nextText = blks[idx]!.line.text;
                const elifMatch = nextText.match(/^elif\s+(.+):$/);

                if (elifMatch) {
                  const sub = buildIfChain(
                    elifMatch[1]!.trim(),
                    blks[idx]!.children,
                    makeSpan(filePath, blks[idx]!.line.startLine, blks[idx]!.line.endLine),
                    idx + 1,
                  );

                  elseBranch = [sub.stmt];
                  idx = sub.consumedTo;
                } else if (/^else\s*:$/.test(nextText)) {
                  elseBranch = convertBlocks(blks[idx]!.children);
                  idx += 1;
                }
              }

              return {
                stmt: {
                  kind: "if",
                  condition,
                  span: ifSpan,
                  thenBranch: convertBlocks(thenBlocks),
                  elseBranch,
                },
                consumedTo: idx,
              };
            };

            const chain = buildIfChain(ifMatch[1]!.trim(), blk.children, span, i + 1);
            out.push(chain.stmt);
            i = chain.consumedTo - 1;
            continue;
          }

          // match / case
          const matchHeader = text.match(/^match\s+(.+):$/);

          if (matchHeader) {
            const cases = blk.children.map((cBlk) => {
              const cMatch = cBlk.line.text.match(/^case\s+(.+):$/);
              const rawPat = cMatch ? cMatch[1]!.trim() : cBlk.line.text;
              const isDefault = rawPat === "_";

              return {
                label: isDefault ? "default" : `case ${rawPat}`,
                isDefault,
                body: convertBlocks(cBlk.children),
              };
            });

            out.push({
              kind: "switch",
              expression: matchHeader[1]!.trim(),
              span,
              cases,
            });
            continue;
          }

          // for / async for / while
          const loopMatch = text.match(/^(?:async\s+)?(for|while)\s+(.+):$/);

          if (loopMatch) {
            const headerExpr = loopMatch[2]!.trim();
            const isAwaitLoop = /\bawait\b|^async\s+for/.test(text);

            for (const c of extractCallSites(headerExpr)) {
              resolveCallName(c, blk.line.startLine, isAwaitLoop);
            }

            out.push({
              kind: "loop",
              header: `${loopMatch[1]!} ${headerExpr}`,
              span,
              body: convertBlocks(blk.children),
            });
            continue;
          }

          // try / except / finally
          if (/^try\s*:$/.test(text)) {
            let catchLabel: string | null = null;
            let catchSpan: SourceSpan | null = null;
            const catchBody: GenericStmt[] = [];
            let finallySpan: SourceSpan | null = null;
            let finallyBody: GenericStmt[] = [];

            let j = i + 1;

            while (j < blks.length) {
              const sib = blks[j]!;

              if (/^except\b.*:$/.test(sib.line.text)) {
                catchLabel = catchLabel
                  ? `${catchLabel} | ${sib.line.text.slice(0, -1)}`
                  : sib.line.text.slice(0, -1);
                catchSpan = catchSpan ?? makeSpan(filePath, sib.line.startLine, sib.line.endLine);
                catchBody.push(...convertBlocks(sib.children));
                j += 1;
              } else if (/^else\s*:$/.test(sib.line.text)) {
                // Python try/else runs if no exception; attach at end of try
                j += 1;
              } else if (/^finally\s*:$/.test(sib.line.text)) {
                finallySpan = makeSpan(filePath, sib.line.startLine, sib.line.endLine);
                finallyBody = convertBlocks(sib.children);
                j += 1;
              } else {
                break;
              }
            }

            out.push({
              kind: "try",
              span,
              tryBody: convertBlocks(blk.children),
              catchLabel,
              catchSpan,
              catchBody,
              finallySpan,
              finallyBody,
            });
            i = j - 1;
            continue;
          }

          // with / async with — emit header + children
          if (/^(?:async\s+)?with\s+.+:$/.test(text)) {
            const isAwait = /\bawait\b|^async\s+with/.test(text);
            const calls = extractCallSites(text);
            let best: SimpleCallRef | null = null;

            for (const c of calls) {
              const ref = resolveCallName(c, blk.line.startLine, isAwait);

              if (!best || (!best.symbolId && ref.symbolId)) best = ref;
            }

            out.push({ kind: "process", label: text.slice(0, -1), span, call: best, isAwait });
            out.push(...convertBlocks(blk.children));
            continue;
          }

          // Skip nested def/class declarations inside functions for CFG cleanliness
          if (/^(?:async\s+)?def\s+|^class\s+|^@/.test(text)) {
            continue;
          }

          const isAwait = /\bawait\b/.test(text);
          const calls = extractCallSites(text);
          let best: SimpleCallRef | null = null;

          for (const c of calls) {
            const ref = resolveCallName(c, blk.line.startLine, isAwait);

            if (!best || (!best.symbolId && ref.symbolId)) best = ref;
          }

          out.push({ kind: "process", label: text, span, call: best, isAwait });
        }

        return out;
      };

      const stmts = convertBlocks(draft.body);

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
      language: "python",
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
    language: "python",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    diagnostics,
  };
}
