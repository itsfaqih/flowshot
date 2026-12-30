import ts from "ts-ast";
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
  ComponentRenderKind,
  ComponentRenderNode,
  ImportSpecifier,
  ModuleEdge,
  ModuleExport,
  ModuleImport,
  ModuleNode,
  SourceSpan,
  SymbolNode,
  VirtualFile,
} from "../../core/ir.ts";
import { buildControlFlowGraph } from "../typescript/cfg.ts";

interface SvelteParsedFile {
  readonly path: string;
  readonly moduleId: string;
  readonly componentName: string;
  readonly componentId: string;
  readonly lineCount: number;
  readonly markupContent: string;
  readonly scriptSourceFile: ts.SourceFile | null;
  readonly imports: ModuleImport[];
  readonly props: string[];
  readonly hooks: string[];
  readonly importedComponentsByName: Map<string, string>;
}

const SVELTE_RUNES_AND_HOOKS = new Set([
  "$state",
  "$derived",
  "$effect",
  "$props",
  "$bindable",
  "onMount",
  "onDestroy",
  "beforeUpdate",
  "afterUpdate",
  "createEventDispatcher",
  "getContext",
  "setContext",
  "writable",
  "readable",
  "derived",
]);

function fileStemToComponentName(filePath: string): string {
  const base = getBaseName(filePath).replace(/\.svelte$/i, "");

  return (
    base
      .replace(/^\+/, "")
      .split(/[^A-Za-z0-9]+/)
      .filter((p) => p.length > 0)
      .map((p) => p[0]!.toUpperCase() + p.slice(1))
      .join("") || "SvelteComponent"
  );
}

function resolveSvelteRelative(
  fromFilePath: string,
  specifier: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  if (!specifier.startsWith(".") && !specifier.startsWith("$lib/")) return null;
  const cleaned = specifier.startsWith("$lib/") ? `src/lib/${specifier.slice(5)}` : specifier;
  const dir = getDirectory(fromFilePath);
  const raw = specifier.startsWith("$lib/") ? cleaned : dir === "." ? cleaned : `${dir}/${cleaned}`;
  const norm = normalizePath(raw);
  const candidates = [norm, `${norm}.svelte`, `${norm}.ts`, `${norm}.js`];

  for (const c of candidates) {
    if (knownPaths.has(c)) return c;
  }

  return null;
}

function compact(text: string, max = 44): string {
  const c = text.replace(/\s+/g, " ").trim();

  return c.length <= max ? c : `${c.slice(0, max - 1).trimEnd()}…`;
}

function lineAtOffset(text: string, offset: number): number {
  let count = 1;

  for (let i = 0; i < offset && i < text.length; i += 1) {
    if (text[i] === "\n") count += 1;
  }

  return count;
}

function parsePropNames(rawAttrs: string): string[] {
  const names = new Set<string>();
  const attrRegex = /([A-Za-z0-9_:-]+)\s*=|\{\s*([A-Za-z_][A-Za-z0-9_]*)\s*\}/g;
  let m: RegExpExecArray | null;

  while ((m = attrRegex.exec(rawAttrs)) !== null) {
    const name = m[1] ?? m[2];

    if (name && name !== "class" && name !== "style") {
      names.add(name);
    }
  }

  return [...names].sort(compareStrings);
}

export function analyzeSvelteFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const canonical = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonical) fileByPath.set(f.path, f);
  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const parsedByModuleId = new Map<string, SvelteParsedFile>();
  const parsedList: SvelteParsedFile[] = [];

  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath)!;
    const moduleId = makeModuleId(filePath);
    const componentName = fileStemToComponentName(filePath);
    const componentId = makeComponentId(filePath, componentName);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    // Extract primary <script> block while keeping markup line numbers intact
    const scriptMatch = /<script(?:\s[^>]*)?>([\s\S]*?)<\/script>/i.exec(file.content);

    const markupContent = file.content
      .replace(/<script(?:\s[^>]*)?>[\s\S]*?<\/script>/gi, (m) => m.replace(/[^\n]/g, " "))
      .replace(/<style(?:\s[^>]*)?>[\s\S]*?<\/style>/gi, (m) => m.replace(/[^\n]/g, " "))
      .replace(/<!--[\s\S]*?-->/g, (m) => m.replace(/[^\n]/g, " "));

    const imports: ModuleImport[] = [];
    const props = new Set<string>();
    const hooks = new Set<string>();
    const importedComponentsByName = new Map<string, string>();
    let scriptSourceFile: ts.SourceFile | null = null;

    if (scriptMatch) {
      const prefix = file.content.slice(0, scriptMatch.index + scriptMatch[0].indexOf(">") + 1);
      const startLine = prefix.split(/\r?\n/).length;
      const padded = `${"\n".repeat(Math.max(0, startLine - 1))}${scriptMatch[1] ?? ""}`;
      scriptSourceFile = ts.createSourceFile(
        `${filePath}.ts`,
        padded,
        ts.ScriptTarget.Latest,
        true,
        ts.ScriptKind.TS,
      );

      for (const stmt of scriptSourceFile.statements) {
        if (ts.isImportDeclaration(stmt) && ts.isStringLiteral(stmt.moduleSpecifier)) {
          const specifier = stmt.moduleSpecifier.text;
          const resolved = resolveSvelteRelative(filePath, specifier, knownPaths);
          const resolvedModuleId = resolved ? makeModuleId(resolved) : null;
          const specifiers: ImportSpecifier[] = [];
          const clause = stmt.importClause;

          if (clause?.name) {
            specifiers.push({
              imported: "default",
              local: clause.name.text,
              kind: "default",
              isTypeOnly: Boolean(clause.isTypeOnly),
            });

            if (resolvedModuleId) {
              importedComponentsByName.set(clause.name.text, resolvedModuleId);
            }
          }

          if (clause?.namedBindings && ts.isNamedImports(clause.namedBindings)) {
            for (const el of clause.namedBindings.elements) {
              specifiers.push({
                imported: el.propertyName ? el.propertyName.text : el.name.text,
                local: el.name.text,
                kind: "named",
                isTypeOnly: Boolean(clause.isTypeOnly || el.isTypeOnly),
              });

              if (resolvedModuleId) {
                importedComponentsByName.set(el.name.text, resolvedModuleId);
              }
            }
          }

          const sLine =
            scriptSourceFile.getLineAndCharacterOfPosition(stmt.getStart(scriptSourceFile)).line +
            1;

          const eLine = scriptSourceFile.getLineAndCharacterOfPosition(stmt.getEnd()).line + 1;
          imports.push({
            specifier,
            resolvedModuleId,
            isExternal: resolvedModuleId === null && !specifier.startsWith("."),
            isTypeOnly: Boolean(clause?.isTypeOnly),
            specifiers: specifiers.sort((a, b) => compareStrings(a.local, b.local)),
            span: { file: filePath, startLine: sLine, startCol: 1, endLine: eLine, endCol: 1 },
          });
        }

        // Svelte 4 `export let propName`
        if (
          ts.isVariableStatement(stmt) &&
          ts.getModifiers(stmt)?.some((m) => m.kind === ts.SyntaxKind.ExportKeyword)
        ) {
          for (const decl of stmt.declarationList.declarations) {
            if (ts.isIdentifier(decl.name)) props.add(decl.name.text);
          }
        }
      }

      // Svelte 5 runes (`let { a, b } = $props()`, `$state`, `$derived`, `$effect`), hooks, & dynamic `import()`
      const scanScript = (node: ts.Node): void => {
        if (
          ts.isCallExpression(node) &&
          node.expression.kind === ts.SyntaxKind.ImportKeyword &&
          node.arguments[0] !== undefined &&
          ts.isStringLiteral(node.arguments[0])
        ) {
          const specifier = node.arguments[0].text;
          const resolved = resolveSvelteRelative(filePath, specifier, knownPaths);
          const resolvedModuleId = resolved ? makeModuleId(resolved) : null;

          const sLine =
            scriptSourceFile!.getLineAndCharacterOfPosition(node.getStart(scriptSourceFile!)).line +
            1;

          const eLine = scriptSourceFile!.getLineAndCharacterOfPosition(node.getEnd()).line + 1;

          imports.push({
            specifier,
            resolvedModuleId,
            isExternal: resolvedModuleId === null && !specifier.startsWith("."),
            isTypeOnly: false,
            specifiers: [],
            span: { file: filePath, startLine: sLine, startCol: 1, endLine: eLine, endCol: 1 },
          });
        }

        if (
          ts.isVariableDeclaration(node) &&
          node.initializer &&
          ts.isCallExpression(node.initializer)
        ) {
          if (
            ts.isIdentifier(node.initializer.expression) &&
            node.initializer.expression.text === "$props"
          ) {
            hooks.add("$props");

            if (ts.isObjectBindingPattern(node.name)) {
              for (const el of node.name.elements) {
                props.add(el.name.getText(scriptSourceFile!).trim());
              }
            }
          }
        }

        if (ts.isCallExpression(node) && ts.isIdentifier(node.expression)) {
          const fn = node.expression.text;

          if (SVELTE_RUNES_AND_HOOKS.has(fn)) {
            hooks.add(fn);
          }
        }

        ts.forEachChild(node, scanScript);
      };

      scanScript(scriptSourceFile);
    }

    const parsed: SvelteParsedFile = {
      path: filePath,
      moduleId,
      componentName,
      componentId,
      lineCount,
      markupContent,
      scriptSourceFile,
      imports,
      props: [...props].sort(compareStrings),
      hooks: [...hooks].sort(compareStrings),
      importedComponentsByName,
    };

    parsedByModuleId.set(moduleId, parsed);
    parsedList.push(parsed);
  }

  const modules: ModuleNode[] = [];
  const moduleEdgeMap = new Map<string, ModuleEdge>();
  const symbols: SymbolNode[] = [];
  const callEdges: CallEdge[] = [];
  const components: ComponentNode[] = [];
  const componentEdges: ComponentEdge[] = [];
  const edgeDedup = new Set<string>();

  for (const parsed of parsedList) {
    for (const imp of parsed.imports) {
      if (!imp.resolvedModuleId || imp.resolvedModuleId === parsed.moduleId) continue;
      const edgeId = makeModuleEdgeId(parsed.moduleId, imp.resolvedModuleId, "import");

      if (!moduleEdgeMap.has(edgeId)) {
        moduleEdgeMap.set(edgeId, {
          id: edgeId,
          fromModuleId: parsed.moduleId,
          toModuleId: imp.resolvedModuleId,
          kind: "import",
          specifiers: imp.specifiers.map((s) => s.local),
          line: imp.span.startLine,
        });
      }
    }

    // Extract script functions as symbols + CFGs
    const modSymbolIds: string[] = [];
    const localFnMap = new Map<string, string>();

    if (parsed.scriptSourceFile) {
      const sf = parsed.scriptSourceFile;

      const fnDecls: Array<{
        readonly name: string;
        readonly id: string;
        readonly isAsync: boolean;
        readonly params: string[];
        readonly body: ts.ConciseBody;
        readonly span: SourceSpan;
      }> = [];

      for (const stmt of sf.statements) {
        if (ts.isFunctionDeclaration(stmt) && stmt.name && stmt.body) {
          const name = stmt.name.text;
          const id = makeSymbolId(parsed.path, name);
          const start = sf.getLineAndCharacterOfPosition(stmt.getStart(sf)).line + 1;
          const end = sf.getLineAndCharacterOfPosition(stmt.getEnd()).line + 1;
          fnDecls.push({
            name,
            id,
            isAsync: Boolean(
              ts.getModifiers(stmt)?.some((m) => m.kind === ts.SyntaxKind.AsyncKeyword),
            ),
            params: stmt.parameters.map((p) => p.name.getText(sf).trim()),
            body: stmt.body,
            span: { file: parsed.path, startLine: start, startCol: 1, endLine: end, endCol: 1 },
          });
          localFnMap.set(name, id);
        }
      }

      for (const fn of fnDecls) {
        modSymbolIds.push(fn.id);

        const resolveCall = (node: ts.CallExpression | ts.NewExpression) => {
          const callee = ts.isIdentifier(node.expression) ? node.expression.text : null;

          if (!callee) return null;
          const symId = localFnMap.get(callee) ?? null;

          if (symId && symId !== fn.id) {
            const line = sf.getLineAndCharacterOfPosition(node.getStart(sf)).line + 1;
            const cEdgeId = makeCallEdgeId(fn.id, symId, line, callee);

            if (!callEdges.some((e) => e.id === cEdgeId)) {
              callEdges.push({
                id: cEdgeId,
                fromSymbolId: fn.id,
                toSymbolId: symId,
                fromModuleId: parsed.moduleId,
                toModuleId: parsed.moduleId,
                callSiteName: callee,
                isCrossFile: false,
                isAsync: ts.isAwaitExpression(node.parent),
                line,
              });
            }
          }

          return { symbolId: symId, displayName: callee };
        };

        const cfg = buildControlFlowGraph({
          symbolId: fn.id,
          qualifiedName: `${parsed.componentName}.${fn.name}`,
          parameters: fn.params,
          body: fn.body,
          sourceFile: sf,
          filePath: parsed.path,
          resolveCall,
        });

        symbols.push({
          id: fn.id,
          moduleId: parsed.moduleId,
          name: fn.name,
          qualifiedName: `${parsed.componentName}.${fn.name}`,
          kind: "function",
          exported: false,
          isDefaultExport: false,
          isAsync: fn.isAsync,
          parentSymbolId: null,
          parameters: fn.params,
          returnType: null,
          span: fn.span,
          hasControlFlow: true,
          cfg,
        });
      }
    }

    // Parse Svelte markup: `{#if}`, `{#each}`, `{#await}`, `{:else}`, `{/if}`, `<Component />`, `<slot>`
    const renderNodes: ComponentRenderNode[] = [];
    const renderEdges: ComponentRenderEdge[] = [];
    const slots = new Set<string>();

    const addRenderNode = (
      kind: ComponentRenderNode["kind"],
      label: string,
      span: SourceSpan | null,
      opts?: {
        targetComponentId?: string | null;
        targetComponentName?: string | null;
        detail?: string | null;
      },
    ): string => {
      const id = makeComponentRenderNodeId(parsed.componentId, renderNodes.length, kind);
      renderNodes.push({
        id,
        kind,
        label: compact(label, 56),
        targetComponentId: opts?.targetComponentId ?? null,
        targetComponentName: opts?.targetComponentName ?? null,
        detail: opts?.detail ?? label,
        span,
      });

      return id;
    };

    const addRenderEdge = (
      from: string,
      to: string,
      label: string | null = null,
      style: "solid" | "dashed" = "solid",
    ) => {
      renderEdges.push({
        id: `${from}->${to}:${renderEdges.length}`,
        from,
        to,
        label: label ? compact(label, 28) : null,
        style,
      });
    };

    const rootSpan: SourceSpan = {
      file: parsed.path,
      startLine: 1,
      startCol: 1,
      endLine: Math.max(1, parsed.lineCount),
      endCol: 1,
    };

    const rootRenderId = addRenderNode("root", `<${parsed.componentName} />`, rootSpan, {
      detail: `Svelte component ${parsed.componentName}`,
    });

    interface BlockFrame {
      readonly frameKind: "root" | "block" | "component";
      readonly tag: string;
      readonly renderId: string;
      readonly parentRenderId: string;
      readonly renderKind: ComponentRenderKind;
      readonly condition: string | null;
      readonly branchLabel: string | null;
    }

    const stack: BlockFrame[] = [
      {
        frameKind: "root",
        tag: "__root__",
        renderId: rootRenderId,
        parentRenderId: rootRenderId,
        renderKind: "direct",
        condition: null,
        branchLabel: null,
      },
    ];

    const tokenRegex =
      /\{(#if|#each|#await|#key|#snippet|:else\s+if|:else|:then|:catch|\/if|\/each|\/await|\/key|\/snippet|@render)\b([^}]*)\}|<(\/?)([A-Za-z][A-Za-z0-9:._-]*)([^>]*?)(\/?)>/g;

    let m: RegExpExecArray | null;

    while ((m = tokenRegex.exec(parsed.markupContent)) !== null) {
      const line = lineAtOffset(parsed.markupContent, m.index);

      const span: SourceSpan = {
        file: parsed.path,
        startLine: line,
        startCol: 1,
        endLine: line,
        endCol: 1,
      };

      const top = stack[stack.length - 1]!;

      // Svelte template block `{#...}`, `{:...}`, `{/...}`, `{@render ...}`
      if (m[1]) {
        const directive = m[1].replace(/\s+/g, " ");
        const expr = (m[2] ?? "").trim();

        if (directive === "#if") {
          const condId = addRenderNode("condition", `{#if ${expr}}`, span);
          addRenderEdge(top.renderId, condId, top.branchLabel, "dashed");
          stack.push({
            frameKind: "block",
            tag: "if",
            renderId: condId,
            parentRenderId: top.renderId,
            renderKind: "conditional",
            condition: expr,
            branchLabel: "true",
          });
        } else if (directive === ":else if") {
          if (top.frameKind === "block" && top.tag === "if") {
            const condId = addRenderNode("condition", `{:else if ${expr}}`, span);
            addRenderEdge(top.parentRenderId, condId, "else if", "dashed");
            stack[stack.length - 1] = {
              ...top,
              renderId: condId,
              condition: expr,
              branchLabel: "true",
            };
          }
        } else if (directive === ":else") {
          if (top.frameKind === "block") {
            stack[stack.length - 1] = {
              ...top,
              condition: top.condition ? `!${top.condition}` : "else",
              branchLabel: "else",
            };
          }
        } else if (directive === "#each") {
          const loopId = addRenderNode("loop", `{#each ${expr}}`, span);
          addRenderEdge(top.renderId, loopId, top.branchLabel ?? "each", "solid");
          stack.push({
            frameKind: "block",
            tag: "each",
            renderId: loopId,
            parentRenderId: top.renderId,
            renderKind: "loop",
            condition: expr,
            branchLabel: "item",
          });
        } else if (directive === "#await") {
          const awaitId = addRenderNode("await", `{#await ${expr}}`, span);
          addRenderEdge(top.renderId, awaitId, top.branchLabel, "dashed");
          stack.push({
            frameKind: "block",
            tag: "await",
            renderId: awaitId,
            parentRenderId: top.renderId,
            renderKind: "async",
            condition: expr,
            branchLabel: "pending",
          });
        } else if (directive === ":then" || directive === ":catch") {
          if (top.frameKind === "block" && top.tag === "await") {
            stack[stack.length - 1] = {
              ...top,
              branchLabel: directive.slice(1),
            };
          }
        } else if (directive === "@render") {
          const slotName = expr.split("(")[0]?.trim() || "children";
          slots.add(slotName);
          const slotId = addRenderNode("slot", `{@render ${expr}}`, span);
          addRenderEdge(top.renderId, slotId, top.branchLabel ?? "render", "dashed");
        } else if (directive.startsWith("/")) {
          const closeKind = directive.slice(1);

          for (let s = stack.length - 1; s >= 1; s -= 1) {
            if (stack[s]!.frameKind === "block" && stack[s]!.tag === closeKind) {
              stack.length = s;
              break;
            }
          }
        }

        continue;
      }

      // HTML / Component tags
      const isClosing = m[3] === "/";
      const rawTag = m[4]!;
      const rawAttrs = m[5] ?? "";
      const isSelfClosing = m[6] === "/";

      if (isClosing) {
        if (top.frameKind === "component" && top.tag === rawTag) {
          stack.pop();
        }

        continue;
      }

      if (rawTag === "slot") {
        const nameMatch = /name\s*=\s*["']([^"']+)["']/.exec(rawAttrs);
        const slotName = nameMatch?.[1] ?? "default";
        slots.add(slotName);
        const slotId = addRenderNode("slot", `<slot name="${slotName}" />`, span);
        addRenderEdge(top.renderId, slotId, top.branchLabel ?? "slot", "dashed");
        continue;
      }

      const isDynamic = rawTag === "svelte:component";

      const isCustom =
        isDynamic || /^[A-Z]/.test(rawTag) || parsed.importedComponentsByName.has(rawTag);

      if (isCustom) {
        const importedModId = parsed.importedComponentsByName.get(rawTag) ?? null;
        const targetParsed = importedModId ? parsedByModuleId.get(importedModId) : undefined;

        const displayName = isDynamic
          ? "svelte:component"
          : (targetParsed?.componentName ?? rawTag);

        const propsPassed = parsePropNames(rawAttrs);

        const propsSummary =
          propsPassed.length > 0
            ? ` (${propsPassed.slice(0, 3).join(", ")}${propsPassed.length > 3 ? ", …" : ""})`
            : "";

        const childRenderId = addRenderNode("child", `<${displayName}${propsSummary} />`, span, {
          targetComponentId: targetParsed?.componentId ?? null,
          targetComponentName: displayName,
        });

        addRenderEdge(
          top.renderId,
          childRenderId,
          top.branchLabel,
          top.renderKind === "conditional" || top.renderKind === "async" || isDynamic
            ? "dashed"
            : "solid",
        );

        const edgeKind: ComponentRenderKind = isDynamic ? "dynamic" : top.renderKind;
        const targetId = targetParsed?.componentId ?? null;

        if (targetId !== parsed.componentId) {
          const edgeId = makeComponentEdgeId(
            parsed.componentId,
            targetId ?? `ext:${displayName}`,
            line,
            edgeKind,
          );

          if (!edgeDedup.has(edgeId)) {
            edgeDedup.add(edgeId);
            componentEdges.push({
              id: edgeId,
              fromComponentId: parsed.componentId,
              toComponentId: targetId,
              toComponentName: displayName,
              kind: edgeKind,
              condition: top.condition,
              propsPassed,
              line,
              isExternal: targetId === null,
            });
          }
        }

        if (!isSelfClosing) {
          stack.push({
            frameKind: "component",
            tag: rawTag,
            renderId: childRenderId,
            parentRenderId: top.renderId,
            renderKind: "direct",
            condition: null,
            branchLabel: null,
          });
        }
      }
    }

    components.push({
      id: parsed.componentId,
      moduleId: parsed.moduleId,
      name: parsed.componentName,
      framework: "svelte",
      props: parsed.props,
      emits: [],
      slots: [...slots].sort(compareStrings),
      hooks: parsed.hooks,
      symbolId: modSymbolIds[0] ?? null,
      exported: true,
      isDefaultExport: true,
      span: rootSpan,
      renderNodes,
      renderEdges,
    });

    const exports: ModuleExport[] = [
      {
        name: "default",
        localName: parsed.componentName,
        symbolId: modSymbolIds[0] ?? null,
        kind: "default",
        fromSpecifier: null,
        span: rootSpan,
      },
    ];

    modules.push({
      id: parsed.moduleId,
      path: parsed.path,
      directory: getDirectory(parsed.path),
      name: getBaseName(parsed.path),
      language: "svelte",
      lineCount: parsed.lineCount,
      imports: parsed.imports.sort(
        (a, b) => compareStrings(a.specifier, b.specifier) || a.span.startLine - b.span.startLine,
      ),
      exports,
      symbolIds: modSymbolIds.sort(compareStrings),
    });
  }

  const moduleEdges = [...moduleEdgeMap.values()].sort(
    (a, b) =>
      compareStrings(a.fromModuleId, b.fromModuleId) ||
      compareStrings(a.toModuleId, b.toModuleId) ||
      a.line - b.line,
  );

  symbols.sort((a, b) => compareStrings(a.id, b.id));
  callEdges.sort(
    (a, b) =>
      compareStrings(a.fromSymbolId, b.fromSymbolId) ||
      compareStrings(a.toSymbolId, b.toSymbolId) ||
      a.line - b.line,
  );
  components.sort((a, b) => compareStrings(a.id, b.id));
  componentEdges.sort(
    (a, b) =>
      compareStrings(a.fromComponentId, b.fromComponentId) ||
      compareStrings(a.toComponentId ?? a.toComponentName, b.toComponentId ?? b.toComponentName) ||
      a.line - b.line,
  );

  return {
    language: "svelte",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    diagnostics,
  };
}
