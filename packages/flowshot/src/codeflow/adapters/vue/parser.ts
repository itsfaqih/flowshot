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

interface VueParsedFile {
  readonly path: string;
  readonly moduleId: string;
  readonly componentName: string;
  readonly componentId: string;
  readonly lineCount: number;
  readonly templateContent: string;
  readonly templateStartLine: number;
  readonly scriptSourceFile: ts.SourceFile | null;
  readonly imports: ModuleImport[];
  readonly props: string[];
  readonly emits: string[];
  readonly hooks: string[];
  readonly importedComponentsByName: Map<string, string>; // PascalCase or camel/kebab -> resolved moduleId
}

const VUE_HOOKS = new Set([
  "ref",
  "reactive",
  "computed",
  "watch",
  "watchEffect",
  "onMounted",
  "onUnmounted",
  "onUpdated",
  "provide",
  "inject",
  "toRefs",
]);

function kebabToPascal(name: string): string {
  return name
    .split("-")
    .filter((p) => p.length > 0)
    .map((p) => p[0]!.toUpperCase() + p.slice(1))
    .join("");
}

function fileStemToComponentName(filePath: string): string {
  const base = getBaseName(filePath).replace(/\.vue$/i, "");

  return kebabToPascal(base.replace(/[^A-Za-z0-9-]+/g, "-")) || "Component";
}

function resolveVueRelative(
  fromFilePath: string,
  specifier: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  if (!specifier.startsWith(".") && !specifier.startsWith("@/")) return null;
  const cleaned = specifier.startsWith("@/") ? `src/${specifier.slice(2)}` : specifier;
  const dir = getDirectory(fromFilePath);
  const raw = specifier.startsWith("@/") ? cleaned : dir === "." ? cleaned : `${dir}/${cleaned}`;
  const norm = normalizePath(raw);
  const candidates = [norm, `${norm}.vue`, `${norm}.ts`, `${norm}.js`, `${norm}/index.vue`];

  for (const c of candidates) {
    if (knownPaths.has(c)) return c;
  }

  return null;
}

function extractSfcBlock(
  content: string,
  tag: "template" | "script",
): { readonly body: string; readonly startLine: number } | null {
  const regex =
    tag === "template"
      ? /<template(?:\s[^>]*)?>([\s\S]*)<\/template>/i
      : /<script(?:\s[^>]*)?>([\s\S]*?)<\/script>/i;

  const match = regex.exec(content);

  if (!match) return null;
  const prefix = content.slice(0, match.index + match[0].indexOf(">") + 1);
  const startLine = prefix.split(/\r?\n/).length;

  return { body: match[1] ?? "", startLine };
}

function lineAtOffset(text: string, offset: number, baseLine: number): number {
  let count = baseLine;

  for (let i = 0; i < offset && i < text.length; i += 1) {
    if (text[i] === "\n") count += 1;
  }

  return count;
}

function parseAttributes(
  rawAttrs: string,
): Array<{ readonly name: string; readonly value: string | null }> {
  const attrs: Array<{ name: string; value: string | null }> = [];
  const regex = /([:@#]?[A-Za-z0-9_.:-]+)(?:\s*=\s*(?:"([^"]*)"|'([^']*)'))?/g;
  let match: RegExpExecArray | null;

  while ((match = regex.exec(rawAttrs)) !== null) {
    attrs.push({
      name: match[1]!,
      value: match[2] ?? match[3] ?? null,
    });
  }

  return attrs;
}

function compact(text: string, max = 44): string {
  const c = text.replace(/\s+/g, " ").trim();

  return c.length <= max ? c : `${c.slice(0, max - 1).trimEnd()}…`;
}

export function analyzeVueFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  const canonical = files
    .map((f) => ({ path: normalizePath(f.path), content: f.content }))
    .sort((a, b) => compareStrings(a.path, b.path));

  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonical) fileByPath.set(f.path, f);
  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const parsedByModuleId = new Map<string, VueParsedFile>();
  const parsedList: VueParsedFile[] = [];

  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath)!;
    const moduleId = makeModuleId(filePath);
    const componentName = fileStemToComponentName(filePath);
    const componentId = makeComponentId(filePath, componentName);
    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    const tmpl = extractSfcBlock(file.content, "template");
    const script = extractSfcBlock(file.content, "script");

    const imports: ModuleImport[] = [];
    const props = new Set<string>();
    const emits = new Set<string>();
    const hooks = new Set<string>();
    const importedComponentsByName = new Map<string, string>();
    let scriptSourceFile: ts.SourceFile | null = null;

    if (script) {
      // Pad leading newlines so line numbers align 1:1 with the .vue file
      const padded = `${"\n".repeat(Math.max(0, script.startLine - 1))}${script.body}`;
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
          const resolved = resolveVueRelative(filePath, specifier, knownPaths);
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

          const startLine =
            scriptSourceFile.getLineAndCharacterOfPosition(stmt.getStart(scriptSourceFile)).line +
            1;

          const endLine = scriptSourceFile.getLineAndCharacterOfPosition(stmt.getEnd()).line + 1;
          imports.push({
            specifier,
            resolvedModuleId,
            isExternal: resolvedModuleId === null && !specifier.startsWith("."),
            isTypeOnly: Boolean(clause?.isTypeOnly),
            specifiers: specifiers.sort((a, b) => compareStrings(a.local, b.local)),
            span: { file: filePath, startLine, startCol: 1, endLine, endCol: 1 },
          });
        }
      }

      // Scan script AST for defineProps, defineEmits, Vue composables/hooks, and dynamic `import()`
      const scanScript = (node: ts.Node): void => {
        if (
          ts.isCallExpression(node) &&
          node.expression.kind === ts.SyntaxKind.ImportKeyword &&
          node.arguments[0] !== undefined &&
          ts.isStringLiteral(node.arguments[0])
        ) {
          const specifier = node.arguments[0].text;
          const resolved = resolveVueRelative(filePath, specifier, knownPaths);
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

        if (ts.isCallExpression(node) && ts.isIdentifier(node.expression)) {
          const fn = node.expression.text;

          if (VUE_HOOKS.has(fn) || /^use[A-Z]/.test(fn)) {
            hooks.add(fn);
          }

          if (fn === "defineProps") {
            // defineProps<{ title: string; count: number }>()
            if (node.typeArguments?.[0] && ts.isTypeLiteralNode(node.typeArguments[0])) {
              for (const member of node.typeArguments[0].members) {
                if (member.name) props.add(member.name.getText(scriptSourceFile!).trim());
              }
            } else if (node.arguments[0] && ts.isArrayLiteralExpression(node.arguments[0])) {
              for (const el of node.arguments[0].elements) {
                if (ts.isStringLiteral(el)) props.add(el.text);
              }
            } else if (node.arguments[0] && ts.isObjectLiteralExpression(node.arguments[0])) {
              for (const p of node.arguments[0].properties) {
                if (p.name) props.add(p.name.getText(scriptSourceFile!).trim());
              }
            }
          }

          if (fn === "defineEmits") {
            if (node.arguments[0] && ts.isArrayLiteralExpression(node.arguments[0])) {
              for (const el of node.arguments[0].elements) {
                if (ts.isStringLiteral(el)) emits.add(el.text);
              }
            } else if (node.typeArguments?.[0] && ts.isTypeLiteralNode(node.typeArguments[0])) {
              for (const member of node.typeArguments[0].members) {
                if (ts.isCallSignatureDeclaration(member) && member.parameters[0]?.type) {
                  const raw = member.parameters[0].type
                    .getText(scriptSourceFile!)
                    .replace(/['"]/g, "");

                  if (raw) emits.add(raw);
                }
              }
            }
          }
        }

        ts.forEachChild(node, scanScript);
      };

      scanScript(scriptSourceFile);
    }

    const parsed: VueParsedFile = {
      path: filePath,
      moduleId,
      componentName,
      componentId,
      lineCount,
      templateContent: tmpl?.body ?? "",
      templateStartLine: tmpl?.startLine ?? 1,
      scriptSourceFile,
      imports,
      props: [...props].sort(compareStrings),
      emits: [...emits].sort(compareStrings),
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
    // Module edges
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

    // Extract script functions as symbols + CFGs so Code Flow L1/L2 also works on .vue files!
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
        } else if (ts.isVariableStatement(stmt)) {
          for (const decl of stmt.declarationList.declarations) {
            if (
              ts.isIdentifier(decl.name) &&
              decl.initializer &&
              (ts.isArrowFunction(decl.initializer) || ts.isFunctionExpression(decl.initializer))
            ) {
              const name = decl.name.text;
              const id = makeSymbolId(parsed.path, name);
              const start = sf.getLineAndCharacterOfPosition(decl.getStart(sf)).line + 1;
              const end = sf.getLineAndCharacterOfPosition(decl.getEnd()).line + 1;
              fnDecls.push({
                name,
                id,
                isAsync: Boolean(
                  ts
                    .getModifiers(decl.initializer)
                    ?.some((m) => m.kind === ts.SyntaxKind.AsyncKeyword),
                ),
                params: decl.initializer.parameters.map((p) => p.name.getText(sf).trim()),
                body: decl.initializer.body,
                span: { file: parsed.path, startLine: start, startCol: 1, endLine: end, endCol: 1 },
              });
              localFnMap.set(name, id);
            }
          }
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

    // Parse Vue <template> into renderNodes + componentEdges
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
      detail: `Vue SFC ${parsed.componentName}`,
    });

    // Stack of open template elements tracking the active parent renderNodeId and context
    interface StackEntry {
      readonly tag: string;
      readonly renderId: string;
      readonly kind: ComponentRenderKind;
      readonly condition: string | null;
    }

    const stack: StackEntry[] = [
      { tag: "__root__", renderId: rootRenderId, kind: "direct", condition: null },
    ];

    const cleanedTemplate = parsed.templateContent.replace(/<!--[\s\S]*?-->/g, (m) =>
      m.replace(/[^\n]/g, " "),
    );

    const tagRegex = /<(\/?)([A-Za-z][A-Za-z0-9:_-]*)([^>]*?)(\/?)>/g;
    let match: RegExpExecArray | null;

    while ((match = tagRegex.exec(cleanedTemplate)) !== null) {
      const isClosing = match[1] === "/";
      const rawTag = match[2]!;
      const rawAttrs = match[3] ?? "";
      const isSelfClosing = match[4] === "/" || /^(img|br|hr|input|meta|link)$/i.test(rawTag);

      if (isClosing) {
        for (let s = stack.length - 1; s >= 1; s -= 1) {
          if (stack[s]!.tag === rawTag) {
            stack.length = s;
            break;
          }
        }

        continue;
      }

      const top = stack[stack.length - 1]!;
      const line = lineAtOffset(cleanedTemplate, match.index, parsed.templateStartLine);

      const span: SourceSpan = {
        file: parsed.path,
        startLine: line,
        startCol: 1,
        endLine: line,
        endCol: 1,
      };

      const attrs = parseAttributes(rawAttrs);

      const vIf = attrs.find(
        (a) =>
          a.name === "v-if" || a.name === "v-else-if" || a.name === "v-else" || a.name === "v-show",
      );

      const vFor = attrs.find((a) => a.name === "v-for");

      let parentId = top.renderId;
      let activeKind: ComponentRenderKind = top.kind;
      let activeCond: string | null = top.condition;

      if (vIf) {
        const condText = vIf.name === "v-else" ? "else" : (vIf.value ?? vIf.name);
        const condId = addRenderNode("condition", `${vIf.name}="${condText}"`, span);
        addRenderEdge(parentId, condId, vIf.name === "v-else" ? "else" : "if", "dashed");
        parentId = condId;
        activeKind = "conditional";
        activeCond = condText;
      }

      if (vFor) {
        const forText = vFor.value ?? "item in items";
        const loopId = addRenderNode("loop", `v-for="${forText}"`, span);
        addRenderEdge(parentId, loopId, "each", "solid");
        parentId = loopId;
        activeKind = "loop";
        activeCond = forText;
      }

      // `<slot name="...">`
      if (rawTag === "slot") {
        const slotName = attrs.find((a) => a.name === "name")?.value ?? "default";
        slots.add(slotName);
        const slotId = addRenderNode("slot", `<slot name="${slotName}" />`, span);
        addRenderEdge(parentId, slotId, "slot", "dashed");

        if (!isSelfClosing) {
          stack.push({ tag: rawTag, renderId: slotId, kind: activeKind, condition: activeCond });
        }

        continue;
      }

      // Check if this tag is a component (PascalCase, matches imported kebab-case, or `<component :is="...">`)
      const pascalCandidate = kebabToPascal(rawTag);

      const importedModId =
        parsed.importedComponentsByName.get(rawTag) ??
        parsed.importedComponentsByName.get(pascalCandidate) ??
        null;

      const isDynamic = rawTag === "component";

      const isCustomComponent =
        isDynamic ||
        importedModId !== null ||
        /^[A-Z]/.test(rawTag) ||
        (rawTag.includes("-") && !rawTag.startsWith("v-"));

      if (isCustomComponent) {
        const targetParsed = importedModId ? parsedByModuleId.get(importedModId) : undefined;

        const displayName = isDynamic
          ? `component:${attrs.find((a) => a.name === ":is" || a.name === "is")?.value ?? "dynamic"}`
          : (targetParsed?.componentName ?? pascalCandidate);

        const propsPassed = attrs
          .map((a) => a.name)
          .filter((n) => !n.startsWith("v-") && n !== "key" && n !== ":key")
          .sort(compareStrings);

        const propsSummary =
          propsPassed.length > 0
            ? ` (${propsPassed.slice(0, 3).join(", ")}${propsPassed.length > 3 ? ", …" : ""})`
            : "";

        const childRenderId = addRenderNode("child", `<${displayName}${propsSummary} />`, span, {
          targetComponentId: targetParsed?.componentId ?? null,
          targetComponentName: displayName,
        });

        addRenderEdge(
          parentId,
          childRenderId,
          isDynamic ? "dynamic" : null,
          activeKind === "conditional" || isDynamic ? "dashed" : "solid",
        );

        const edgeKind: ComponentRenderKind = isDynamic ? "dynamic" : activeKind;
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
              condition: activeCond,
              propsPassed,
              line,
              isExternal: targetId === null,
            });
          }
        }

        if (!isSelfClosing) {
          stack.push({ tag: rawTag, renderId: childRenderId, kind: "direct", condition: null });
        }
      } else if (!isSelfClosing) {
        stack.push({ tag: rawTag, renderId: parentId, kind: activeKind, condition: activeCond });
      }
    }

    components.push({
      id: parsed.componentId,
      moduleId: parsed.moduleId,
      name: parsed.componentName,
      framework: "vue",
      props: parsed.props,
      emits: parsed.emits,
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
      language: "vue",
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
    language: "vue",
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components,
    componentEdges,
    diagnostics,
  };
}
