import ts from "ts-ast";
import {
  compareStrings,
  makeComponentEdgeId,
  makeComponentId,
  makeComponentRenderNodeId,
} from "../../core/id.ts";
import type {
  ComponentEdge,
  ComponentFramework,
  ComponentNode,
  ComponentRenderEdge,
  ComponentRenderKind,
  ComponentRenderNode,
  ModuleImport,
  SourceSpan,
} from "../../core/ir.ts";

export interface JsxFileInput {
  readonly path: string;
  readonly moduleId: string;
  readonly sourceFile: ts.SourceFile;
  readonly imports: readonly ModuleImport[];
  readonly symbolIdByName: ReadonlyMap<string, string>;
}

interface RawComponentCandidate {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly framework: ComponentFramework;
  readonly props: readonly string[];
  readonly hooks: readonly string[];
  readonly symbolId: string | null;
  readonly exported: boolean;
  readonly isDefaultExport: boolean;
  readonly span: SourceSpan;
  readonly body: ts.Node;
  readonly sourceFile: ts.SourceFile;
  readonly imports: readonly ModuleImport[];
}

const SOLID_CONTROL_FLOW_TAGS = new Set([
  "Show",
  "For",
  "Index",
  "Switch",
  "Match",
  "Suspense",
  "ErrorBoundary",
  "Portal",
  "Dynamic",
]);

const REACT_BOUNDARY_TAGS = new Set(["Suspense", "ErrorBoundary", "Fragment"]);

function getSpan(node: ts.Node, sourceFile: ts.SourceFile, filePath: string): SourceSpan {
  const start = sourceFile.getLineAndCharacterOfPosition(node.getStart(sourceFile));
  const end = sourceFile.getLineAndCharacterOfPosition(node.getEnd());

  return {
    file: filePath,
    startLine: start.line + 1,
    startCol: start.character + 1,
    endLine: end.line + 1,
    endCol: end.character + 1,
  };
}

function compact(text: string, max = 44): string {
  const clean = text.replace(/\s+/g, " ").trim();

  return clean.length <= max ? clean : `${clean.slice(0, max - 1).trimEnd()}…`;
}

function isPascalCase(name: string): boolean {
  return /^[A-Z][A-Za-z0-9_]*$/.test(name);
}

function containsJsx(node: ts.Node): boolean {
  let found = false;

  const visit = (n: ts.Node): void => {
    if (found) return;

    if (ts.isJsxElement(n) || ts.isJsxSelfClosingElement(n) || ts.isJsxFragment(n)) {
      found = true;

      return;
    }

    if (
      n !== node &&
      (ts.isFunctionDeclaration(n) ||
        ts.isFunctionExpression(n) ||
        ts.isArrowFunction(n) ||
        ts.isClassDeclaration(n))
    ) {
      return;
    }

    ts.forEachChild(n, visit);
  };

  visit(node);

  return found;
}

function detectFramework(
  imports: readonly ModuleImport[],
  sourceFile: ts.SourceFile,
): ComponentFramework | null {
  for (const imp of imports) {
    if (imp.specifier === "solid-js" || imp.specifier.startsWith("solid-js/")) {
      return "solid";
    }
  }

  for (const imp of imports) {
    if (
      imp.specifier === "react-native" ||
      imp.specifier.startsWith("react-native/") ||
      imp.specifier.startsWith("react-native-") ||
      imp.specifier === "expo" ||
      imp.specifier === "expo-router" ||
      imp.specifier.startsWith("expo-") ||
      imp.specifier.startsWith("@react-navigation/")
    ) {
      return "react-native";
    }
  }

  for (const imp of imports) {
    if (
      imp.specifier === "react" ||
      imp.specifier.startsWith("react/") ||
      imp.specifier === "react-dom" ||
      imp.specifier.startsWith("react-dom/") ||
      imp.specifier === "preact" ||
      imp.specifier.startsWith("preact/")
    ) {
      return "react";
    }
  }

  // Check if Solid control-flow tags appear without explicit react import
  let hasSolidTag = false;
  let hasAnyJsx = false;

  const scan = (n: ts.Node): void => {
    if (ts.isJsxOpeningElement(n) || ts.isJsxSelfClosingElement(n)) {
      hasAnyJsx = true;
      const tag = n.tagName.getText(sourceFile);

      if (tag === "Show" || tag === "For" || tag === "Switch" || tag === "Match") {
        hasSolidTag = true;
      }
    }

    ts.forEachChild(n, scan);
  };

  scan(sourceFile);

  if (!hasAnyJsx) return null;

  return hasSolidTag ? "solid" : "react";
}

function extractPropsFromParams(
  params: readonly ts.ParameterDeclaration[],
  sourceFile: ts.SourceFile,
): string[] {
  const first = params[0];

  if (!first) return [];

  if (ts.isObjectBindingPattern(first.name)) {
    return first.name.elements
      .map((el) => el.name.getText(sourceFile).trim())
      .filter((n) => n.length > 0)
      .sort(compareStrings);
  }

  if (ts.isIdentifier(first.name)) {
    return [first.name.text];
  }

  return [];
}

function extractHooks(body: ts.Node, framework: ComponentFramework): string[] {
  const hooks = new Set<string>();

  const visit = (n: ts.Node): void => {
    if (
      n !== body &&
      (ts.isFunctionDeclaration(n) || ts.isFunctionExpression(n) || ts.isArrowFunction(n))
    ) {
      return;
    }

    if (ts.isCallExpression(n)) {
      const callee = ts.isIdentifier(n.expression)
        ? n.expression.text
        : ts.isPropertyAccessExpression(n.expression)
          ? n.expression.name.text
          : null;

      if (callee) {
        if (framework === "solid") {
          if (
            callee.startsWith("create") ||
            callee === "onMount" ||
            callee === "onCleanup" ||
            callee.startsWith("use")
          ) {
            hooks.add(callee);
          }
        } else if (/^use[A-Z]/.test(callee)) {
          hooks.add(callee);
        }
      }
    }

    ts.forEachChild(n, visit);
  };

  visit(body);

  return [...hooks].sort(compareStrings);
}

function unwrapComponentWrapper(
  expr: ts.Expression,
): ts.ArrowFunction | ts.FunctionExpression | null {
  if (ts.isArrowFunction(expr) || ts.isFunctionExpression(expr)) {
    return expr;
  }

  if (ts.isParenthesizedExpression(expr)) {
    return unwrapComponentWrapper(expr.expression);
  }

  if (ts.isCallExpression(expr) && expr.arguments.length > 0) {
    const calleeName = ts.isIdentifier(expr.expression)
      ? expr.expression.text
      : ts.isPropertyAccessExpression(expr.expression)
        ? expr.expression.name.text
        : "";

    if (calleeName === "memo" || calleeName === "forwardRef" || calleeName === "observer") {
      const firstArg = expr.arguments[0];

      if (firstArg) return unwrapComponentWrapper(firstArg);
    }
  }

  return null;
}

function hasModifier(node: ts.Node, kind: ts.SyntaxKind): boolean {
  if (!ts.canHaveModifiers(node)) return false;

  return Boolean(ts.getModifiers(node)?.some((m) => m.kind === kind));
}

function getJsxAttrNames(attrs: ts.JsxAttributes, sourceFile: ts.SourceFile): string[] {
  const names: string[] = [];

  for (const prop of attrs.properties) {
    if (ts.isJsxAttribute(prop)) {
      names.push(prop.name.getText(sourceFile).trim());
    } else if (ts.isJsxSpreadAttribute(prop)) {
      names.push(`...${compact(prop.expression.getText(sourceFile), 16)}`);
    }
  }

  return names.sort(compareStrings);
}

function getJsxAttrValue(
  attrs: ts.JsxAttributes,
  attrName: string,
  sourceFile: ts.SourceFile,
): string | null {
  for (const prop of attrs.properties) {
    if (ts.isJsxAttribute(prop) && prop.name.getText(sourceFile).trim() === attrName) {
      if (!prop.initializer) return "true";

      if (ts.isStringLiteral(prop.initializer)) return prop.initializer.text;

      if (ts.isJsxExpression(prop.initializer) && prop.initializer.expression) {
        return compact(prop.initializer.expression.getText(sourceFile), 36);
      }
    }
  }

  return null;
}

export interface ExtractedJsxComponents {
  readonly components: readonly ComponentNode[];
  readonly componentEdges: readonly ComponentEdge[];
}

export function extractJsxComponents(files: readonly JsxFileInput[]): ExtractedJsxComponents {
  const candidates: RawComponentCandidate[] = [];
  const fileByModuleId = new Map<string, JsxFileInput>();

  for (const file of files) {
    fileByModuleId.set(file.moduleId, file);
    const framework = detectFramework(file.imports, file.sourceFile);

    if (!framework) continue;

    for (const stmt of file.sourceFile.statements) {
      if (ts.isFunctionDeclaration(stmt) && stmt.body) {
        const isDefault = hasModifier(stmt, ts.SyntaxKind.DefaultKeyword);
        const exported = isDefault || hasModifier(stmt, ts.SyntaxKind.ExportKeyword);
        const name = stmt.name?.text ?? (isDefault ? "default" : "");

        if (name && (isPascalCase(name) || isDefault) && containsJsx(stmt.body)) {
          candidates.push({
            id: makeComponentId(file.path, name),
            moduleId: file.moduleId,
            filePath: file.path,
            name,
            framework,
            props: extractPropsFromParams(stmt.parameters, file.sourceFile),
            hooks: extractHooks(stmt.body, framework),
            symbolId: file.symbolIdByName.get(name) ?? null,
            exported,
            isDefaultExport: isDefault,
            span: getSpan(stmt, file.sourceFile, file.path),
            body: stmt.body,
            sourceFile: file.sourceFile,
            imports: file.imports,
          });
        }

        continue;
      }

      if (ts.isVariableStatement(stmt)) {
        const exported = hasModifier(stmt, ts.SyntaxKind.ExportKeyword);

        for (const decl of stmt.declarationList.declarations) {
          if (!ts.isIdentifier(decl.name) || !decl.initializer) continue;
          const name = decl.name.text;

          if (!isPascalCase(name)) continue;
          const fn = unwrapComponentWrapper(decl.initializer);

          if (!fn || !containsJsx(fn.body)) continue;

          candidates.push({
            id: makeComponentId(file.path, name),
            moduleId: file.moduleId,
            filePath: file.path,
            name,
            framework,
            props: extractPropsFromParams(fn.parameters, file.sourceFile),
            hooks: extractHooks(fn.body, framework),
            symbolId: file.symbolIdByName.get(name) ?? null,
            exported,
            isDefaultExport: false,
            span: getSpan(decl, file.sourceFile, file.path),
            body: fn.body,
            sourceFile: file.sourceFile,
            imports: file.imports,
          });
        }

        continue;
      }

      if (ts.isClassDeclaration(stmt) && stmt.name) {
        const renderMethod = stmt.members.find(
          (m): m is ts.MethodDeclaration =>
            ts.isMethodDeclaration(m) &&
            m.body !== undefined &&
            ts.isIdentifier(m.name) &&
            m.name.text === "render",
        );

        if (renderMethod?.body && containsJsx(renderMethod.body)) {
          const isDefault = hasModifier(stmt, ts.SyntaxKind.DefaultKeyword);
          const exported = isDefault || hasModifier(stmt, ts.SyntaxKind.ExportKeyword);
          const name = stmt.name.text;
          candidates.push({
            id: makeComponentId(file.path, name),
            moduleId: file.moduleId,
            filePath: file.path,
            name,
            framework,
            props: [],
            hooks: [],
            symbolId: file.symbolIdByName.get(name) ?? null,
            exported,
            isDefaultExport: isDefault,
            span: getSpan(stmt, file.sourceFile, file.path),
            body: renderMethod.body,
            sourceFile: file.sourceFile,
            imports: file.imports,
          });
        }
      }
    }
  }

  if (candidates.length === 0) {
    return { components: [], componentEdges: [] };
  }

  // Index components by moduleId and name for cross-file resolution
  const componentsByModule = new Map<string, Map<string, RawComponentCandidate>>();
  const defaultComponentByModule = new Map<string, RawComponentCandidate>();

  for (const c of candidates) {
    const modMap = componentsByModule.get(c.moduleId) ?? new Map<string, RawComponentCandidate>();
    modMap.set(c.name, c);
    componentsByModule.set(c.moduleId, modMap);

    if (c.isDefaultExport || !defaultComponentByModule.has(c.moduleId)) {
      defaultComponentByModule.set(c.moduleId, c);
    }
  }

  const resolveComponentRef = (
    owner: RawComponentCandidate,
    tagName: string,
  ): RawComponentCandidate | null => {
    const cleanTag = tagName.split(".")[0] ?? tagName;
    const local = componentsByModule.get(owner.moduleId)?.get(cleanTag);

    if (local) return local;

    for (const imp of owner.imports) {
      if (!imp.resolvedModuleId) continue;

      for (const spec of imp.specifiers) {
        if (spec.local === cleanTag) {
          if (spec.kind === "default") {
            return defaultComponentByModule.get(imp.resolvedModuleId) ?? null;
          }

          if (spec.kind === "named") {
            return componentsByModule.get(imp.resolvedModuleId)?.get(spec.imported) ?? null;
          }

          if (spec.kind === "namespace" && tagName.includes(".")) {
            const member = tagName.split(".")[1] ?? "";

            return componentsByModule.get(imp.resolvedModuleId)?.get(member) ?? null;
          }
        }
      }
    }

    return null;
  };

  const componentNodes: ComponentNode[] = [];
  const componentEdges: ComponentEdge[] = [];
  const edgeDedup = new Set<string>();

  for (const c of candidates.sort((a, b) => compareStrings(a.id, b.id))) {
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
      const id = makeComponentRenderNodeId(c.id, renderNodes.length, kind);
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

    const rootId = addRenderNode("root", `<${c.name} />`, c.span, {
      detail: `${c.framework} component ${c.name}(${c.props.join(", ")})`,
    });

    const recordChildComponent = (
      parentRenderId: string,
      tagName: string,
      attrs: ts.JsxAttributes,
      node: ts.Node,
      renderKind: ComponentRenderKind,
      condition: string | null,
      edgeLabel: string | null,
    ): string => {
      const target = resolveComponentRef(c, tagName);
      const propsPassed = getJsxAttrNames(attrs, c.sourceFile);
      const span = getSpan(node, c.sourceFile, c.filePath);
      const line = span.startLine;

      const propsSummary =
        propsPassed.length > 0
          ? ` (${propsPassed.slice(0, 3).join(", ")}${propsPassed.length > 3 ? ", …" : ""})`
          : "";

      const childRenderId = addRenderNode("child", `<${tagName}${propsSummary} />`, span, {
        targetComponentId: target?.id ?? null,
        targetComponentName: tagName,
        detail: `<${tagName} ${propsPassed.join(" ")} />`,
      });

      addRenderEdge(
        parentRenderId,
        childRenderId,
        edgeLabel,
        renderKind === "conditional" || renderKind === "async" ? "dashed" : "solid",
      );

      if (target?.id !== c.id) {
        const edgeId = makeComponentEdgeId(c.id, target?.id ?? `ext:${tagName}`, line, renderKind);

        if (!edgeDedup.has(edgeId)) {
          edgeDedup.add(edgeId);
          componentEdges.push({
            id: edgeId,
            fromComponentId: c.id,
            toComponentId: target?.id ?? null,
            toComponentName: tagName,
            kind: renderKind,
            condition,
            propsPassed,
            line,
            isExternal: target === null,
          });
        }
      }

      return childRenderId;
    };

    const walk = (
      node: ts.Node,
      parentRenderId: string,
      renderKind: ComponentRenderKind,
      condition: string | null,
      edgeLabel: string | null,
    ): void => {
      if (ts.isJsxElement(node) || ts.isJsxSelfClosingElement(node)) {
        const opening = ts.isJsxElement(node) ? node.openingElement : node;
        const tagName = opening.tagName.getText(c.sourceFile).trim();
        const children = ts.isJsxElement(node) ? node.children : [];
        const span = getSpan(node, c.sourceFile, c.filePath);

        // Handle SolidJS built-in control flow tags cleanly
        if (c.framework === "solid" && SOLID_CONTROL_FLOW_TAGS.has(tagName)) {
          if (tagName === "Show" || tagName === "Match") {
            const whenVal = getJsxAttrValue(opening.attributes, "when", c.sourceFile) ?? "when";
            const condId = addRenderNode("condition", `<${tagName} when={${whenVal}}>`, span);
            addRenderEdge(parentRenderId, condId, edgeLabel, "dashed");

            for (const ch of children) {
              walk(ch, condId, "conditional", whenVal, "match");
            }

            // Fallback attribute in Solid <Show fallback={<Spinner />}>
            for (const prop of opening.attributes.properties) {
              if (
                ts.isJsxAttribute(prop) &&
                prop.name.getText(c.sourceFile) === "fallback" &&
                prop.initializer &&
                ts.isJsxExpression(prop.initializer) &&
                prop.initializer.expression
              ) {
                walk(prop.initializer.expression, condId, "conditional", `!${whenVal}`, "fallback");
              }
            }

            return;
          }

          if (tagName === "For" || tagName === "Index") {
            const eachVal = getJsxAttrValue(opening.attributes, "each", c.sourceFile) ?? "items";
            const loopId = addRenderNode("loop", `<${tagName} each={${eachVal}}>`, span);
            addRenderEdge(parentRenderId, loopId, edgeLabel, "solid");

            for (const ch of children) {
              walk(ch, loopId, "loop", eachVal, "item");
            }

            return;
          }

          if (tagName === "Switch") {
            const swId = addRenderNode("condition", "<Switch>", span);
            addRenderEdge(parentRenderId, swId, edgeLabel, "solid");

            for (const ch of children) {
              walk(ch, swId, "conditional", "switch", null);
            }

            return;
          }

          if (tagName === "Suspense" || tagName === "ErrorBoundary") {
            const asyncId = addRenderNode("await", `<${tagName}>`, span);
            addRenderEdge(parentRenderId, asyncId, edgeLabel, "dashed");

            for (const ch of children) {
              walk(ch, asyncId, "async", tagName, null);
            }

            return;
          }
        }

        // React <Suspense> / <ErrorBoundary>
        if (REACT_BOUNDARY_TAGS.has(tagName) && tagName !== "Fragment") {
          const asyncId = addRenderNode("await", `<${tagName}>`, span);
          addRenderEdge(parentRenderId, asyncId, edgeLabel, "dashed");

          for (const ch of children) {
            walk(ch, asyncId, "async", tagName, null);
          }

          return;
        }

        // Custom component tag (PascalCase or Member.Component)
        const baseTag = tagName.split(".")[0] ?? tagName;

        if (isPascalCase(baseTag) && tagName !== "Fragment") {
          const childNodeId = recordChildComponent(
            parentRenderId,
            tagName,
            opening.attributes,
            node,
            renderKind,
            condition,
            edgeLabel,
          );

          for (const ch of children) {
            walk(ch, childNodeId, "direct", null, null);
          }

          return;
        }

        // Native DOM element — pass through to keep the component tree clean
        for (const ch of children) {
          walk(ch, parentRenderId, renderKind, condition, edgeLabel);
        }

        return;
      }

      if (ts.isJsxFragment(node)) {
        for (const ch of node.children) {
          walk(ch, parentRenderId, renderKind, condition, edgeLabel);
        }

        return;
      }

      if (ts.isJsxExpression(node) && node.expression) {
        const exprText = node.expression.getText(c.sourceFile).trim();

        if (exprText === "children" || exprText === "props.children") {
          slots.add("default");

          const slotId = addRenderNode(
            "slot",
            "{children}",
            getSpan(node, c.sourceFile, c.filePath),
          );

          addRenderEdge(parentRenderId, slotId, edgeLabel ?? "slot", "dashed");

          return;
        }

        walk(node.expression, parentRenderId, renderKind, condition, edgeLabel);

        return;
      }

      if (ts.isConditionalExpression(node)) {
        const condText = compact(node.condition.getText(c.sourceFile), 32);

        const condId = addRenderNode(
          "condition",
          `${condText}?`,
          getSpan(node, c.sourceFile, c.filePath),
        );

        addRenderEdge(parentRenderId, condId, edgeLabel, "dashed");
        walk(node.whenTrue, condId, "conditional", condText, "true");
        walk(node.whenFalse, condId, "conditional", `!${condText}`, "false");

        return;
      }

      if (
        ts.isBinaryExpression(node) &&
        node.operatorToken.kind === ts.SyntaxKind.AmpersandAmpersandToken &&
        containsJsx(node.right)
      ) {
        const condText = compact(node.left.getText(c.sourceFile), 32);

        const condId = addRenderNode(
          "condition",
          `${condText}?`,
          getSpan(node, c.sourceFile, c.filePath),
        );

        addRenderEdge(parentRenderId, condId, edgeLabel, "dashed");
        walk(node.right, condId, "conditional", condText, "when true");

        return;
      }

      if (
        ts.isCallExpression(node) &&
        ts.isPropertyAccessExpression(node.expression) &&
        node.expression.name.text === "map" &&
        node.arguments.length > 0
      ) {
        const callback = node.arguments[0];

        const callbackHasJsx =
          callback &&
          (ts.isArrowFunction(callback) || ts.isFunctionExpression(callback)
            ? containsJsx(callback.body)
            : containsJsx(callback));

        if (callbackHasJsx && callback) {
          const listText = compact(node.expression.expression.getText(c.sourceFile), 28);

          const loopId = addRenderNode(
            "loop",
            `each ${listText}`,
            getSpan(node, c.sourceFile, c.filePath),
          );

          addRenderEdge(parentRenderId, loopId, edgeLabel, "solid");
          walk(callback, loopId, "loop", listText, "map");

          return;
        }
      }

      if (node !== c.body && (ts.isArrowFunction(node) || ts.isFunctionExpression(node))) {
        // Only descend into inline JSX callbacks (like .map(...) or Solid <For>{item => ...}</For>)
        if (containsJsx(node.body)) {
          walk(node.body, parentRenderId, renderKind, condition, edgeLabel);
        }

        return;
      }

      ts.forEachChild(node, (child) =>
        walk(child, parentRenderId, renderKind, condition, edgeLabel),
      );
    };

    walk(c.body, rootId, "direct", null, null);

    componentNodes.push({
      id: c.id,
      moduleId: c.moduleId,
      name: c.name,
      framework: c.framework,
      props: c.props,
      emits: [],
      slots: [...slots].sort(compareStrings),
      hooks: c.hooks,
      symbolId: c.symbolId,
      exported: c.exported,
      isDefaultExport: c.isDefaultExport,
      span: c.span,
      renderNodes,
      renderEdges,
    });
  }

  componentEdges.sort(
    (a, b) =>
      compareStrings(a.fromComponentId, b.fromComponentId) ||
      compareStrings(a.toComponentId ?? a.toComponentName, b.toComponentId ?? b.toComponentName) ||
      a.line - b.line,
  );

  return {
    components: componentNodes,
    componentEdges,
  };
}
