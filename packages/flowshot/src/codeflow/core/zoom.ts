import { compareStrings, fnv1a64Hex, toMermaidNodeId } from "./id.ts";
import type { CfgNodeKind, CodeflowIR, ModuleNode, SourceSpan, SymbolNode } from "./ir.ts";
import { renderComponentsAtLevel, renderDataTreeAtLevel } from "./zoom-modes.ts";

export type DiagramMode = "code" | "components" | "data";

export type ZoomLevel = 0 | 1 | 2;

export interface ZoomLevelInfo {
  readonly level: ZoomLevel;
  readonly name: string;
  readonly shortName: string;
  readonly description: string;
}

export const ZOOM_LEVELS: readonly ZoomLevelInfo[] = [
  {
    level: 0,
    name: "Architecture",
    shortName: "L0 · Architecture",
    description: "Modules, directories, and import dependencies",
  },
  {
    level: 1,
    name: "Call Graph",
    shortName: "L1 · Call Graph",
    description: "Functions, classes, methods, and call relationships",
  },
  {
    level: 2,
    name: "Flowchart",
    shortName: "L2 · Flowchart",
    description: "Statement-level control flow inside a function or method",
  },
] as const;

export const COMPONENT_ZOOM_LEVELS: readonly ZoomLevelInfo[] = [
  {
    level: 0,
    name: "Component Tree",
    shortName: "L0 · Tree",
    description: "Full UI component hierarchy across React, Vue, Solid, and Svelte",
  },
  {
    level: 1,
    name: "Subtree",
    shortName: "L1 · Subtree",
    description: "Focused component with its parent callers, rendered children, and props",
  },
  {
    level: 2,
    name: "Render Flow",
    shortName: "L2 · Render",
    description: "Internal template/JSX render branches (if, loop, await, slots, child components)",
  },
] as const;

export const DATA_ZOOM_LEVELS: readonly ZoomLevelInfo[] = [
  {
    level: 0,
    name: "Overview",
    shortName: "L0 · Overview",
    description: "JSON and YAML documents, top-level sections, and semantic links",
  },
  {
    level: 1,
    name: "Structure",
    shortName: "L1 · Structure",
    description:
      "Document key/value hierarchy with $ref, anchor/alias, depends_on, and needs links",
  },
  {
    level: 2,
    name: "Branch Detail",
    shortName: "L2 · Branch",
    description: "Deep inspection of a focused object or array subtree",
  },
] as const;

export function getZoomLevelsForMode(mode: DiagramMode): readonly ZoomLevelInfo[] {
  if (mode === "components") return COMPONENT_ZOOM_LEVELS;

  if (mode === "data") return DATA_ZOOM_LEVELS;

  return ZOOM_LEVELS;
}

export function getAvailableModes(ir: CodeflowIR): readonly DiagramMode[] {
  const modes: DiagramMode[] = [];

  if (ir.modules.length > 0) modes.push("code");

  if (ir.components.length > 0) modes.push("components");

  if (ir.dataTrees.length > 0) modes.push("data");

  return modes.length > 0 ? modes : ["code"];
}

export function detectDefaultMode(ir: CodeflowIR): DiagramMode {
  if (ir.modules.length === 0 && ir.dataTrees.length > 0) {
    return "data";
  }

  if (
    ir.components.length > 0 &&
    (ir.languages.includes("vue") ||
      ir.languages.includes("svelte") ||
      ir.components.length >= Math.max(1, ir.modules.length - 1))
  ) {
    return "components";
  }

  return "code";
}

export type ZoomViewNodeGlyph =
  | "stadium"
  | "rectangle"
  | "rounded"
  | "diamond"
  | "hexagon"
  | "subroutine";

export type ZoomViewNodeStyle =
  | "module"
  | "moduleFocused"
  | "symbolExported"
  | "symbolInternal"
  | "symbolClass"
  | "symbolExternal"
  | "cfgEntry"
  | "cfgExit"
  | "cfgProcess"
  | "cfgDecision"
  | "cfgLoop"
  | "cfgCall"
  | "cfgAwait"
  | "cfgTry"
  | "cfgCatch"
  | "cfgFinally"
  | "cfgReturn"
  | "cfgThrow"
  | "componentRoot"
  | "componentNode"
  | "componentExternal"
  | "componentCond"
  | "componentLoop"
  | "componentSlot"
  | "componentAwait"
  | "dataDoc"
  | "dataObject"
  | "dataArray"
  | "dataScalar"
  | "dataAlias";

export interface ZoomTarget {
  readonly level: ZoomLevel;
  readonly focusId: string | null;
  readonly label: string;
}

export interface ZoomViewNode {
  readonly id: string;
  readonly mermaidId: string;
  readonly label: string;
  readonly subtitle: string | null;
  readonly kind: string;
  readonly glyph: ZoomViewNodeGlyph;
  readonly styleClass: ZoomViewNodeStyle;
  readonly groupId: string | null;
  readonly drillTarget: ZoomTarget | null;
  readonly span: SourceSpan | null;
  readonly detail: string | null;
}

export type ZoomViewEdgeStyle = "solid" | "dashed" | "thick";

export interface ZoomViewEdge {
  readonly id: string;
  readonly fromId: string;
  readonly toId: string;
  readonly fromMermaidId: string;
  readonly toMermaidId: string;
  readonly label: string | null;
  readonly style: ZoomViewEdgeStyle;
}

export interface ZoomViewGroup {
  readonly id: string;
  readonly mermaidId: string;
  readonly label: string;
  readonly nodeIds: readonly string[];
}

export interface BreadcrumbItem {
  readonly level: ZoomLevel;
  readonly focusId: string | null;
  readonly label: string;
}

export interface ZoomView {
  readonly level: ZoomLevel;
  readonly focusId: string | null;
  readonly title: string;
  readonly subtitle: string;
  readonly groups: readonly ZoomViewGroup[];
  readonly nodes: readonly ZoomViewNode[];
  readonly edges: readonly ZoomViewEdge[];
  readonly breadcrumbs: readonly BreadcrumbItem[];
  readonly parentTarget: ZoomTarget | null;
  readonly defaultZoomInTarget: ZoomTarget | null;
  readonly focusSpan: SourceSpan | null;
  readonly digest: string;
}

function mapCfgKindToGlyph(kind: CfgNodeKind): ZoomViewNodeGlyph {
  switch (kind) {
    case "entry":
    case "exit":
    case "return":
      return "stadium";
    case "decision":
      return "diamond";
    case "switch":
    case "loop":
      return "hexagon";
    case "call":
    case "await":
      return "subroutine";
    case "try":
    case "catch":
    case "finally":
    case "throw":
      return "rounded";
    case "process":
      return "rectangle";
    default: {
      const _exhaustive: never = kind;

      return _exhaustive;
    }
  }
}

function mapCfgKindToStyle(kind: CfgNodeKind): ZoomViewNodeStyle {
  switch (kind) {
    case "entry":
      return "cfgEntry";
    case "exit":
      return "cfgExit";
    case "process":
      return "cfgProcess";
    case "decision":
    case "switch":
      return "cfgDecision";
    case "loop":
      return "cfgLoop";
    case "call":
      return "cfgCall";
    case "await":
      return "cfgAwait";
    case "try":
      return "cfgTry";
    case "catch":
      return "cfgCatch";
    case "finally":
      return "cfgFinally";
    case "return":
      return "cfgReturn";
    case "throw":
      return "cfgThrow";
    default: {
      const _exhaustive: never = kind;

      return _exhaustive;
    }
  }
}

function buildViewDigest(
  level: ZoomLevel,
  focusId: string | null,
  nodes: readonly ZoomViewNode[],
  edges: readonly ZoomViewEdge[],
): string {
  const payload = JSON.stringify({
    level,
    focusId,
    nodes: nodes.map((n) => [n.id, n.label, n.glyph, n.styleClass]),
    edges: edges.map((e) => [e.fromId, e.toId, e.label, e.style]),
  });

  return fnv1a64Hex(payload);
}

/**
 * Resolves a human-friendly focus query (exact ID, module path, or symbol qualifiedName)
 * into a canonical IR node ID for the target level.
 */
export function resolveFocusId(
  ir: CodeflowIR,
  level: ZoomLevel,
  rawFocus: string | null | undefined,
): string | null {
  if (!rawFocus) return null;

  if (level === 0) {
    return null;
  }

  if (level === 1) {
    const exactMod = ir.modules.find((m) => m.id === rawFocus || m.path === rawFocus);

    if (exactMod) return exactMod.id;

    const exactClass = ir.symbols.find(
      (s) => s.kind === "class" && (s.id === rawFocus || s.qualifiedName === rawFocus),
    );

    if (exactClass) return exactClass.id;

    // Fallback: if given a function symbol, focus its module
    const sym = ir.symbols.find((s) => s.id === rawFocus || s.qualifiedName === rawFocus);

    if (sym) return sym.moduleId;

    return null;
  }

  // Level 2
  const exactSym = ir.symbols.find(
    (s) => s.hasControlFlow && (s.id === rawFocus || s.qualifiedName === rawFocus),
  );

  if (exactSym) return exactSym.id;

  // Match by short name deterministically (first in sorted order)
  const byName = ir.symbols.find((s) => s.hasControlFlow && s.name === rawFocus);

  if (byName) return byName.id;

  // If given a module ID/path, pick the first executable symbol in that module
  const mod = ir.modules.find((m) => m.id === rawFocus || m.path === rawFocus);

  if (mod) {
    const firstInMod = ir.symbols.find((s) => s.moduleId === mod.id && s.hasControlFlow);

    if (firstInMod) return firstInMod.id;
  }

  return null;
}

function pickDefaultLevel2Symbol(ir: CodeflowIR): SymbolNode | null {
  const executable = ir.symbols.filter((s) => s.hasControlFlow && s.cfg !== null);

  if (executable.length === 0) return null;

  // Prefer an exported symbol with the richest control flow (deterministic tie-break by id)
  const ranked = executable.slice().sort((a, b) => {
    const exportDiff = Number(b.exported) - Number(a.exported);

    if (exportDiff !== 0) return exportDiff;
    const sizeDiff = (b.cfg?.nodes.length ?? 0) - (a.cfg?.nodes.length ?? 0);

    if (sizeDiff !== 0) return sizeDiff;

    return compareStrings(a.id, b.id);
  });

  return ranked[0] ?? null;
}

function renderLevel0(ir: CodeflowIR): ZoomView {
  const dirGroups = new Map<string, ModuleNode[]>();

  for (const mod of ir.modules) {
    const list = dirGroups.get(mod.directory) ?? [];
    list.push(mod);
    dirGroups.set(mod.directory, list);
  }

  const dirs = [...dirGroups.keys()].sort(compareStrings);
  const useSubgraphs = dirs.length > 1 || (dirs.length === 1 && dirs[0] !== ".");

  const nodes: ZoomViewNode[] = [];
  const groups: ZoomViewGroup[] = [];
  const mermaidIdByModuleId = new Map<string, string>();

  for (const dir of dirs) {
    const mods = (dirGroups.get(dir) ?? []).slice().sort((a, b) => compareStrings(a.path, b.path));
    const groupId = useSubgraphs ? `dir:${dir}` : null;
    const groupNodeIds: string[] = [];

    for (const mod of mods) {
      const mId = toMermaidNodeId("mod", mod.id);
      mermaidIdByModuleId.set(mod.id, mId);
      const symCount = mod.symbolIds.length;
      const subtitle = `${symCount} ${symCount === 1 ? "symbol" : "symbols"} · ${mod.lineCount}L`;

      nodes.push({
        id: mod.id,
        mermaidId: mId,
        label: mod.name,
        subtitle,
        kind: "module",
        glyph: "rounded",
        styleClass: "module",
        groupId,
        drillTarget: {
          level: 1,
          focusId: mod.id,
          label: mod.path,
        },
        span: {
          file: mod.path,
          startLine: 1,
          startCol: 1,
          endLine: Math.max(1, mod.lineCount),
          endCol: 1,
        },
        detail: `${mod.path} (${mod.imports.length} imports, ${mod.exports.length} exports, ${symCount} symbols)`,
      });
      groupNodeIds.push(mod.id);
    }

    if (useSubgraphs && groupId) {
      groups.push({
        id: groupId,
        mermaidId: toMermaidNodeId("dir", groupId),
        label: dir === "." ? "root" : dir,
        nodeIds: groupNodeIds,
      });
    }
  }

  const edges: ZoomViewEdge[] = [];

  for (const edge of ir.moduleEdges) {
    const fromMid = mermaidIdByModuleId.get(edge.fromModuleId);
    const toMid = mermaidIdByModuleId.get(edge.toModuleId);

    if (!fromMid || !toMid) continue;

    let label: string | null = null;

    if (edge.kind === "type-import") {
      label =
        edge.specifiers.length > 0 ? `type: ${edge.specifiers.slice(0, 2).join(", ")}` : "type";
    } else if (edge.kind === "reexport") {
      label = "re-export";
    } else if (edge.specifiers.length === 1) {
      label = edge.specifiers[0] ?? null;
    } else if (edge.specifiers.length === 2) {
      label = edge.specifiers.join(", ");
    } else if (edge.specifiers.length > 2) {
      label = `${edge.specifiers[0]}, +${edge.specifiers.length - 1}`;
    }

    edges.push({
      id: edge.id,
      fromId: edge.fromModuleId,
      toId: edge.toModuleId,
      fromMermaidId: fromMid,
      toMermaidId: toMid,
      label,
      style: edge.kind === "import" ? "solid" : "dashed",
    });
  }

  const firstModule = ir.modules[0];

  const defaultZoomInTarget: ZoomTarget | null = firstModule
    ? { level: 1, focusId: null, label: "All Symbols (Call Graph)" }
    : null;

  return {
    level: 0,
    focusId: null,
    title: ir.projectName,
    subtitle: `${ir.modules.length} modules · ${ir.moduleEdges.length} dependencies`,
    groups,
    nodes,
    edges,
    breadcrumbs: [{ level: 0, focusId: null, label: ir.projectName }],
    parentTarget: null,
    defaultZoomInTarget,
    focusSpan: null,
    digest: buildViewDigest(0, null, nodes, edges),
  };
}

function renderLevel1(ir: CodeflowIR, rawFocusId: string | null): ZoomView {
  const moduleById = new Map(ir.modules.map((m) => [m.id, m]));
  const symbolById = new Map(ir.symbols.map((s) => [s.id, s]));

  const focusedModule = rawFocusId ? (moduleById.get(rawFocusId) ?? null) : null;

  const focusedClass =
    !focusedModule && rawFocusId
      ? (ir.symbols.find((s) => s.id === rawFocusId && s.kind === "class") ?? null)
      : null;

  const primarySymbolIds = new Set<string>();

  if (focusedModule) {
    for (const sym of ir.symbols) {
      if (sym.moduleId === focusedModule.id) {
        primarySymbolIds.add(sym.id);
      }
    }
  } else if (focusedClass) {
    primarySymbolIds.add(focusedClass.id);

    for (const sym of ir.symbols) {
      if (sym.parentSymbolId === focusedClass.id) {
        primarySymbolIds.add(sym.id);
      }
    }
  } else {
    for (const sym of ir.symbols) {
      primarySymbolIds.add(sym.id);
    }
  }

  // Include direct callers & callees when scoped so cross-file interactions remain visible
  const visibleSymbolIds = new Set<string>(primarySymbolIds);

  const relevantCallEdges = ir.callEdges.filter((edge) => {
    if (!focusedModule && !focusedClass) {
      return true;
    }

    return primarySymbolIds.has(edge.fromSymbolId) || primarySymbolIds.has(edge.toSymbolId);
  });

  for (const edge of relevantCallEdges) {
    visibleSymbolIds.add(edge.fromSymbolId);
    visibleSymbolIds.add(edge.toSymbolId);
  }

  // Group visible symbols by moduleId in deterministic order
  const symbolsByModule = new Map<string, SymbolNode[]>();

  for (const symId of [...visibleSymbolIds].sort(compareStrings)) {
    const sym = symbolById.get(symId);

    if (!sym) continue;
    const list = symbolsByModule.get(sym.moduleId) ?? [];
    list.push(sym);
    symbolsByModule.set(sym.moduleId, list);
  }

  const orderedModuleIds = [...symbolsByModule.keys()].sort((a, b) => {
    // Place focused module first for readable top-down / left-right layout, still 100% deterministic
    const focusModId = focusedModule?.id ?? focusedClass?.moduleId ?? null;

    if (focusModId) {
      if (a === focusModId && b !== focusModId) return -1;

      if (b === focusModId && a !== focusModId) return 1;
    }

    return compareStrings(a, b);
  });

  const nodes: ZoomViewNode[] = [];
  const groups: ZoomViewGroup[] = [];
  const mermaidIdBySymbolId = new Map<string, string>();

  for (const modId of orderedModuleIds) {
    const mod = moduleById.get(modId);

    const modSymbols = (symbolsByModule.get(modId) ?? [])
      .slice()
      .sort((a, b) => a.span.startLine - b.span.startLine || compareStrings(a.id, b.id));

    const groupId = `grp:${modId}`;
    const groupNodeIds: string[] = [];

    for (const sym of modSymbols) {
      const mId = toMermaidNodeId("sym", sym.id);
      mermaidIdBySymbolId.set(sym.id, mId);

      const isPrimary = primarySymbolIds.has(sym.id);
      const asyncPrefix = sym.isAsync ? "async " : "";

      const kindBadge =
        sym.kind === "class" ? "class " : sym.kind === "constructor" ? "new " : asyncPrefix;

      const paramsShort =
        sym.kind === "class"
          ? ""
          : sym.parameters.length === 0
            ? "()"
            : `(${sym.parameters.length} ${sym.parameters.length === 1 ? "arg" : "args"})`;

      const label = `${kindBadge}${sym.qualifiedName}${paramsShort}`;

      let drillTarget: ZoomTarget | null = null;

      if (sym.hasControlFlow) {
        drillTarget = {
          level: 2,
          focusId: sym.id,
          label: sym.qualifiedName,
        };
      } else if (sym.kind === "class") {
        const firstMethod = ir.symbols.find((s) => s.parentSymbolId === sym.id && s.hasControlFlow);

        if (focusedClass?.id === sym.id && firstMethod) {
          drillTarget = {
            level: 2,
            focusId: firstMethod.id,
            label: firstMethod.qualifiedName,
          };
        } else {
          drillTarget = {
            level: 1,
            focusId: sym.id,
            label: sym.qualifiedName,
          };
        }
      }

      const glyph: ZoomViewNodeGlyph =
        sym.kind === "class" ? "hexagon" : sym.exported ? "rounded" : "rectangle";

      const styleClass: ZoomViewNodeStyle = !isPrimary
        ? "symbolExternal"
        : sym.kind === "class"
          ? "symbolClass"
          : sym.exported
            ? "symbolExported"
            : "symbolInternal";

      nodes.push({
        id: sym.id,
        mermaidId: mId,
        label,
        subtitle: `${sym.kind}${sym.exported ? " · exported" : " · internal"} · L${sym.span.startLine}`,
        kind: sym.kind,
        glyph,
        styleClass,
        groupId,
        drillTarget,
        span: sym.span,
        detail: `${sym.qualifiedName}(${sym.parameters.join(", ")})${sym.returnType ? `: ${sym.returnType}` : ""}`,
      });
      groupNodeIds.push(sym.id);
    }

    groups.push({
      id: groupId,
      mermaidId: toMermaidNodeId("grp", groupId),
      label: mod ? mod.path : modId,
      nodeIds: groupNodeIds,
    });
  }

  // Aggregate multiple call sites between the same (fromSymbolId, toSymbolId) pair cleanly
  const edgeAggregate = new Map<
    string,
    {
      readonly fromId: string;
      readonly toId: string;
      count: number;
      hasAsync: boolean;
      isCrossFile: boolean;
    }
  >();

  for (const edge of relevantCallEdges) {
    if (!mermaidIdBySymbolId.has(edge.fromSymbolId) || !mermaidIdBySymbolId.has(edge.toSymbolId)) {
      continue;
    }

    const key = `${edge.fromSymbolId}=>${edge.toSymbolId}`;
    const existing = edgeAggregate.get(key);

    if (existing) {
      existing.count += 1;
      existing.hasAsync = existing.hasAsync || edge.isAsync;
    } else {
      edgeAggregate.set(key, {
        fromId: edge.fromSymbolId,
        toId: edge.toSymbolId,
        count: 1,
        hasAsync: edge.isAsync,
        isCrossFile: edge.isCrossFile,
      });
    }
  }

  const edges: ZoomViewEdge[] = [...edgeAggregate.values()]
    .sort((a, b) => compareStrings(a.fromId, b.fromId) || compareStrings(a.toId, b.toId))
    .map((agg) => {
      const fromMid = mermaidIdBySymbolId.get(agg.fromId) ?? agg.fromId;
      const toMid = mermaidIdBySymbolId.get(agg.toId) ?? agg.toId;
      const base = agg.hasAsync ? "await" : "calls";
      const label = agg.count > 1 ? `${base} ×${agg.count}` : agg.hasAsync ? "await" : null;

      return {
        id: `callagg:${agg.fromId}->${agg.toId}`,
        fromId: agg.fromId,
        toId: agg.toId,
        fromMermaidId: fromMid,
        toMermaidId: toMid,
        label,
        style: agg.isCrossFile ? "dashed" : "solid",
      };
    });

  // Also connect class nodes to their methods when both are visible (containment edge)
  for (const sym of ir.symbols) {
    if (!sym.parentSymbolId) continue;
    const parentMid = mermaidIdBySymbolId.get(sym.parentSymbolId);
    const symMid = mermaidIdBySymbolId.get(sym.id);

    if (parentMid && symMid) {
      edges.push({
        id: `member:${sym.parentSymbolId}->${sym.id}`,
        fromId: sym.parentSymbolId,
        toId: sym.id,
        fromMermaidId: parentMid,
        toMermaidId: symMid,
        label: "member",
        style: "dashed",
      });
    }
  }

  edges.sort(
    (a, b) =>
      compareStrings(a.fromId, b.fromId) ||
      compareStrings(a.toId, b.toId) ||
      compareStrings(a.id, b.id),
  );

  const breadcrumbs: BreadcrumbItem[] = [{ level: 0, focusId: null, label: ir.projectName }];

  let title = `${ir.projectName} — Call Graph`;
  let subtitle = `${nodes.length} symbols · ${edges.length} relationships`;
  let parentTarget: ZoomTarget = { level: 0, focusId: null, label: ir.projectName };
  let focusSpan: SourceSpan | null = null;

  if (focusedModule) {
    breadcrumbs.push({ level: 1, focusId: focusedModule.id, label: focusedModule.path });
    title = focusedModule.path;
    subtitle = `${primarySymbolIds.size} local symbols · ${edges.length} relationships`;
    focusSpan = {
      file: focusedModule.path,
      startLine: 1,
      startCol: 1,
      endLine: Math.max(1, focusedModule.lineCount),
      endCol: 1,
    };
  } else if (focusedClass) {
    const classMod = moduleById.get(focusedClass.moduleId);

    if (classMod) {
      breadcrumbs.push({ level: 1, focusId: classMod.id, label: classMod.path });
      parentTarget = { level: 1, focusId: classMod.id, label: classMod.path };
    }

    breadcrumbs.push({ level: 1, focusId: focusedClass.id, label: focusedClass.qualifiedName });
    title = focusedClass.qualifiedName;
    subtitle = `${primarySymbolIds.size} class symbols · ${edges.length} relationships`;
    focusSpan = focusedClass.span;
  } else {
    breadcrumbs.push({ level: 1, focusId: null, label: "All Symbols" });
  }

  // Pick deterministic default zoom-in target (first primary executable symbol)
  const defaultExecNode = nodes.find(
    (n) => primarySymbolIds.has(n.id) && n.drillTarget?.level === 2,
  );

  return {
    level: 1,
    focusId: focusedModule?.id ?? focusedClass?.id ?? null,
    title,
    subtitle,
    groups,
    nodes,
    edges,
    breadcrumbs,
    parentTarget,
    defaultZoomInTarget: defaultExecNode?.drillTarget ?? null,
    focusSpan,
    digest: buildViewDigest(1, focusedModule?.id ?? focusedClass?.id ?? null, nodes, edges),
  };
}

function renderLevel2(ir: CodeflowIR, rawFocusId: string | null): ZoomView {
  const symbolById = new Map(ir.symbols.map((s) => [s.id, s]));
  const moduleById = new Map(ir.modules.map((m) => [m.id, m]));

  const resolvedId = resolveFocusId(ir, 2, rawFocusId);

  const targetSymbol =
    (resolvedId ? symbolById.get(resolvedId) : null) ?? pickDefaultLevel2Symbol(ir);

  if (!targetSymbol || !targetSymbol.cfg) {
    return {
      level: 2,
      focusId: null,
      title: "No Executable Symbol",
      subtitle: "Select a function or method to inspect its control flow",
      groups: [],
      nodes: [],
      edges: [],
      breadcrumbs: [
        { level: 0, focusId: null, label: ir.projectName },
        { level: 1, focusId: null, label: "All Symbols" },
      ],
      parentTarget: { level: 1, focusId: null, label: "All Symbols" },
      defaultZoomInTarget: null,
      focusSpan: null,
      digest: buildViewDigest(2, null, [], []),
    };
  }

  const cfg = targetSymbol.cfg;
  const parentModule = moduleById.get(targetSymbol.moduleId) ?? null;

  const mermaidIdByCfgId = new Map<string, string>();

  const nodes: ZoomViewNode[] = cfg.nodes.map((cfgNode) => {
    const mId = toMermaidNodeId("cfg", cfgNode.id);
    mermaidIdByCfgId.set(cfgNode.id, mId);

    const callee = cfgNode.calleeSymbolId ? symbolById.get(cfgNode.calleeSymbolId) : undefined;

    const canDrillCallee =
      callee !== undefined && callee.hasControlFlow && callee.id !== targetSymbol.id;

    return {
      id: cfgNode.id,
      mermaidId: mId,
      label: cfgNode.label,
      subtitle: cfgNode.span
        ? `${cfgNode.kind} · L${cfgNode.span.startLine}${canDrillCallee ? ` → ${callee.qualifiedName}` : ""}`
        : cfgNode.kind,
      kind: cfgNode.kind,
      glyph: mapCfgKindToGlyph(cfgNode.kind),
      styleClass: mapCfgKindToStyle(cfgNode.kind),
      groupId: null,
      drillTarget: canDrillCallee
        ? {
            level: 2,
            focusId: callee.id,
            label: callee.qualifiedName,
          }
        : null,
      span: cfgNode.span,
      detail: cfgNode.detail,
    };
  });

  const edges: ZoomViewEdge[] = [];

  for (const edge of cfg.edges) {
    const fromMid = mermaidIdByCfgId.get(edge.from);
    const toMid = mermaidIdByCfgId.get(edge.to);

    if (!fromMid || !toMid) continue;

    const style: ZoomViewEdgeStyle =
      edge.kind === "catch" || edge.kind === "throw" || edge.kind === "loop-back"
        ? "dashed"
        : "solid";

    edges.push({
      id: edge.id,
      fromId: edge.from,
      toId: edge.to,
      fromMermaidId: fromMid,
      toMermaidId: toMid,
      label: edge.label,
      style,
    });
  }

  const breadcrumbs: BreadcrumbItem[] = [{ level: 0, focusId: null, label: ir.projectName }];

  if (parentModule) {
    breadcrumbs.push({ level: 1, focusId: parentModule.id, label: parentModule.path });
  }

  breadcrumbs.push({
    level: 2,
    focusId: targetSymbol.id,
    label: targetSymbol.qualifiedName,
  });

  const firstCalleeDrill = nodes.find((n) => n.drillTarget !== null)?.drillTarget ?? null;

  return {
    level: 2,
    focusId: targetSymbol.id,
    title: `${targetSymbol.qualifiedName}(${targetSymbol.parameters.join(", ")})`,
    subtitle: `${parentModule ? `${parentModule.path}:${targetSymbol.span.startLine}` : ""} · ${nodes.length} steps · ${edges.length} transitions`,
    groups: [],
    nodes,
    edges,
    breadcrumbs,
    parentTarget: parentModule
      ? { level: 1, focusId: parentModule.id, label: parentModule.path }
      : { level: 1, focusId: null, label: "All Symbols" },
    defaultZoomInTarget: firstCalleeDrill,
    focusSpan: targetSymbol.span,
    digest: buildViewDigest(2, targetSymbol.id, nodes, edges),
  };
}

/**
 * Pure, deterministic semantic zoom projection from CodeflowIR to a ZoomView.
 */
export function renderAtLevel(
  ir: CodeflowIR,
  level: ZoomLevel,
  focusId?: string | null,
  mode: DiagramMode = "code",
): ZoomView {
  if (mode === "components") {
    return renderComponentsAtLevel(ir, level, focusId);
  }

  if (mode === "data") {
    return renderDataTreeAtLevel(ir, level, focusId);
  }

  switch (level) {
    case 0:
      return renderLevel0(ir);
    case 1:
      return renderLevel1(ir, resolveFocusId(ir, 1, focusId));
    case 2:
      return renderLevel2(ir, focusId ?? null);
    default: {
      const _exhaustive: never = level;

      return _exhaustive;
    }
  }
}

export interface ZoomState {
  readonly level: ZoomLevel;
  readonly focusId: string | null;
  readonly mode?: DiagramMode | undefined;
}

/**
 * Stateful semantic zoom navigator supporting zoomIn(nodeId), zoomOut(),
 * renderAtLevel(level, focusId), and call-chain drill-down history.
 */
export class ZoomController {
  private readonly ir: CodeflowIR;
  private state: ZoomState;
  private readonly history: ZoomState[] = [];

  constructor(ir: CodeflowIR, initial?: Partial<ZoomState>) {
    this.ir = ir;
    const mode: DiagramMode = initial?.mode ?? "code";
    const initialLevel: ZoomLevel = initial?.level ?? 0;

    const initialFocus =
      mode === "code" && initial?.focusId !== undefined
        ? resolveFocusId(ir, initialLevel, initial.focusId)
        : (initial?.focusId ?? null);

    this.state = { level: initialLevel, focusId: initialFocus, mode };
  }

  getState(): ZoomState {
    return this.state;
  }

  getCurrentView(): ZoomView {
    return renderAtLevel(this.ir, this.state.level, this.state.focusId, this.state.mode ?? "code");
  }

  renderAtLevel(level: ZoomLevel, focusId?: string | null, mode?: DiagramMode): ZoomView {
    const nextMode = mode ?? this.state.mode ?? "code";
    const view = renderAtLevel(this.ir, level, focusId, nextMode);
    this.history.length = 0;
    this.state = { level: view.level, focusId: view.focusId, mode: nextMode };

    return view;
  }

  canZoomIn(nodeId?: string): boolean {
    const view = this.getCurrentView();

    if (nodeId) {
      const node = view.nodes.find((n) => n.id === nodeId || n.mermaidId === nodeId);

      return Boolean(node?.drillTarget);
    }

    return view.defaultZoomInTarget !== null;
  }

  zoomIn(nodeId?: string): ZoomView | null {
    const view = this.getCurrentView();
    let target: ZoomTarget | null = null;

    if (nodeId) {
      const node = view.nodes.find((n) => n.id === nodeId || n.mermaidId === nodeId);
      target = node?.drillTarget ?? null;
    } else {
      target = view.defaultZoomInTarget;
    }

    if (!target) {
      return null;
    }

    this.history.push(this.state);
    this.state = { level: target.level, focusId: target.focusId, mode: this.state.mode };

    return this.getCurrentView();
  }

  canZoomOut(): boolean {
    if (this.history.length > 0) return true;

    return this.getCurrentView().parentTarget !== null;
  }

  zoomOut(): ZoomView | null {
    const prev = this.history.pop();

    if (prev) {
      this.state = prev;

      return this.getCurrentView();
    }

    const view = this.getCurrentView();

    if (!view.parentTarget) {
      return null;
    }

    this.state = {
      level: view.parentTarget.level,
      focusId: view.parentTarget.focusId,
      mode: this.state.mode,
    };

    return this.getCurrentView();
  }
}

export function createZoomController(ir: CodeflowIR, initial?: Partial<ZoomState>): ZoomController {
  return new ZoomController(ir, initial);
}
