import { compareStrings, fnv1a64Hex, toMermaidNodeId } from "./id.ts";
import type { CodeflowIR, ComponentNode, DataTreeDocument, DataTreeNode } from "./ir.ts";
import type {
  BreadcrumbItem,
  ZoomLevel,
  ZoomTarget,
  ZoomView,
  ZoomViewEdge,
  ZoomViewGroup,
  ZoomViewNode,
  ZoomViewNodeGlyph,
  ZoomViewNodeStyle,
} from "./zoom.ts";

function buildModeViewDigest(
  mode: string,
  level: ZoomLevel,
  focusId: string | null,
  nodes: readonly ZoomViewNode[],
  edges: readonly ZoomViewEdge[],
): string {
  return fnv1a64Hex(
    JSON.stringify({
      mode,
      level,
      focusId,
      nodes: nodes.map((n) => [n.id, n.label, n.glyph, n.styleClass]),
      edges: edges.map((e) => [e.fromId, e.toId, e.label, e.style]),
    }),
  );
}

function findRootComponents(ir: CodeflowIR): ComponentNode[] {
  const renderedTargets = new Set<string>();

  for (const edge of ir.componentEdges) {
    if (edge.toComponentId) renderedTargets.add(edge.toComponentId);
  }

  const roots = ir.components.filter((c) => !renderedTargets.has(c.id));

  return roots.length > 0 ? roots : [...ir.components];
}

function resolveComponentFocus(
  ir: CodeflowIR,
  rawFocus: string | null | undefined,
): ComponentNode | null {
  if (!rawFocus) return null;
  const exact = ir.components.find((c) => c.id === rawFocus || c.name === rawFocus);

  if (exact) return exact;
  const byFile = ir.components.find((c) => c.span.file === rawFocus || c.moduleId === rawFocus);

  return byFile ?? null;
}

function componentEdgeLabel(
  kind: string,
  condition: string | null,
  props: readonly string[],
): string | null {
  if (kind === "conditional") return condition ? `if ${condition}` : "conditional";

  if (kind === "loop") return condition ? `each ${condition}` : "loop";

  if (kind === "async") return condition ? `await ${condition}` : "async";

  if (kind === "dynamic") return "dynamic";

  if (props.length > 0) {
    return props.length <= 2 ? props.join(", ") : `${props[0]}, +${props.length - 1}`;
  }

  return null;
}

export function renderComponentsAtLevel(
  ir: CodeflowIR,
  level: ZoomLevel,
  rawFocus: string | null | undefined,
): ZoomView {
  if (ir.components.length === 0) {
    return {
      level,
      focusId: null,
      title: `${ir.projectName} — Component Tree`,
      subtitle:
        "No UI components detected (React, React Native, Vue, Solid, Svelte, SwiftUI, Jetpack Compose)",
      groups: [],
      nodes: [],
      edges: [],
      breadcrumbs: [{ level: 0, focusId: null, label: ir.projectName }],
      parentTarget: null,
      defaultZoomInTarget: null,
      focusSpan: null,
      digest: buildModeViewDigest("components", level, null, [], []),
    };
  }

  const cmpById = new Map(ir.components.map((c) => [c.id, c]));
  const roots = findRootComponents(ir);
  const rootIdSet = new Set(roots.map((r) => r.id));

  // Level 0: Full Component Hierarchy
  if (level === 0) {
    const nodes: ZoomViewNode[] = [];
    const groups: ZoomViewGroup[] = [];
    const mermaidIdById = new Map<string, string>();
    const byGroup = new Map<string, ComponentNode[]>();

    for (const cmp of ir.components) {
      const dir = cmp.span.file.includes("/")
        ? cmp.span.file.slice(0, cmp.span.file.lastIndexOf("/"))
        : ".";

      const gKey = `${cmp.framework}:${dir}`;
      const list = byGroup.get(gKey) ?? [];
      list.push(cmp);
      byGroup.set(gKey, list);
    }

    const groupKeys = [...byGroup.keys()].sort(compareStrings);
    const useGroups = groupKeys.length > 1;

    for (const gKey of groupKeys) {
      const cmps = (byGroup.get(gKey) ?? []).slice().sort((a, b) => compareStrings(a.id, b.id));
      const groupId = useGroups ? `cgrp:${gKey}` : null;
      const groupNodeIds: string[] = [];

      for (const cmp of cmps) {
        const mId = toMermaidNodeId("cmp", cmp.id);
        mermaidIdById.set(cmp.id, mId);
        const isRoot = rootIdSet.has(cmp.id);

        const propsBadge =
          cmp.props.length > 0
            ? ` (${cmp.props.slice(0, 3).join(", ")}${cmp.props.length > 3 ? ", …" : ""})`
            : "";

        nodes.push({
          id: cmp.id,
          mermaidId: mId,
          label: `<${cmp.name} />${propsBadge}`,
          subtitle: `${cmp.framework} · ${cmp.props.length} props · ${cmp.hooks.length} hooks`,
          kind: "component",
          glyph: isRoot ? "stadium" : "rounded",
          styleClass: isRoot ? "componentRoot" : "componentNode",
          groupId,
          drillTarget: { level: 1, focusId: cmp.id, label: `<${cmp.name} />` },
          span: cmp.span,
          detail: `${cmp.framework} component in ${cmp.span.file}:${cmp.span.startLine}${cmp.hooks.length > 0 ? ` · hooks: ${cmp.hooks.join(", ")}` : ""}`,
        });
        groupNodeIds.push(cmp.id);
      }

      if (useGroups && groupId) {
        groups.push({
          id: groupId,
          mermaidId: toMermaidNodeId("cgrp", groupId),
          label: gKey,
          nodeIds: groupNodeIds,
        });
      }
    }

    // Add external rendered components as lightweight dashed nodes if referenced
    const edges: ZoomViewEdge[] = [];
    const seenEdge = new Set<string>();

    for (const edge of ir.componentEdges) {
      const fromMid = mermaidIdById.get(edge.fromComponentId);

      if (!fromMid) continue;

      let targetId = edge.toComponentId;
      let toMid = targetId ? mermaidIdById.get(targetId) : undefined;

      if (!toMid) {
        targetId = `extcmp:${edge.toComponentName}`;
        toMid = mermaidIdById.get(targetId);

        if (!toMid) {
          toMid = toMermaidNodeId("extcmp", targetId);
          mermaidIdById.set(targetId, toMid);
          nodes.push({
            id: targetId,
            mermaidId: toMid,
            label: `<${edge.toComponentName} />`,
            subtitle: "external component",
            kind: "external-component",
            glyph: "rectangle",
            styleClass: "componentExternal",
            groupId: null,
            drillTarget: null,
            span: null,
            detail: `External component <${edge.toComponentName} />`,
          });
        }
      }

      const key = `${edge.fromComponentId}->${targetId}:${edge.kind}:${edge.condition ?? ""}`;

      if (seenEdge.has(key)) continue;
      seenEdge.add(key);

      edges.push({
        id: edge.id,
        fromId: edge.fromComponentId,
        toId: targetId!,
        fromMermaidId: fromMid,
        toMermaidId: toMid,
        label: componentEdgeLabel(edge.kind, edge.condition, edge.propsPassed),
        style:
          edge.kind === "conditional" || edge.kind === "async" || edge.kind === "dynamic"
            ? "dashed"
            : "solid",
      });
    }

    const firstRoot = roots[0] ?? ir.components[0];

    return {
      level: 0,
      focusId: null,
      title: `${ir.projectName} — Component Tree`,
      subtitle: `${ir.components.length} components · ${edges.length} render links`,
      groups,
      nodes,
      edges,
      breadcrumbs: [{ level: 0, focusId: null, label: `${ir.projectName} (Components)` }],
      parentTarget: null,
      defaultZoomInTarget: firstRoot
        ? { level: 1, focusId: firstRoot.id, label: `<${firstRoot.name} />` }
        : null,
      focusSpan: null,
      digest: buildModeViewDigest("components", 0, null, nodes, edges),
    };
  }

  // Level 1: Focused Component Subtree (direct parents + children + props)
  if (level === 1) {
    const focused = resolveComponentFocus(ir, rawFocus) ?? roots[0] ?? ir.components[0]!;

    const relevantEdges = ir.componentEdges.filter(
      (e) => e.fromComponentId === focused.id || e.toComponentId === focused.id,
    );

    const visibleIds = new Set<string>([focused.id]);

    for (const e of relevantEdges) {
      visibleIds.add(e.fromComponentId);

      if (e.toComponentId) visibleIds.add(e.toComponentId);
    }

    const nodes: ZoomViewNode[] = [];
    const mermaidIdById = new Map<string, string>();

    for (const id of [...visibleIds].sort(compareStrings)) {
      const cmp = cmpById.get(id);

      if (!cmp) continue;
      const mId = toMermaidNodeId("cmp", cmp.id);
      mermaidIdById.set(cmp.id, mId);
      const isFocused = cmp.id === focused.id;
      nodes.push({
        id: cmp.id,
        mermaidId: mId,
        label: `<${cmp.name} />${cmp.props.length > 0 ? ` (${cmp.props.slice(0, 3).join(", ")})` : ""}`,
        subtitle: `${cmp.framework} · ${cmp.span.file}:${cmp.span.startLine}`,
        kind: "component",
        glyph: isFocused ? "stadium" : "rounded",
        styleClass: isFocused ? "componentRoot" : "componentNode",
        groupId: null,
        drillTarget: {
          level: 2,
          focusId: cmp.id,
          label: `<${cmp.name} /> Render Tree`,
        },
        span: cmp.span,
        detail: `${cmp.framework} · props: [${cmp.props.join(", ")}] · hooks: [${cmp.hooks.join(", ")}]`,
      });
    }

    const edges: ZoomViewEdge[] = [];

    for (const edge of relevantEdges) {
      const fromMid = mermaidIdById.get(edge.fromComponentId);

      if (!fromMid) continue;
      let targetId = edge.toComponentId;
      let toMid = targetId ? mermaidIdById.get(targetId) : undefined;

      if (!toMid) {
        targetId = `extcmp:${edge.toComponentName}`;
        toMid = mermaidIdById.get(targetId);

        if (!toMid) {
          toMid = toMermaidNodeId("extcmp", targetId);
          mermaidIdById.set(targetId, toMid);
          nodes.push({
            id: targetId,
            mermaidId: toMid,
            label: `<${edge.toComponentName} />`,
            subtitle: "external component",
            kind: "external-component",
            glyph: "rectangle",
            styleClass: "componentExternal",
            groupId: null,
            drillTarget: null,
            span: null,
            detail: `External component <${edge.toComponentName} />`,
          });
        }
      }

      edges.push({
        id: edge.id,
        fromId: edge.fromComponentId,
        toId: targetId!,
        fromMermaidId: fromMid,
        toMermaidId: toMid,
        label: componentEdgeLabel(edge.kind, edge.condition, edge.propsPassed),
        style:
          edge.kind === "conditional" || edge.kind === "async" || edge.kind === "dynamic"
            ? "dashed"
            : "solid",
      });
    }

    return {
      level: 1,
      focusId: focused.id,
      title: `<${focused.name} /> — Subtree`,
      subtitle: `${focused.framework} · ${focused.props.length} props · ${focused.hooks.length} hooks · ${edges.length} links`,
      groups: [],
      nodes,
      edges,
      breadcrumbs: [
        { level: 0, focusId: null, label: `${ir.projectName} (Components)` },
        { level: 1, focusId: focused.id, label: `<${focused.name} />` },
      ],
      parentTarget: { level: 0, focusId: null, label: `${ir.projectName} (Components)` },
      defaultZoomInTarget: {
        level: 2,
        focusId: focused.id,
        label: `<${focused.name} /> Render Tree`,
      },
      focusSpan: focused.span,
      digest: buildModeViewDigest("components", 1, focused.id, nodes, edges),
    };
  }

  // Level 2: Component Internal Render Tree (conditions, loops, slots, child components)
  const target = resolveComponentFocus(ir, rawFocus) ?? roots[0] ?? ir.components[0]!;
  const mermaidIdByRenderId = new Map<string, string>();

  const nodes: ZoomViewNode[] = target.renderNodes.map((rn) => {
    const mId = toMermaidNodeId("crn", rn.id);
    mermaidIdByRenderId.set(rn.id, mId);

    const glyph: ZoomViewNodeGlyph =
      rn.kind === "root"
        ? "stadium"
        : rn.kind === "condition"
          ? "diamond"
          : rn.kind === "loop"
            ? "hexagon"
            : rn.kind === "child"
              ? "subroutine"
              : "rounded";

    const styleClass: ZoomViewNodeStyle =
      rn.kind === "root"
        ? "componentRoot"
        : rn.kind === "condition"
          ? "componentCond"
          : rn.kind === "loop"
            ? "componentLoop"
            : rn.kind === "slot"
              ? "componentSlot"
              : rn.kind === "await"
                ? "componentAwait"
                : rn.targetComponentId
                  ? "componentNode"
                  : "componentExternal";

    const canDrill = Boolean(rn.targetComponentId && rn.targetComponentId !== target.id);
    const childCmp = rn.targetComponentId ? cmpById.get(rn.targetComponentId) : undefined;

    return {
      id: rn.id,
      mermaidId: mId,
      label: rn.label,
      subtitle: `${rn.kind}${rn.span ? ` · L${rn.span.startLine}` : ""}`,
      kind: rn.kind,
      glyph,
      styleClass,
      groupId: null,
      drillTarget:
        canDrill && childCmp
          ? { level: 2, focusId: childCmp.id, label: `<${childCmp.name} />` }
          : null,
      span: rn.span,
      detail: rn.detail,
    };
  });

  const edges: ZoomViewEdge[] = [];

  for (const re of target.renderEdges) {
    const fromMid = mermaidIdByRenderId.get(re.from);
    const toMid = mermaidIdByRenderId.get(re.to);

    if (!fromMid || !toMid) continue;
    edges.push({
      id: re.id,
      fromId: re.from,
      toId: re.to,
      fromMermaidId: fromMid,
      toMermaidId: toMid,
      label: re.label,
      style: re.style,
    });
  }

  const firstChildDrill = nodes.find((n) => n.drillTarget !== null)?.drillTarget ?? null;

  return {
    level: 2,
    focusId: target.id,
    title: `<${target.name} /> — Render Tree`,
    subtitle: `${target.framework} · ${target.span.file}:${target.span.startLine} · ${nodes.length} render nodes`,
    groups: [],
    nodes,
    edges,
    breadcrumbs: [
      { level: 0, focusId: null, label: `${ir.projectName} (Components)` },
      { level: 1, focusId: target.id, label: `<${target.name} />` },
      { level: 2, focusId: target.id, label: "Render Tree" },
    ],
    parentTarget: { level: 1, focusId: target.id, label: `<${target.name} />` },
    defaultZoomInTarget: firstChildDrill,
    focusSpan: target.span,
    digest: buildModeViewDigest("components", 2, target.id, nodes, edges),
  };
}

function dataNodeGlyph(kind: DataTreeNode["kind"]): ZoomViewNodeGlyph {
  switch (kind) {
    case "document":
      return "stadium";
    case "object":
      return "rounded";
    case "array":
      return "hexagon";
    case "alias":
      return "subroutine";
    case "string":
    case "number":
    case "boolean":
    case "null":
      return "rectangle";
  }
}

function dataNodeStyle(kind: DataTreeNode["kind"], isRoot: boolean): ZoomViewNodeStyle {
  if (isRoot || kind === "document") return "dataDoc";

  switch (kind) {
    case "object":
      return "dataObject";
    case "array":
      return "dataArray";
    case "alias":
      return "dataAlias";
    case "string":
    case "number":
    case "boolean":
    case "null":
      return "dataScalar";
  }
}

function formatDataLabel(node: DataTreeNode): string {
  const anchorTag = node.anchor ? ` &${node.anchor}` : "";

  if (node.kind === "object" || node.kind === "array") {
    return `${node.key}${anchorTag} (${node.valuePreview ?? node.kind})`;
  }

  return `${node.key}: ${node.valuePreview ?? "null"}`;
}

interface DataFocusMatch {
  readonly doc: DataTreeDocument | null;
  readonly node: DataTreeNode | null;
}

function findDataDocumentAndNode(
  ir: CodeflowIR,
  rawFocus: string | null | undefined,
): DataFocusMatch {
  if (ir.dataTrees.length === 0) return { doc: null, node: null };

  if (!rawFocus) {
    const firstDoc = ir.dataTrees[0]!;

    return {
      doc: firstDoc,
      node: firstDoc.nodes.find((n) => n.id === firstDoc.rootNodeId) ?? firstDoc.nodes[0] ?? null,
    };
  }

  // Exact doc match
  const exactDoc = ir.dataTrees.find(
    (d) => d.id === rawFocus || d.path === rawFocus || d.name === rawFocus,
  );

  if (exactDoc) {
    return {
      doc: exactDoc,
      node: exactDoc.nodes.find((n) => n.id === exactDoc.rootNodeId) ?? exactDoc.nodes[0] ?? null,
    };
  }

  // Exact node match
  for (const doc of ir.dataTrees) {
    const hit = doc.nodes.find(
      (n) => n.id === rawFocus || n.path === rawFocus || n.key === rawFocus,
    );

    if (hit) return { doc, node: hit };
  }

  const firstDoc = ir.dataTrees[0]!;

  return {
    doc: firstDoc,
    node: firstDoc.nodes.find((n) => n.id === firstDoc.rootNodeId) ?? firstDoc.nodes[0] ?? null,
  };
}

export function renderDataTreeAtLevel(
  ir: CodeflowIR,
  level: ZoomLevel,
  rawFocus: string | null | undefined,
): ZoomView {
  if (ir.dataTrees.length === 0) {
    return {
      level,
      focusId: null,
      title: `${ir.projectName} — Data Tree`,
      subtitle: "No JSON or YAML documents detected",
      groups: [],
      nodes: [],
      edges: [],
      breadcrumbs: [{ level: 0, focusId: null, label: ir.projectName }],
      parentTarget: null,
      defaultZoomInTarget: null,
      focusSpan: null,
      digest: buildModeViewDigest("data", level, null, [], []),
    };
  }

  // Level 0: All JSON/YAML documents + top-level sections (depth <= 2) + semantic links
  if (level === 0) {
    const maxDepth = ir.dataTrees.length > 1 ? 2 : 2;
    const nodes: ZoomViewNode[] = [];
    const groups: ZoomViewGroup[] = [];
    const edges: ZoomViewEdge[] = [];
    const mermaidIdById = new Map<string, string>();
    const useGroups = ir.dataTrees.length > 1;

    for (const doc of ir.dataTrees) {
      const visible = doc.nodes.filter((n) => n.depth <= maxDepth);
      const visibleSet = new Set(visible.map((n) => n.id));
      const groupId = useGroups ? `dgrp:${doc.id}` : null;
      const groupNodeIds: string[] = [];

      for (const dn of visible) {
        const mId = toMermaidNodeId("dat", dn.id);
        mermaidIdById.set(dn.id, mId);
        const isRoot = dn.id === doc.rootNodeId;
        const hasChildren = dn.childIds.length > 0;
        nodes.push({
          id: dn.id,
          mermaidId: mId,
          label: isRoot ? `${doc.name} (${doc.format.toUpperCase()})` : formatDataLabel(dn),
          subtitle: `${dn.kind} · ${dn.path} · L${dn.span.startLine}`,
          kind: dn.kind,
          glyph: dataNodeGlyph(dn.kind),
          styleClass: dataNodeStyle(dn.kind, isRoot),
          groupId,
          drillTarget: isRoot
            ? { level: 1, focusId: doc.id, label: doc.path }
            : hasChildren
              ? { level: 2, focusId: dn.id, label: dn.path }
              : null,
          span: dn.span,
          detail: `${doc.path} · ${dn.path} (${dn.kind})`,
        });
        groupNodeIds.push(dn.id);
      }

      if (useGroups && groupId) {
        groups.push({
          id: groupId,
          mermaidId: toMermaidNodeId("dgrp", groupId),
          label: doc.path,
          nodeIds: groupNodeIds,
        });
      }

      // Tree parent -> child edges
      for (const dn of visible) {
        if (!dn.parentId || !visibleSet.has(dn.parentId)) continue;
        const fromMid = mermaidIdById.get(dn.parentId);
        const toMid = mermaidIdById.get(dn.id);

        if (!fromMid || !toMid) continue;
        edges.push({
          id: `dtree:${dn.parentId}->${dn.id}`,
          fromId: dn.parentId,
          toId: dn.id,
          fromMermaidId: fromMid,
          toMermaidId: toMid,
          label: null,
          style: "solid",
        });
      }

      // Semantic links visible at this level (depends_on, needs, $ref, *alias)
      for (const link of doc.links) {
        const fromMid = mermaidIdById.get(link.fromNodeId);
        const toMid = mermaidIdById.get(link.toNodeId);

        if (!fromMid || !toMid) continue;
        edges.push({
          id: link.id,
          fromId: link.fromNodeId,
          toId: link.toNodeId,
          fromMermaidId: fromMid,
          toMermaidId: toMid,
          label: link.label,
          style: "dashed",
        });
      }
    }

    const firstDoc = ir.dataTrees[0]!;

    return {
      level: 0,
      focusId: null,
      title: `${ir.projectName} — Data Tree`,
      subtitle: `${ir.dataTrees.length} ${ir.dataTrees.length === 1 ? "document" : "documents"} · ${nodes.length} nodes · ${edges.length} edges`,
      groups,
      nodes,
      edges,
      breadcrumbs: [{ level: 0, focusId: null, label: `${ir.projectName} (Data)` }],
      parentTarget: null,
      defaultZoomInTarget: { level: 1, focusId: firstDoc.id, label: firstDoc.path },
      focusSpan: null,
      digest: buildModeViewDigest("data", 0, null, nodes, edges),
    };
  }

  // Level 1 (Document Structure Tree up to depth 3) & Level 2 (Focused Branch Subtree)
  const { doc, node: rawTargetNode } = findDataDocumentAndNode(ir, rawFocus);

  if (!doc || !rawTargetNode) {
    return renderDataTreeAtLevel(ir, 0, null);
  }

  const nodeById = new Map(doc.nodes.map((n) => [n.id, n]));

  const rootNode =
    level === 1
      ? (nodeById.get(doc.rootNodeId) ?? rawTargetNode)
      : rawTargetNode.childIds.length > 0
        ? rawTargetNode
        : (doc.nodes.find((n) => n.depth === 1 && n.childIds.length > 0) ?? rawTargetNode);

  const maxRelativeDepth = level === 1 ? 3 : 4;
  const maxNodes = 80;
  const collected: DataTreeNode[] = [];
  const queue: Array<{ node: DataTreeNode; relDepth: number }> = [{ node: rootNode, relDepth: 0 }];
  const seen = new Set<string>([rootNode.id]);

  while (queue.length > 0 && collected.length < maxNodes) {
    const current = queue.shift()!;
    collected.push(current.node);

    if (current.relDepth < maxRelativeDepth) {
      for (const cid of current.node.childIds) {
        if (seen.has(cid)) continue;
        const child = nodeById.get(cid);

        if (child) {
          seen.add(cid);
          queue.push({ node: child, relDepth: current.relDepth + 1 });
        }
      }
    }
  }

  const visibleSet = new Set(collected.map((n) => n.id));
  const mermaidIdById = new Map<string, string>();

  const nodes: ZoomViewNode[] = collected.map((dn) => {
    const mId = toMermaidNodeId("dat", dn.id);
    mermaidIdById.set(dn.id, mId);
    const isSubRoot = dn.id === rootNode.id;
    const canDrill = !isSubRoot && dn.childIds.length > 0;

    return {
      id: dn.id,
      mermaidId: mId,
      label:
        isSubRoot && dn.id === doc.rootNodeId
          ? `${doc.name} (${doc.format.toUpperCase()})`
          : formatDataLabel(dn),
      subtitle: `${dn.kind} · ${dn.path} · L${dn.span.startLine}`,
      kind: dn.kind,
      glyph: dataNodeGlyph(dn.kind),
      styleClass: dataNodeStyle(dn.kind, isSubRoot),
      groupId: null,
      drillTarget: canDrill ? { level: 2, focusId: dn.id, label: dn.path } : null,
      span: dn.span,
      detail: `${doc.path} · ${dn.path} (${dn.kind})`,
    };
  });

  const edges: ZoomViewEdge[] = [];

  for (const dn of collected) {
    if (!dn.parentId || !visibleSet.has(dn.parentId)) continue;
    const fromMid = mermaidIdById.get(dn.parentId);
    const toMid = mermaidIdById.get(dn.id);

    if (!fromMid || !toMid) continue;
    edges.push({
      id: `dtree:${dn.parentId}->${dn.id}`,
      fromId: dn.parentId,
      toId: dn.id,
      fromMermaidId: fromMid,
      toMermaidId: toMid,
      label: null,
      style: "solid",
    });
  }

  for (const link of doc.links) {
    const fromMid = mermaidIdById.get(link.fromNodeId);
    const toMid = mermaidIdById.get(link.toNodeId);

    if (!fromMid || !toMid) continue;
    edges.push({
      id: link.id,
      fromId: link.fromNodeId,
      toId: link.toNodeId,
      fromMermaidId: fromMid,
      toMermaidId: toMid,
      label: link.label,
      style: "dashed",
    });
  }

  const breadcrumbs: BreadcrumbItem[] = [
    { level: 0, focusId: null, label: `${ir.projectName} (Data)` },
    { level: 1, focusId: doc.id, label: doc.path },
  ];

  if (level === 2 && rootNode.id !== doc.rootNodeId) {
    breadcrumbs.push({ level: 2, focusId: rootNode.id, label: rootNode.path });
  }

  const parentTarget: ZoomTarget =
    level === 1
      ? { level: 0, focusId: null, label: `${ir.projectName} (Data)` }
      : rootNode.parentId && rootNode.parentId !== doc.rootNodeId
        ? {
            level: 2,
            focusId: rootNode.parentId,
            label: nodeById.get(rootNode.parentId)?.path ?? doc.path,
          }
        : { level: 1, focusId: doc.id, label: doc.path };

  const firstDrill = nodes.find((n) => n.drillTarget !== null)?.drillTarget ?? null;

  return {
    level,
    focusId: level === 1 ? doc.id : rootNode.id,
    title: level === 1 ? doc.path : `${doc.name} · ${rootNode.path}`,
    subtitle: `${doc.format.toUpperCase()} · ${nodes.length} nodes · ${edges.length} edges`,
    groups: [],
    nodes,
    edges,
    breadcrumbs,
    parentTarget,
    defaultZoomInTarget: firstDrill,
    focusSpan: rootNode.span,
    digest: buildModeViewDigest("data", level, level === 1 ? doc.id : rootNode.id, nodes, edges),
  };
}
