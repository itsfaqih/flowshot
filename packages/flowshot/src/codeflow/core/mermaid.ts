import { compareStrings, fnv1a64Hex } from "./id.ts";
import type { CodeflowIR } from "./ir.ts";
import {
  renderAtLevel,
  type DiagramMode,
  type ZoomLevel,
  type ZoomView,
  type ZoomViewEdgeStyle,
  type ZoomViewNode,
  type ZoomViewNodeGlyph,
  type ZoomViewNodeStyle,
} from "./zoom.ts";

export type MermaidDirection = "TD" | "LR";

export interface MermaidEmitOptions {
  readonly direction?: MermaidDirection;
  readonly includeStyles?: boolean;
  readonly includeHeaderComment?: boolean;
  readonly mode?: DiagramMode;
}

export interface MermaidEmitResult {
  readonly code: string;
  readonly view: ZoomView;
  readonly nodeByMermaidId: Readonly<Record<string, ZoomViewNode>>;
  readonly digest: string;
}

/**
 * Escapes arbitrary source code text so it is 100% safe inside quoted Mermaid node labels.
 */
export function escapeMermaidLabel(raw: string): string {
  return raw
    .replace(/&/g, "&amp;")
    .replace(/"/g, "&quot;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/#/g, "&#35;")
    .replace(/`/g, "'")
    .replace(/\r?\n/g, " ")
    .replace(/\s+/g, " ")
    .trim();
}

/**
 * Escapes text for Mermaid edge labels (`-->|"..."|`).
 */
export function escapeMermaidEdgeLabel(raw: string): string {
  return escapeMermaidLabel(raw).replace(/\|/g, "&#124;");
}

function formatNodeDeclaration(mermaidId: string, glyph: ZoomViewNodeGlyph, label: string): string {
  const escaped = escapeMermaidLabel(label);

  switch (glyph) {
    case "stadium":
      return `${mermaidId}(["${escaped}"])`;
    case "rounded":
      return `${mermaidId}("${escaped}")`;
    case "diamond":
      return `${mermaidId}{"${escaped}"}`;
    case "hexagon":
      return `${mermaidId}{{"${escaped}"}}`;
    case "subroutine":
      return `${mermaidId}[["${escaped}"]]`;
    case "rectangle":
      return `${mermaidId}["${escaped}"]`;
    default: {
      const _exhaustive: never = glyph;

      return _exhaustive;
    }
  }
}

function formatEdgeArrow(style: ZoomViewEdgeStyle, label: string | null): string {
  if (label && label.trim().length > 0) {
    const safe = escapeMermaidEdgeLabel(label);

    switch (style) {
      case "dashed":
        return `-.->|"${safe}"|`;
      case "thick":
        return `==>|"${safe}"|`;
      case "solid":
        return `-->|"${safe}"|`;
      default: {
        const _exhaustive: never = style;

        return _exhaustive;
      }
    }
  }

  switch (style) {
    case "dashed":
      return "-.->";
    case "thick":
      return "==>";
    case "solid":
      return "-->";
    default: {
      const _exhaustive: never = style;

      return _exhaustive;
    }
  }
}

const STYLE_CLASS_DEFS: Readonly<Record<ZoomViewNodeStyle, string>> = {
  module: "fill:#f8fafc,stroke:#64748b,color:#0f172a,stroke-width:1.5px",
  moduleFocused: "fill:#eff6ff,stroke:#2563eb,color:#1e3a8a,stroke-width:2px",
  symbolExported: "fill:#eff6ff,stroke:#2563eb,color:#0f172a,stroke-width:1.5px",
  symbolInternal: "fill:#f8fafc,stroke:#94a3b8,color:#334155,stroke-width:1.25px",
  symbolClass: "fill:#f5f3ff,stroke:#7c3aed,color:#2e1065,stroke-width:1.5px",
  symbolExternal:
    "fill:#f1f5f9,stroke:#cbd5e1,color:#475569,stroke-width:1px,stroke-dasharray: 4 3",
  cfgEntry: "fill:#ecfdf5,stroke:#059669,color:#064e3b,stroke-width:1.75px",
  cfgExit: "fill:#f1f5f9,stroke:#475569,color:#0f172a,stroke-width:1.75px",
  cfgProcess: "fill:#ffffff,stroke:#94a3b8,color:#0f172a,stroke-width:1.25px",
  cfgDecision: "fill:#fffbeb,stroke:#d97706,color:#78350f,stroke-width:1.5px",
  cfgLoop: "fill:#eef2ff,stroke:#4f46e5,color:#312e81,stroke-width:1.5px",
  cfgCall: "fill:#eff6ff,stroke:#2563eb,color:#1e3a8a,stroke-width:1.5px",
  cfgAwait: "fill:#ecfeff,stroke:#0891b2,color:#164e63,stroke-width:1.5px",
  cfgTry: "fill:#f8fafc,stroke:#64748b,color:#334155,stroke-width:1.25px",
  cfgCatch: "fill:#fff7ed,stroke:#ea580c,color:#7c2d12,stroke-width:1.5px",
  cfgFinally: "fill:#f8fafc,stroke:#64748b,color:#334155,stroke-width:1.25px",
  cfgReturn: "fill:#ecfdf5,stroke:#10b981,color:#065f46,stroke-width:1.5px",
  cfgThrow: "fill:#fef2f2,stroke:#dc2626,color:#7f1d1d,stroke-width:1.5px",
  componentRoot: "fill:#eff6ff,stroke:#2563eb,color:#1e3a8a,stroke-width:2px",
  componentNode: "fill:#f0fdf4,stroke:#16a34a,color:#14532d,stroke-width:1.5px",
  componentExternal:
    "fill:#f8fafc,stroke:#cbd5e1,color:#475569,stroke-width:1px,stroke-dasharray: 4 3",
  componentCond: "fill:#fffbeb,stroke:#d97706,color:#78350f,stroke-width:1.5px",
  componentLoop: "fill:#eef2ff,stroke:#4f46e5,color:#312e81,stroke-width:1.5px",
  componentSlot: "fill:#fdf4ff,stroke:#c026d3,color:#701a75,stroke-width:1.5px",
  componentAwait: "fill:#ecfeff,stroke:#0891b2,color:#164e63,stroke-width:1.5px",
  dataDoc: "fill:#eff6ff,stroke:#2563eb,color:#1e3a8a,stroke-width:1.75px",
  dataObject: "fill:#f8fafc,stroke:#475569,color:#0f172a,stroke-width:1.5px",
  dataArray: "fill:#f5f3ff,stroke:#7c3aed,color:#2e1065,stroke-width:1.5px",
  dataScalar: "fill:#ffffff,stroke:#94a3b8,color:#334155,stroke-width:1.25px",
  dataAlias: "fill:#ecfeff,stroke:#0891b2,color:#164e63,stroke-width:1.5px",
};

/**
 * Deterministically emits a valid Mermaid `flowchart` diagram from any ZoomView.
 */
export function emitMermaidFromView(
  view: ZoomView,
  options: MermaidEmitOptions = {},
): MermaidEmitResult {
  const direction: MermaidDirection = options.direction ?? (view.level === 0 ? "LR" : "TD");
  const includeStyles = options.includeStyles ?? true;
  const includeHeaderComment = options.includeHeaderComment ?? true;

  const lines: string[] = [];

  if (includeHeaderComment) {
    lines.push(
      `%% codeflow deterministic flowchart | level=${view.level} | focus=${view.focusId ?? "root"} | digest=${view.digest}`,
    );
  }

  lines.push(`flowchart ${direction}`);

  const nodeById = new Map<string, ZoomViewNode>();
  const nodeByMermaidId: Record<string, ZoomViewNode> = {};

  for (const node of view.nodes) {
    nodeById.set(node.id, node);
    nodeByMermaidId[node.mermaidId] = node;
  }

  if (view.nodes.length === 0) {
    lines.push('  empty_state(["No nodes in current view"])');
  } else {
    const emittedNodeIds = new Set<string>();

    // Emit subgraphs deterministically
    for (const group of view.groups) {
      const safeGroupLabel = escapeMermaidLabel(group.label);
      lines.push(`  subgraph ${group.mermaidId}["${safeGroupLabel}"]`);

      for (const nodeId of group.nodeIds) {
        const node = nodeById.get(nodeId);

        if (!node) continue;
        lines.push(`    ${formatNodeDeclaration(node.mermaidId, node.glyph, node.label)}`);
        emittedNodeIds.add(node.id);
      }

      lines.push("  end");
    }

    // Emit ungrouped nodes deterministically
    for (const node of view.nodes) {
      if (emittedNodeIds.has(node.id)) continue;
      lines.push(`  ${formatNodeDeclaration(node.mermaidId, node.glyph, node.label)}`);
      emittedNodeIds.add(node.id);
    }

    // Emit edges
    if (view.edges.length > 0) {
      lines.push("");

      for (const edge of view.edges) {
        const arrow = formatEdgeArrow(edge.style, edge.label);
        lines.push(`  ${edge.fromMermaidId} ${arrow} ${edge.toMermaidId}`);
      }
    }

    // Emit deterministic classDef and class assignments (only for styles actually used)
    if (includeStyles) {
      const usedStyles = new Map<ZoomViewNodeStyle, string[]>();

      for (const node of view.nodes) {
        const bucket = usedStyles.get(node.styleClass) ?? [];
        bucket.push(node.mermaidId);
        usedStyles.set(node.styleClass, bucket);
      }

      const sortedStyleNames = [...usedStyles.keys()].sort(compareStrings);

      if (sortedStyleNames.length > 0) {
        lines.push("");

        for (const styleName of sortedStyleNames) {
          lines.push(`  classDef ${styleName} ${STYLE_CLASS_DEFS[styleName]}`);
        }

        for (const styleName of sortedStyleNames) {
          const ids = (usedStyles.get(styleName) ?? []).slice().sort(compareStrings);

          if (ids.length > 0) {
            lines.push(`  class ${ids.join(",")} ${styleName}`);
          }
        }
      }
    }
  }

  const code = `${lines.join("\n")}\n`;

  return {
    code,
    view,
    nodeByMermaidId,
    digest: fnv1a64Hex(code),
  };
}

/**
 * Convenience helper: projects an IR directly to a semantic zoom level and emits Mermaid.
 */
export function emitMermaid(
  ir: CodeflowIR,
  level: ZoomLevel,
  focusId?: string | null,
  options?: MermaidEmitOptions,
): MermaidEmitResult {
  const view = renderAtLevel(ir, level, focusId, options?.mode ?? "code");

  return emitMermaidFromView(view, options);
}
