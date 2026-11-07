import type { Screen } from "./manifest.ts";

export type FlowNode = {
  readonly screen: Screen;
  /** False for an ancestor kept only to show where a matching screen sits in its flow. */
  readonly matched: boolean;
  readonly children: readonly FlowNode[];
};

/**
 * Nests each screen under the screen it was reached from. A screen whose source is missing or
 * listed after it starts its own flow, so every screen appears exactly once.
 */
export const buildFlows = (screens: readonly Screen[]): FlowNode[] => {
  const roots: FlowNode[] = [];
  const placed = new Map<string, FlowNode[]>();

  for (const screen of screens) {
    const children: FlowNode[] = [];

    const siblings =
      screen.reachedFrom === null ? undefined : placed.get(screen.reachedFrom.screenId);

    (siblings ?? roots).push({ screen, matched: true, children });
    placed.set(screen.id, children);
  }

  return roots;
};

export const filterFlows = (
  flows: readonly FlowNode[],
  keep: (screen: Screen) => boolean,
): FlowNode[] =>
  flows.flatMap((node) => {
    const children = filterFlows(node.children, keep);
    const matched = keep(node.screen);

    return matched || children.length > 0 ? [{ screen: node.screen, matched, children }] : [];
  });

/** Every node, each parent before its children and siblings in order. */
export const flowOrder = (flows: readonly FlowNode[]): FlowNode[] =>
  flows.flatMap((node) => [node, ...flowOrder(node.children)]);
