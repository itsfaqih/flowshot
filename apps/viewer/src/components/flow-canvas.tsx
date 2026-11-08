import {
  mount,
  type DiagramData,
  type DiagramView,
  type EdgeData,
  type Highlight,
  type ViewProps,
} from "@diagram/view";
import { useNavigate } from "@tanstack/react-router";
import { flowOrder, type FlowNode } from "flowshot/flow";
import { shotUrl, type Manifest, type Screen } from "flowshot/manifest";
import { useEffect, useEffectEvent, useMemo, useRef } from "react";
import { pluralize, screenTitle, triggerLabel } from "@/lib/format";
import type { ViewerSearch } from "@/lib/manifest";

const edgeInto = (from: string, screen: Screen): EdgeData => {
  const edge: EdgeData = {
    from,
    to: screen.id,
    kind: screen.kind === "state" ? "state" : "navigation",
  };

  return screen.reachedFrom === null
    ? edge
    : { ...edge, label: triggerLabel(screen.reachedFrom.trigger) };
};

const toDiagram = (flows: readonly FlowNode[], crop: Manifest["viewport"]): DiagramData => {
  const nodes = flowOrder(flows);

  return {
    crop,
    nodes: nodes.map(({ screen }) => ({
      id: screen.id,
      title: screenTitle(screen),
      subtitle: screen.urlPattern,
      badge: pluralize(screen.examples.length, "URL"),
      image: shotUrl(screen),
    })),
    edges: nodes.flatMap((node) =>
      node.children.map((child) => edgeInto(node.screen.id, child.screen)),
    ),
  };
};

const highlightOf = (flows: readonly FlowNode[]): Highlight | null => {
  const nodes = flowOrder(flows);

  if (nodes.every((node) => node.matched)) return null;

  const ids = (matched: boolean) =>
    new Set(nodes.filter((node) => node.matched === matched).map((node) => node.screen.id));

  return { match: ids(true), context: ids(false) };
};

export const FlowCanvas = ({
  flows,
  viewport,
  search,
}: {
  readonly flows: readonly FlowNode[];
  readonly viewport: Manifest["viewport"];
  readonly search: ViewerSearch;
}) => {
  const navigate = useNavigate();
  const host = useRef<HTMLDivElement>(null);
  const view = useRef<DiagramView | null>(null);
  const data = useMemo(() => toDiagram(flows, viewport), [flows, viewport]);
  const highlight = useMemo(() => highlightOf(flows), [flows]);

  const props: ViewProps = {
    data,
    label: "Flows",
    highlight,
    onActivate: (id) => void navigate({ to: "/screens/$id", params: { id }, search }),
  };

  const create = useEffectEvent((element: HTMLElement) => mount(element, props));

  useEffect(() => {
    if (host.current === null) return;
    const mounted = create(host.current);
    view.current = mounted;

    return () => {
      mounted.destroy();
      view.current = null;
    };
  }, []);

  useEffect(() => view.current?.update(props));

  return (
    <div
      ref={host}
      className="flow-canvas -mx-4 h-[min(70dvh,44rem)] min-h-80 overflow-hidden border-y sm:mx-0 sm:rounded-xl sm:border"
    />
  );
};
