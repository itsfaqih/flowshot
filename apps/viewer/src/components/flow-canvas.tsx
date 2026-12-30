import {
  mount,
  type DiagramData,
  type DiagramView,
  type EdgeData,
  type Highlight,
  type ViewProps,
} from "@diagram/view";
import { useNavigate } from "@tanstack/react-router";
import { flowOrder, type FlowNode } from "@/lib/flow";
import { shotUrl, type Manifest, type Screen } from "@/lib/manifest-schema";
import { Maximize, ZoomIn, ZoomOut } from "lucide-react";
import { useEffect, useEffectEvent, useMemo, useRef, useState } from "react";
import { Button } from "@/components/ui/button";
import { resolveCanvasTheme } from "@/lib/canvas-theme";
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

const lacksWebGL2 = (): boolean => document.createElement("canvas").getContext("webgl2") === null;

/** The canvas theme, read again from the tokens whenever the colour scheme flips. */
const useCanvasTheme = () => {
  const [theme, setTheme] = useState(resolveCanvasTheme);

  useEffect(() => {
    const scheme = matchMedia("(prefers-color-scheme: dark)");
    const change = () => setTheme(resolveCanvasTheme());
    scheme.addEventListener("change", change);

    return () => scheme.removeEventListener("change", change);
  }, []);

  return theme;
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
  const [unsupported] = useState(lacksWebGL2);
  const theme = useCanvasTheme();
  const data = useMemo(() => toDiagram(flows, viewport), [flows, viewport]);
  const highlight = useMemo(() => highlightOf(flows), [flows]);

  const props: ViewProps = {
    data,
    label: "Flows",
    highlight,
    theme,
    onActivate: (id) => void navigate({ to: "/screens/$id", params: { id }, search }),
  };

  const create = useEffectEvent((element: HTMLElement) => mount(element, props));

  useEffect(() => {
    if (host.current === null || unsupported) return;
    const mounted = create(host.current);
    view.current = mounted;

    return () => {
      mounted.destroy();
      view.current = null;
    };
  }, [unsupported]);

  useEffect(() => view.current?.update(props));

  return (
    <div className="relative -mx-4 h-[min(70dvh,44rem)] min-h-80 overflow-hidden border-y sm:mx-0 sm:rounded-xl sm:border">
      <div ref={host} className="size-full" />
      {unsupported ? (
        <p className="absolute inset-0 grid place-items-center bg-muted p-6 text-center text-sm text-muted-foreground">
          This browser can't draw the flows. It needs WebGL2.
        </p>
      ) : (
        <fieldset className="absolute right-2 bottom-2 flex gap-1">
          <legend className="sr-only">Zoom</legend>
          <Button
            variant="outline"
            size="icon-sm"
            aria-label="Zoom out"
            onClick={() => view.current?.zoom(0.8)}
          >
            <ZoomOut />
          </Button>
          <Button
            variant="outline"
            size="icon-sm"
            aria-label="Zoom in"
            onClick={() => view.current?.zoom(1.25)}
          >
            <ZoomIn />
          </Button>
          <Button
            variant="outline"
            size="icon-sm"
            aria-label="Fit to view"
            onClick={() => view.current?.fit()}
          >
            <Maximize />
          </Button>
        </fieldset>
      )}
    </div>
  );
};
