import type { ZoomViewNode } from "flowshot/codeflow";
import { Check, Copy, Minus, Plus, RotateCcw } from "lucide-react";
import mermaid from "mermaid";
import { useEffect, useId, useRef, useState } from "react";
import { Button } from "@/components/ui/button";

let initializedTheme: "dark" | "default" | null = null;

const detectDarkMode = (): boolean =>
  typeof window !== "undefined" && window.matchMedia("(prefers-color-scheme: dark)").matches;

const ensureMermaidTheme = (dark: boolean): void => {
  const nextTheme = dark ? "dark" : "default";

  if (initializedTheme === nextTheme) return;

  mermaid.initialize({
    startOnLoad: false,
    securityLevel: "strict",
    theme: nextTheme,
    flowchart: { curve: "basis" },
  });

  initializedTheme = nextTheme;
};

export const MermaidDiagram = ({
  code,
  nodeByMermaidId,
  onSelectNode,
}: {
  readonly code: string;
  readonly nodeByMermaidId: Readonly<Record<string, ZoomViewNode>>;
  readonly onSelectNode?: ((node: ZoomViewNode) => void) | undefined;
}) => {
  const rawId = useId();
  const safeId = rawId.replace(/[^a-zA-Z0-9]/g, "");
  const containerRef = useRef<HTMLDivElement>(null);
  const renderCountRef = useRef(0);
  const copyTimerRef = useRef<ReturnType<typeof setTimeout> | null>(null);
  const [svg, setSvg] = useState<string>("");
  const [error, setError] = useState<string | null>(null);
  const [zoom, setZoom] = useState(1);
  const [copied, setCopied] = useState(false);
  const [dark, setDark] = useState<boolean>(detectDarkMode);

  useEffect(
    () => () => {
      if (copyTimerRef.current !== null) clearTimeout(copyTimerRef.current);
    },
    [],
  );

  useEffect(() => {
    const query = window.matchMedia("(prefers-color-scheme: dark)");
    const onChange = () => setDark(query.matches);
    query.addEventListener("change", onChange);

    return () => query.removeEventListener("change", onChange);
  }, []);

  useEffect(() => {
    let active = true;
    ensureMermaidTheme(dark);

    renderCountRef.current += 1;
    const renderId = `mmd_${safeId}_${renderCountRef.current}`;

    void mermaid
      .render(renderId, code)
      .then((result) => {
        if (!active) return;
        setSvg(result.svg);
        setError(null);
      })
      .catch((err: Error) => {
        if (!active) return;
        setError(err.message);
      });

    return () => {
      active = false;
    };
  }, [code, dark, safeId]);

  useEffect(() => {
    const el = containerRef.current;

    if (el === null || onSelectNode === undefined) return;

    const onClick = (event: MouseEvent) => {
      const target = event.target instanceof Element ? event.target.closest("g.node") : null;

      if (target === null) return;
      const domId = target.id;

      for (const [mId, node] of Object.entries(nodeByMermaidId)) {
        if (domId.includes(mId)) {
          onSelectNode(node);

          return;
        }
      }
    };

    el.addEventListener("click", onClick);

    return () => el.removeEventListener("click", onClick);
  }, [nodeByMermaidId, onSelectNode]);

  const handleCopy = () => {
    void navigator.clipboard
      .writeText(code)
      .then(() => {
        setCopied(true);

        if (copyTimerRef.current !== null) clearTimeout(copyTimerRef.current);
        copyTimerRef.current = setTimeout(() => setCopied(false), 1_500);
      })
      .catch(() => undefined);
  };

  return (
    <div className="flex flex-col gap-2">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div className="flex items-center gap-1">
          <Button
            type="button"
            variant="ghost"
            size="sm"
            aria-label="Zoom out diagram"
            onClick={() => setZoom((z) => Math.max(0.5, Number((z - 0.15).toFixed(2))))}
          >
            <Minus aria-hidden="true" className="size-3.5" />
          </Button>
          <span className="min-w-12 text-center font-mono text-xs text-muted-foreground tabular-nums">
            {Math.round(zoom * 100)}%
          </span>
          <Button
            type="button"
            variant="ghost"
            size="sm"
            aria-label="Zoom in diagram"
            onClick={() => setZoom((z) => Math.min(2.2, Number((z + 0.15).toFixed(2))))}
          >
            <Plus aria-hidden="true" className="size-3.5" />
          </Button>
          <Button
            type="button"
            variant="ghost"
            size="sm"
            aria-label="Reset diagram zoom"
            onClick={() => setZoom(1)}
          >
            <RotateCcw aria-hidden="true" className="size-3.5" />
          </Button>
        </div>
        <Button type="button" variant="ghost" size="sm" onClick={handleCopy}>
          {copied ? (
            <>
              <Check aria-hidden="true" className="size-3.5" />
              Copied
            </>
          ) : (
            <>
              <Copy aria-hidden="true" className="size-3.5" />
              Copy Mermaid
            </>
          )}
        </Button>
      </div>

      {error !== null ? (
        <div className="rounded-lg bg-destructive/10 p-3 font-mono text-xs text-destructive">
          Failed to render Mermaid diagram: {error}
        </div>
      ) : (
        <div ref={containerRef} className="max-h-[34rem] overflow-auto rounded-lg bg-muted/40 p-4">
          <div
            style={{ transform: `scale(${zoom})`, transformOrigin: "top left" }}
            className="inline-block min-w-full [&_g.node]:cursor-pointer"
            // Mermaid `securityLevel: "strict"` produces sanitized SVG for our deterministic flowchart.
            dangerouslySetInnerHTML={{ __html: svg }}
          />
        </div>
      )}
    </div>
  );
};
