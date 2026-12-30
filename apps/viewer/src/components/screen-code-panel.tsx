import { Link } from "@tanstack/react-router";
import { Code2, ExternalLink } from "lucide-react";
import { useEffect, useMemo, useState } from "react";
import { MermaidDiagram } from "@/components/mermaid-diagram";
import { Badge } from "@/components/ui/badge";
import { buttonVariants } from "@/components/ui/button";
import { ToggleGroup, ToggleGroupItem } from "@/components/ui/toggle-group";
import {
  fetchCodeZoom,
  getAvailableModes,
  type BrowserScreenCodeLink,
  type CodeGraphBundle,
  type DiagramMode,
  type EmittedMermaid,
  type ZoomLevel,
  type ZoomViewNode,
} from "@/lib/code-graph";

const levelOptions: readonly { readonly value: "0" | "1" | "2"; readonly label: string }[] = [
  { value: "0", label: "L0" },
  { value: "1", label: "L1" },
  { value: "2", label: "L2" },
];

const parseLevel = (raw: string): ZoomLevel => {
  if (raw === "1") return 1;

  if (raw === "2") return 2;

  return 0;
};

const parseMode = (raw: string): DiagramMode => {
  if (raw === "components") return "components";

  if (raw === "data") return "data";

  return "code";
};

export const ScreenCodePanel = ({
  bundle,
  link,
}: {
  readonly bundle: CodeGraphBundle;
  readonly link: BrowserScreenCodeLink;
}) => {
  const availableModes = useMemo(() => getAvailableModes(bundle.ir), [bundle.ir]);
  const defaultMode: DiagramMode = link.entryComponents.length > 0 ? "components" : "code";

  const [mode, setMode] = useState<DiagramMode>(
    availableModes.includes(defaultMode) ? defaultMode : (availableModes[0] ?? "code"),
  );

  const [level, setLevel] = useState<ZoomLevel>(
    link.entryComponents.length > 0 || link.entryModules.length > 0 ? 1 : 0,
  );

  const [focusId, setFocusId] = useState<string | null>(
    mode === "components"
      ? (link.entryComponents[0] ?? null)
      : (link.entryModules[0] ?? link.handlerSymbols[0] ?? null),
  );

  const effectiveFocus =
    focusId ??
    (mode === "components"
      ? (link.entryComponents[0] ?? null)
      : (link.entryModules[0] ?? link.handlerSymbols[0] ?? null));

  const [emitted, setEmitted] = useState<EmittedMermaid>({
    code: 'flowchart LR\n  loading["Loading Lean 4 code zoom…"]',
    view: { level: 0, focusId: null, title: "", subtitle: "", digest: "" },
    nodeByMermaidId: {},
  });

  useEffect(() => {
    let active = true;

    void fetchCodeZoom(mode, level, effectiveFocus)
      .then((res) => {
        if (active) setEmitted(res);
      })
      .catch(() => undefined);

    return () => {
      active = false;
    };
  }, [mode, level, effectiveFocus]);

  const handleSelectNode = (node: ZoomViewNode) => {
    if (node.drillTarget === null || node.drillTarget === undefined) return;
    setLevel(node.drillTarget.level);
    setFocusId(node.drillTarget.focusId);
  };

  return (
    <section aria-label="Linked code" className="flex flex-col gap-5 border-t pt-6">
      <div className="flex flex-wrap items-center justify-between gap-3">
        <div className="flex items-center gap-2">
          <Code2 aria-hidden="true" className="size-4 text-muted-foreground" />
          <h2 className="text-base font-semibold tracking-tight">Linked code</h2>
          <Badge variant="secondary" className="font-mono text-[11px]">
            Lean 4 verified
          </Badge>
        </div>
        <Link to="/code" className={buttonVariants({ variant: "ghost", size: "sm" })}>
          Open Code Explorer
          <ExternalLink aria-hidden="true" className="size-3.5" />
        </Link>
      </div>

      <dl className="grid grid-cols-[auto_minmax(0,1fr)] gap-x-6 gap-y-2 text-sm">
        <dt className="text-muted-foreground">Entry modules</dt>
        <dd className="flex flex-wrap gap-1.5">
          {link.entryModules.length === 0 ? (
            <span className="text-muted-foreground">None matched</span>
          ) : (
            link.entryModules.map((mod) => (
              <span key={mod} className="rounded bg-muted px-2 py-0.5 font-mono text-xs">
                {mod.replace(/^mod:/, "")}
              </span>
            ))
          )}
        </dd>
        <dt className="text-muted-foreground">Components</dt>
        <dd className="flex flex-wrap gap-1.5">
          {link.reachableComponents.length === 0 ? (
            <span className="text-muted-foreground">None</span>
          ) : (
            link.reachableComponents.slice(0, 12).map((cmp) => (
              <span key={cmp} className="rounded bg-muted px-2 py-0.5 font-mono text-xs">
                {cmp.split("#").at(-1) ?? cmp}
              </span>
            ))
          )}
          {link.reachableComponents.length > 12 ? (
            <span className="text-xs text-muted-foreground">
              +{link.reachableComponents.length - 12} more
            </span>
          ) : null}
        </dd>
        <dt className="text-muted-foreground">Handlers</dt>
        <dd className="flex flex-wrap gap-1.5">
          {link.handlerSymbols.length === 0 ? (
            <span className="text-muted-foreground">None</span>
          ) : (
            link.handlerSymbols.slice(0, 8).map((sym) => (
              <span key={sym} className="rounded bg-muted px-2 py-0.5 font-mono text-xs">
                {sym.split("#").at(-1) ?? sym}
              </span>
            ))
          )}
        </dd>
      </dl>

      <div className="flex flex-wrap items-center gap-3">
        <ToggleGroup
          aria-label="Diagram mode"
          variant="outline"
          spacing={0}
          value={[mode]}
          onValueChange={(values) => {
            const picked = values[0];

            if (picked === undefined) return;
            const nextMode = parseMode(picked);
            setMode(nextMode);
            setFocusId(
              nextMode === "data"
                ? null
                : nextMode === "components"
                  ? (link.entryComponents[0] ?? null)
                  : (link.entryModules[0] ?? null),
            );
          }}
        >
          {availableModes.map((m) => (
            <ToggleGroupItem key={m} value={m} className="h-8 px-3 text-xs capitalize">
              {m}
            </ToggleGroupItem>
          ))}
        </ToggleGroup>

        <ToggleGroup
          aria-label="Zoom level"
          variant="outline"
          spacing={0}
          value={[String(level)]}
          onValueChange={(values) => {
            const picked = values[0];

            if (picked === undefined) return;
            setLevel(parseLevel(picked));
          }}
        >
          {levelOptions.map((opt) => (
            <ToggleGroupItem key={opt.value} value={opt.value} className="h-8 px-3 text-xs">
              {opt.label}
            </ToggleGroupItem>
          ))}
        </ToggleGroup>

        <span className="text-xs text-muted-foreground">{emitted.view.subtitle}</span>
      </div>

      <MermaidDiagram
        code={emitted.code}
        nodeByMermaidId={emitted.nodeByMermaidId}
        onSelectNode={handleSelectNode}
      />
    </section>
  );
};
