import { createFileRoute, Link } from "@tanstack/react-router";
import { ArrowLeft, ChevronRight, Code2, Search } from "lucide-react";
import { useEffect, useId, useMemo, useRef, useState } from "react";
import { DetailSkeleton, PageShell } from "@/components/load-states";
import { MermaidDiagram } from "@/components/mermaid-diagram";
import { Badge } from "@/components/ui/badge";
import { Button, buttonVariants } from "@/components/ui/button";
import {
  Empty,
  EmptyContent,
  EmptyDescription,
  EmptyHeader,
  EmptyMedia,
  EmptyTitle,
} from "@/components/ui/empty";
import { Input } from "@/components/ui/input";
import { ToggleGroup, ToggleGroupItem } from "@/components/ui/toggle-group";
import {
  detectDefaultMode,
  fetchCodeZoom,
  getAvailableModes,
  getZoomLevelsForMode,
  loadCodeGraph,
  type CodeGraphBundle,
  type DiagramMode,
  type EmittedMermaid,
  type ZoomLevel,
  type ZoomViewNode,
} from "@/lib/code-graph";

type FocusOption = {
  readonly id: string;
  readonly label: string;
  readonly group: string;
};

const parseMode = (raw: string): DiagramMode => {
  if (raw === "components") return "components";

  if (raw === "data") return "data";

  return "code";
};

const parseLevel = (raw: string): ZoomLevel => {
  if (raw === "1") return 1;

  if (raw === "2") return 2;

  return 0;
};

const FocusCombobox = ({
  options,
  value,
  onChange,
}: {
  readonly options: readonly FocusOption[];
  readonly value: string | null;
  readonly onChange: (next: string | null) => void;
}) => {
  const panelId = useId();
  const [open, setOpen] = useState(false);
  const [query, setQuery] = useState("");
  const [activeIndex, setActiveIndex] = useState(0);
  const wrapperRef = useRef<HTMLDivElement>(null);
  const inputRef = useRef<HTMLInputElement>(null);

  useEffect(() => {
    if (!open) return;
    inputRef.current?.focus();

    const onPointerDown = (event: MouseEvent) => {
      if (event.target instanceof Node && !wrapperRef.current?.contains(event.target)) {
        setOpen(false);
      }
    };

    const onKeyDown = (event: KeyboardEvent) => {
      if (event.key === "Escape") {
        event.preventDefault();
        setOpen(false);
      }
    };

    document.addEventListener("mousedown", onPointerDown);
    document.addEventListener("keydown", onKeyDown);

    return () => {
      document.removeEventListener("mousedown", onPointerDown);
      document.removeEventListener("keydown", onKeyDown);
    };
  }, [open]);

  const filtered = useMemo(() => {
    const needle = query.trim().toLowerCase();

    if (needle === "") return options.slice(0, 60);

    return options
      .filter(
        (opt) =>
          opt.label.toLowerCase().includes(needle) || opt.group.toLowerCase().includes(needle),
      )
      .slice(0, 60);
  }, [options, query]);

  const selectableItems = useMemo<readonly (FocusOption | null)[]>(
    () => [null, ...filtered],
    [filtered],
  );

  const clampedIndex = Math.min(activeIndex, Math.max(0, selectableItems.length - 1));

  const currentLabel =
    value === null
      ? "All (root)"
      : (options.find((opt) => opt.id === value)?.label ??
        value.replace(/^(?:mod|sym|cmp|doc|data):/, ""));

  const handleInputKeyDown = (event: React.KeyboardEvent<HTMLInputElement>) => {
    if (event.key === "ArrowDown") {
      event.preventDefault();
      setActiveIndex((prev) => Math.min(prev + 1, selectableItems.length - 1));
    } else if (event.key === "ArrowUp") {
      event.preventDefault();
      setActiveIndex((prev) => Math.max(prev - 1, 0));
    } else if (event.key === "Enter") {
      event.preventDefault();
      const chosen = selectableItems[clampedIndex];
      onChange(chosen === undefined ? null : chosen === null ? null : chosen.id);
      setOpen(false);
    } else if (event.key === "Escape") {
      event.preventDefault();
      setOpen(false);
    }
  };

  return (
    <div ref={wrapperRef} className="relative w-full sm:max-w-sm">
      <Button
        type="button"
        variant="outline"
        className="h-9 w-full justify-between font-normal"
        aria-expanded={open}
        aria-haspopup="dialog"
        aria-controls={open ? panelId : undefined}
        onClick={() => setOpen((prev) => !prev)}
      >
        <span className="truncate font-mono text-xs">{currentLabel}</span>
        <Search aria-hidden="true" className="size-3.5 shrink-0 text-muted-foreground" />
      </Button>
      {open ? (
        <div
          id={panelId}
          className="absolute z-30 mt-1 flex w-full flex-col gap-1 rounded-lg border bg-popover p-2 shadow-md"
        >
          <Input
            ref={inputRef}
            type="search"
            aria-label="Filter focus targets"
            placeholder="Search modules, symbols, components…"
            className="h-8 text-xs"
            value={query}
            onChange={(event) => {
              setQuery(event.currentTarget.value);
              setActiveIndex(0);
            }}
            onKeyDown={handleInputKeyDown}
          />
          <ul aria-label="Focus targets" className="max-h-60 overflow-auto py-1">
            {selectableItems.map((item, idx) => {
              const isSelected = item === null ? value === null : value === item.id;
              const isActive = idx === clampedIndex;

              return (
                <li key={item === null ? "__all__" : item.id}>
                  <button
                    type="button"
                    aria-pressed={isSelected}
                    className={`flex w-full items-center justify-between gap-2 rounded px-2 py-1.5 text-left text-xs hover:bg-muted aria-pressed:font-medium ${isActive ? "bg-muted" : ""}`}
                    onClick={() => {
                      onChange(item === null ? null : item.id);
                      setOpen(false);
                    }}
                  >
                    <span className="truncate font-mono">
                      {item === null ? "All (root)" : item.label}
                    </span>
                    {item === null ? null : (
                      <span className="shrink-0 text-[10px] text-muted-foreground">
                        {item.group}
                      </span>
                    )}
                  </button>
                </li>
              );
            })}
          </ul>
        </div>
      ) : null}
    </div>
  );
};

const CodeExplorer = ({ bundle }: { readonly bundle: CodeGraphBundle }) => {
  const availableModes = useMemo(() => getAvailableModes(bundle.ir), [bundle.ir]);
  const [mode, setMode] = useState<DiagramMode>(() => detectDefaultMode(bundle.ir));
  const [level, setLevel] = useState<ZoomLevel>(0);
  const [focusId, setFocusId] = useState<string | null>(null);

  const levelInfos = useMemo(() => getZoomLevelsForMode(mode), [mode]);

  const focusOptions = useMemo<FocusOption[]>(() => {
    if (mode === "components") {
      return bundle.ir.components.map((c) => ({
        id: c.id,
        label: `<${c.name} />`,
        group: c.framework,
      }));
    }

    if (mode === "data") {
      return bundle.ir.dataTrees.map((d) => ({
        id: d.id,
        label: d.path,
        group: d.format.toUpperCase(),
      }));
    }

    return [
      ...bundle.ir.modules.map((m) => ({ id: m.id, label: m.path, group: "module" })),
      ...bundle.ir.symbols
        .filter((s) => s.hasControlFlow)
        .map((s) => ({ id: s.id, label: s.qualifiedName, group: s.kind })),
    ];
  }, [bundle.ir, mode]);

  const [emitted, setEmitted] = useState<EmittedMermaid>({
    code: 'flowchart LR\n  loading["Loading Lean 4 code zoom…"]',
    view: { level: 0, focusId: null, title: "", subtitle: "", digest: "" },
    nodeByMermaidId: {},
  });

  useEffect(() => {
    let active = true;

    void fetchCodeZoom(mode, level, focusId)
      .then((res) => {
        if (active) setEmitted(res);
      })
      .catch(() => undefined);

    return () => {
      active = false;
    };
  }, [mode, level, focusId]);

  const matchingLinks = useMemo(() => {
    if (focusId === null) return bundle.linkReport.links;

    return bundle.linkReport.links.filter(
      (lnk) =>
        lnk.entryModules.includes(focusId) ||
        lnk.reachableModules.includes(focusId) ||
        lnk.entryComponents.includes(focusId) ||
        lnk.reachableComponents.includes(focusId) ||
        lnk.handlerSymbols.includes(focusId) ||
        lnk.reachableSymbols.includes(focusId),
    );
  }, [bundle.linkReport.links, focusId]);

  const handleSelectNode = (node: ZoomViewNode) => {
    if (node.drillTarget === null || node.drillTarget === undefined) return;
    setLevel(node.drillTarget.level);
    setFocusId(node.drillTarget.focusId);
  };

  return (
    <PageShell>
      <div className="flex flex-col gap-6">
        <div className="flex flex-wrap items-center justify-between gap-3">
          <Link to="/" className={buttonVariants({ variant: "ghost", className: "-ml-2.5" })}>
            <ArrowLeft data-icon="inline-start" aria-hidden="true" />
            All screens
          </Link>
          <div className="flex items-center gap-2 text-xs text-muted-foreground">
            <Badge variant="secondary" className="font-mono text-[11px]">
              {bundle.engineVersion}
            </Badge>
            <span className="font-mono">digest {bundle.linkReport.digest}</span>
          </div>
        </div>

        <header className="flex flex-col gap-2">
          <h1 className="text-2xl font-semibold tracking-tight sm:text-3xl">
            {bundle.ir.projectName} · Code &amp; Screen Graph
          </h1>
          <p className="text-sm text-muted-foreground">
            {bundle.ir.stats.moduleCount} modules · {bundle.ir.stats.symbolCount} symbols ·{" "}
            {bundle.ir.stats.componentCount} components · {bundle.linkReport.mappedStateIds.length}/
            {bundle.linkReport.links.length} screens linked ·{" "}
            {bundle.linkReport.orphanComponentIds.length} orphan components
          </p>
        </header>

        <div className="flex flex-wrap items-center gap-3">
          <ToggleGroup
            aria-label="Diagram mode"
            variant="outline"
            spacing={0}
            value={[mode]}
            onValueChange={(values) => {
              const picked = values[0];

              if (picked === undefined) return;
              setMode(parseMode(picked));
              setFocusId(null);
            }}
          >
            {availableModes.map((m) => (
              <ToggleGroupItem key={m} value={m} className="h-9 px-3 text-xs capitalize">
                {m}
              </ToggleGroupItem>
            ))}
          </ToggleGroup>

          <ToggleGroup
            aria-label="Semantic zoom level"
            variant="outline"
            spacing={0}
            value={[String(level)]}
            onValueChange={(values) => {
              const picked = values[0];

              if (picked === undefined) return;
              setLevel(parseLevel(picked));
            }}
          >
            {levelInfos.map((info) => (
              <ToggleGroupItem
                key={info.level}
                value={String(info.level)}
                className="h-9 px-3 text-xs"
              >
                {info.shortName}
              </ToggleGroupItem>
            ))}
          </ToggleGroup>

          <FocusCombobox
            key={mode}
            options={focusOptions}
            value={focusId}
            onChange={(next) => {
              setFocusId(next);

              if (next !== null && level === 0) setLevel(1);
            }}
          />
        </div>

        <MermaidDiagram
          code={emitted.code}
          nodeByMermaidId={emitted.nodeByMermaidId}
          onSelectNode={handleSelectNode}
        />

        <section aria-label="Connected screens" className="flex flex-col gap-3 border-t pt-6">
          <h2 className="text-base font-semibold tracking-tight">
            Connected screens &amp; states ({matchingLinks.length})
          </h2>
          {matchingLinks.length === 0 ? (
            <p className="text-sm text-muted-foreground">
              No crawled screens reference this focus node.
            </p>
          ) : (
            <ul className="divide-y">
              {matchingLinks.map((lnk) => (
                <li key={lnk.stateId}>
                  <Link
                    to="/screens/$id"
                    params={{ id: lnk.stateId }}
                    className="flex items-center justify-between gap-3 py-2.5 text-sm hover:bg-muted/40"
                  >
                    <span className="flex min-w-0 flex-col gap-0.5">
                      <span className="truncate font-medium">{lnk.title}</span>
                      <span className="truncate font-mono text-xs text-muted-foreground">
                        {lnk.location} · {lnk.entryModules.length} entry modules ·{" "}
                        {lnk.reachableComponents.length} components
                      </span>
                    </span>
                    <ChevronRight
                      aria-hidden="true"
                      className="size-4 shrink-0 text-muted-foreground"
                    />
                  </Link>
                </li>
              ))}
            </ul>
          )}
        </section>

        {bundle.linkReport.orphanComponentIds.length > 0 ? (
          <section aria-label="Orphan components" className="flex flex-col gap-2 border-t pt-6">
            <h2 className="text-base font-semibold tracking-tight">
              Orphan components ({bundle.linkReport.orphanComponentIds.length})
            </h2>
            <p className="text-xs text-muted-foreground">
              Components in source code not reached by any discovered UI screen or state.
            </p>
            <div className="flex flex-wrap gap-1.5">
              {bundle.linkReport.orphanComponentIds.map((cid) => (
                <span key={cid} className="rounded bg-muted px-2 py-0.5 font-mono text-xs">
                  {cid.replace(/^cmp:/, "")}
                </span>
              ))}
            </div>
          </section>
        ) : null}
      </div>
    </PageShell>
  );
};

const CodeUnavailable = ({ message }: { readonly message: string }) => (
  <PageShell>
    <Empty className="border py-16">
      <EmptyHeader>
        <EmptyMedia variant="icon">
          <Code2 />
        </EmptyMedia>
        <EmptyTitle>
          <h1>No code graph linked</h1>
        </EmptyTitle>
        <EmptyDescription>
          Run <code className="font-mono">flowshot explore &lt;url&gt; --source &lt;dir&gt;</code>{" "}
          or <code className="font-mono">flowshot link --source &lt;dir&gt;</code> to link source
          code with screens.
        </EmptyDescription>
      </EmptyHeader>
      <EmptyContent>
        <p className="text-xs text-muted-foreground">{message}</p>
        <Link to="/" className={buttonVariants({ variant: "outline" })}>
          Back to all screens
        </Link>
      </EmptyContent>
    </Empty>
  </PageShell>
);

const CodePage = () => {
  const load = Route.useLoaderData();

  return load.kind === "ok" ? (
    <CodeExplorer bundle={load.bundle} />
  ) : (
    <CodeUnavailable message={load.message} />
  );
};

export const Route = createFileRoute("/code")({
  loader: loadCodeGraph,
  pendingComponent: DetailSkeleton,
  component: CodePage,
});
