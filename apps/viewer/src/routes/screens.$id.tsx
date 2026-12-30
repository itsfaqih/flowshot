import { createFileRoute, Link, useNavigate } from "@tanstack/react-router";
import type { CodeGraphBundle } from "flowshot/codeflow";
import { buildFlows, findFlowPlace, type FlowNode } from "flowshot/flow";
import { shotUrl, type Manifest, type Screen } from "flowshot/manifest";
import {
  ArrowLeft,
  ChevronLeft,
  ChevronRight,
  ExternalLink,
  FileQuestion,
  Maximize2,
} from "lucide-react";
import { useEffect, useId, useMemo, useState } from "react";
import { DetailSkeleton, ManifestUnavailable, PageShell } from "@/components/load-states";
import { ScreenCodePanel } from "@/components/screen-code-panel";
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
import { loadCodeGraph } from "@/lib/code-graph";
import { pluralize, screenTitle, triggerLabel } from "@/lib/format";
import { loadManifest, searchFlows, type ViewerSearch } from "@/lib/manifest";

const collapsedExamples = 5;

const isTyping = (target: EventTarget | null): boolean =>
  target instanceof HTMLElement &&
  (target.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(target.tagName));

const useScreenKeys = (previous: Screen | undefined, next: Screen | undefined) => {
  const navigate = useNavigate({ from: "/screens/$id" });

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      if (
        event.defaultPrevented ||
        event.altKey ||
        event.ctrlKey ||
        event.metaKey ||
        isTyping(event.target)
      )
        return;

      const target =
        event.key === "ArrowLeft" ? previous : event.key === "ArrowRight" ? next : undefined;

      if (event.key === "Escape") {
        event.preventDefault();
        void navigate({ to: "/", search: (search) => search });
      } else if (target !== undefined) {
        event.preventDefault();
        void navigate({
          to: "/screens/$id",
          params: { id: target.id },
          search: (search) => search,
        });
      }
    };

    window.addEventListener("keydown", onKeyDown);

    return () => window.removeEventListener("keydown", onKeyDown);
  }, [navigate, previous, next]);
};

const PreviousLink = ({
  screen,
  search,
}: {
  readonly screen: Screen | undefined;
  readonly search: ViewerSearch;
}) => {
  const content = (
    <>
      <ChevronLeft data-icon="inline-start" aria-hidden="true" />
      Previous
    </>
  );

  if (screen === undefined) {
    return (
      <Button variant="outline" disabled>
        {content}
      </Button>
    );
  }

  return (
    <Link
      to="/screens/$id"
      params={{ id: screen.id }}
      search={search}
      aria-keyshortcuts="ArrowLeft"
      title={screenTitle(screen)}
      className={buttonVariants({ variant: "outline" })}
    >
      {content}
    </Link>
  );
};

const Branch = ({
  screen,
  first,
  search,
}: {
  readonly screen: Screen;
  readonly first: boolean;
  readonly search: ViewerSearch;
}) => {
  const detailsId = useId();
  const trigger = screen.reachedFrom?.trigger;
  const name = trigger?.name ?? screenTitle(screen);

  return (
    <li className="min-w-0">
      <Link
        to="/screens/$id"
        params={{ id: screen.id }}
        search={search}
        aria-label={name}
        aria-describedby={detailsId}
        aria-keyshortcuts={first ? "ArrowRight" : undefined}
        title={name}
        className="flex min-w-0 items-center gap-3 rounded-xl border px-3 py-2 outline-none hover:bg-muted focus-visible:ring-3 focus-visible:ring-ring/50"
      >
        <span className="flex min-w-0 flex-1 flex-col gap-0.5">
          <span className="line-clamp-2 text-sm font-medium break-words">{name}</span>
          <span
            id={detailsId}
            className="flex min-w-0 items-center gap-1.5 text-xs text-muted-foreground"
          >
            <span className="truncate">
              {trigger?.role ?? screen.kind} ·{" "}
              <span className="font-mono">{screen.urlPattern}</span>
            </span>
            {screen.kind === "state" ? (
              <>
                {" "}
                <Badge variant="outline">State</Badge>
              </>
            ) : null}
          </span>
        </span>
        <ChevronRight aria-hidden="true" className="size-4 shrink-0 text-muted-foreground" />
      </Link>
    </li>
  );
};

const Branches = ({
  screen,
  branches,
  hidden,
  search,
}: {
  readonly screen: Screen;
  readonly branches: readonly FlowNode[];
  readonly hidden: number;
  readonly search: ViewerSearch;
}) => {
  const titleId = useId();

  return (
    <nav aria-labelledby={titleId} className="flex flex-col gap-3">
      <h2 id={titleId} className="text-sm font-medium">
        Next{" "}
        <span className="font-normal text-muted-foreground">
          ({branches.length.toLocaleString()})
        </span>
      </h2>
      {branches.length > 0 ? (
        <ul className="grid gap-2 sm:grid-cols-2">
          {branches.map((branch, index) => (
            <Branch
              key={branch.screen.id}
              screen={branch.screen}
              first={index === 0}
              search={search}
            />
          ))}
        </ul>
      ) : hidden === 0 ? (
        <p className="text-sm text-muted-foreground">
          End of this flow. The crawl reached no other screen from here.
        </p>
      ) : null}
      {hidden > 0 ? (
        <p className="text-sm text-muted-foreground">
          {pluralize(hidden, "more screen")} hidden by the filter.{" "}
          <Link
            to="/screens/$id"
            params={{ id: screen.id }}
            search={{}}
            className="rounded-sm font-medium text-foreground underline underline-offset-4 outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
          >
            Show all
          </Link>
        </p>
      ) : null}
    </nav>
  );
};

const Examples = ({ screen }: { readonly screen: Screen }) => {
  const [expanded, setExpanded] = useState(false);
  const shown = expanded ? screen.examples : screen.examples.slice(0, collapsedExamples);
  const hidden = screen.examples.length - shown.length;

  return (
    <section aria-labelledby="examples-title" className="flex flex-col gap-3">
      <h2 id="examples-title" className="text-sm font-medium">
        Example URLs{" "}
        <span className="font-normal text-muted-foreground">
          ({screen.examples.length.toLocaleString()})
        </span>
      </h2>
      <ul className="flex flex-col divide-y rounded-xl border">
        {shown.map((example) => (
          <li key={example.url} className="flex min-w-0 items-center gap-3 px-3 py-2">
            <a
              href={example.url}
              target="_blank"
              rel="noreferrer"
              className="group/url min-w-0 flex-1 rounded-sm font-mono text-xs break-all underline-offset-4 outline-none hover:underline focus-visible:ring-3 focus-visible:ring-ring/50"
            >
              {example.url}
              <ExternalLink
                aria-hidden="true"
                className="ml-1.5 inline size-3 text-muted-foreground group-hover/url:text-foreground"
              />
            </a>
            <Badge
              variant={example.visited ? "secondary" : "outline"}
              title={
                example.visited
                  ? "Flowshot loaded this URL"
                  : "Matched this screen's URL pattern without loading"
              }
            >
              {example.visited ? "loaded" : "matched"}
            </Badge>
          </li>
        ))}
      </ul>
      {hidden > 0 || expanded ? (
        <Button
          variant="ghost"
          size="sm"
          className="w-fit"
          aria-expanded={expanded}
          onClick={() => setExpanded(!expanded)}
        >
          {expanded ? "Show fewer" : `Show all ${pluralize(screen.examples.length, "URL")}`}
        </Button>
      ) : null}
    </section>
  );
};

const Facts = ({ screen, manifest }: { readonly screen: Screen; readonly manifest: Manifest }) => {
  const { reachedFrom } = screen;

  const source =
    reachedFrom === null
      ? undefined
      : manifest.screens.find((candidate) => candidate.id === reachedFrom.screenId);

  return (
    <dl className="grid grid-cols-[auto_minmax(0,1fr)] gap-x-6 gap-y-2 text-sm">
      <dt className="text-muted-foreground">Kind</dt>
      <dd>{screen.kind === "page" ? "Page" : "State"}</dd>
      <dt className="text-muted-foreground">URL pattern</dt>
      <dd className="font-mono text-xs leading-5 break-all">{screen.urlPattern}</dd>
      {reachedFrom === null ? null : (
        <>
          <dt className="text-muted-foreground">Reached from</dt>
          <dd>
            {source === undefined ? (
              <span className="font-mono text-xs">{reachedFrom.screenId}</span>
            ) : (
              <Link
                to="/screens/$id"
                params={{ id: source.id }}
                search={(search) => search}
                className="rounded-sm font-medium underline underline-offset-4 outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
              >
                {screenTitle(source)}
              </Link>
            )}
          </dd>
          <dt className="text-muted-foreground">Via</dt>
          <dd>{triggerLabel(reachedFrom.trigger)}</dd>
        </>
      )}
    </dl>
  );
};

const ScreenDetail = ({
  manifest,
  screen,
  codeGraph,
}: {
  readonly manifest: Manifest;
  readonly screen: Screen;
  readonly codeGraph: CodeGraphBundle | null;
}) => {
  const search = Route.useSearch();

  const flows = useMemo(() => buildFlows(manifest.screens), [manifest.screens]);
  const place = findFlowPlace(flows, screen.id);
  const filtered = findFlowPlace(searchFlows(flows, search), screen.id);
  const previous = place?.parent?.screen;
  const children = place?.node.children ?? [];
  // A screen opened by URL outside the search's matches shows its whole flow.
  const branches = filtered?.node.children ?? children;
  const hidden = children.length - branches.length;
  const src = shotUrl(screen);
  useScreenKeys(previous, branches[0]?.screen);

  return (
    <PageShell>
      <div className="flex flex-col gap-6">
        <nav aria-label="Screens" className="flex flex-wrap items-center justify-between gap-3">
          <Link
            to="/"
            search={search}
            aria-keyshortcuts="Escape"
            className={buttonVariants({ variant: "ghost", className: "-ml-2.5" })}
          >
            <ArrowLeft data-icon="inline-start" aria-hidden="true" />
            All screens
          </Link>
          <PreviousLink screen={previous} search={search} />
        </nav>

        <header className="flex flex-col gap-4">
          <div className="flex min-w-0 flex-col gap-2">
            <h1 className="text-2xl font-semibold tracking-tight break-words sm:text-3xl">
              {screenTitle(screen)}
            </h1>
          </div>
          <Facts screen={screen} manifest={manifest} />
        </header>

        <Branches screen={screen} branches={branches} hidden={hidden} search={search} />

        <figure className="flex flex-col gap-2">
          <div className="overflow-auto rounded-xl border bg-muted">
            <img
              src={src}
              alt={screenTitle(screen)}
              className="block h-auto w-full"
              width={manifest.viewport.width}
            />
          </div>
          <figcaption className="flex flex-wrap items-center justify-between gap-2 text-xs text-muted-foreground">
            <span>Full-page screenshot at {manifest.viewport.width}px wide</span>
            <a
              href={src}
              target="_blank"
              rel="noreferrer"
              className="inline-flex items-center gap-1 rounded-sm underline-offset-4 outline-none hover:text-foreground hover:underline focus-visible:ring-3 focus-visible:ring-ring/50"
            >
              <Maximize2 aria-hidden="true" className="size-3" />
              Open full size
            </a>
          </figcaption>
        </figure>

        <Examples key={screen.id} screen={screen} />

        {codeGraph !== null
          ? (() => {
              const screenLink = codeGraph.linkReport.links.find(
                (item) => item.stateId === screen.id,
              );

              return screenLink === undefined ? null : (
                <ScreenCodePanel key={screen.id} bundle={codeGraph} link={screenLink} />
              );
            })()
          : null}
      </div>
    </PageShell>
  );
};

const UnknownScreen = ({ id }: { readonly id: string }) => (
  <PageShell>
    <Empty className="border py-16">
      <EmptyHeader>
        <EmptyMedia variant="icon">
          <FileQuestion />
        </EmptyMedia>
        <EmptyTitle>
          <h1>Screen not found</h1>
        </EmptyTitle>
        <EmptyDescription>
          This crawl has no screen with the id <code className="font-mono">{id}</code>.
        </EmptyDescription>
      </EmptyHeader>
      <EmptyContent>
        <Link to="/" className={buttonVariants({ variant: "outline" })}>
          <ArrowLeft data-icon="inline-start" aria-hidden="true" />
          Back to all screens
        </Link>
      </EmptyContent>
    </Empty>
  </PageShell>
);

const ScreenPage = () => {
  const { manifestLoad, codeGraphLoad } = Route.useLoaderData();
  const { id } = Route.useParams();

  if (manifestLoad.kind !== "ok") return <ManifestUnavailable load={manifestLoad} />;
  const screen = manifestLoad.manifest.screens.find((candidate) => candidate.id === id);
  const codeGraph = codeGraphLoad.kind === "ok" ? codeGraphLoad.bundle : null;

  return screen === undefined ? (
    <UnknownScreen id={id} />
  ) : (
    <ScreenDetail manifest={manifestLoad.manifest} screen={screen} codeGraph={codeGraph} />
  );
};

export const Route = createFileRoute("/screens/$id")({
  loader: async () => {
    const [manifestLoad, codeGraphLoad] = await Promise.all([loadManifest(), loadCodeGraph()]);

    return { manifestLoad, codeGraphLoad };
  },
  pendingComponent: DetailSkeleton,
  component: ScreenPage,
});
