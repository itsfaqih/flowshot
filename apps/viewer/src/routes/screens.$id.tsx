import { createFileRoute, Link, useNavigate } from "@tanstack/react-router";
import type { Manifest, Screen } from "flowshot/manifest";
import {
  ArrowLeft,
  ChevronLeft,
  ChevronRight,
  ExternalLink,
  FileQuestion,
  Maximize2,
} from "lucide-react";
import { useEffect, useState } from "react";
import { CrawlMissing, DetailSkeleton, LoadFailed, PageShell } from "@/components/load-states";
import { screenTitle, triggerLabel } from "@/components/screen-card";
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
import { pluralize } from "@/lib/format";
import { filterScreens, loadManifest, shotUrl, type ViewerSearch } from "@/lib/manifest";
import { cn } from "@/lib/utils";

const collapsedExamples = 5;

const isTyping = (target: EventTarget | null): boolean =>
  target instanceof HTMLElement &&
  (target.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(target.tagName));

/** Escape returns to the gallery; the arrow keys step through the screens the gallery was showing. */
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

const StepLink = ({
  screen,
  direction,
  search,
}: {
  readonly screen: Screen | undefined;
  readonly direction: "previous" | "next";
  readonly search: ViewerSearch;
}) => {
  const content =
    direction === "previous" ? (
      <>
        <ChevronLeft data-icon="inline-start" aria-hidden="true" />
        Previous
      </>
    ) : (
      <>
        Next
        <ChevronRight data-icon="inline-end" aria-hidden="true" />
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
      aria-keyshortcuts={direction === "previous" ? "ArrowLeft" : "ArrowRight"}
      title={screenTitle(screen)}
      className={cn(buttonVariants({ variant: "outline" }))}
    >
      {content}
    </Link>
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
  const parent =
    screen.kind === "state"
      ? manifest.screens.find((candidate) => candidate.id === screen.parentId)
      : undefined;

  return (
    <dl className="grid grid-cols-[auto_minmax(0,1fr)] gap-x-6 gap-y-2 text-sm">
      <dt className="text-muted-foreground">Kind</dt>
      <dd>{screen.kind === "page" ? "Page" : "State"}</dd>
      <dt className="text-muted-foreground">URL pattern</dt>
      <dd className="font-mono text-xs leading-5 break-all">{screen.urlPattern}</dd>
      {screen.kind === "state" ? (
        <>
          <dt className="text-muted-foreground">Parent screen</dt>
          <dd>
            {parent === undefined ? (
              <span className="font-mono text-xs">{screen.parentId}</span>
            ) : (
              <Link
                to="/screens/$id"
                params={{ id: parent.id }}
                search={(search) => search}
                className="rounded-sm font-medium underline underline-offset-4 outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
              >
                {screenTitle(parent)}
              </Link>
            )}
          </dd>
          <dt className="text-muted-foreground">Trigger</dt>
          <dd>{triggerLabel(screen)}</dd>
        </>
      ) : null}
    </dl>
  );
};

const ScreenDetail = ({
  manifest,
  screen,
}: {
  readonly manifest: Manifest;
  readonly screen: Screen;
}) => {
  const search = Route.useSearch();
  const filtered = filterScreens(manifest.screens, search);

  const sequence = filtered.some((candidate) => candidate.id === screen.id)
    ? filtered
    : manifest.screens;

  const position = sequence.findIndex((candidate) => candidate.id === screen.id);
  const previous = sequence[position - 1];
  const next = sequence[position + 1];
  const src = shotUrl(screen);
  useScreenKeys(previous, next);

  return (
    <PageShell>
      <div className="flex flex-col gap-6">
        <nav aria-label="Screens" className="flex flex-wrap items-center justify-between gap-3">
          <Link
            to="/"
            search={search}
            aria-keyshortcuts="Escape"
            className={cn(buttonVariants({ variant: "ghost", className: "-ml-2.5" }))}
          >
            <ArrowLeft data-icon="inline-start" aria-hidden="true" />
            All screens
          </Link>
          <div className="flex items-center gap-2">
            <StepLink screen={previous} direction="previous" search={search} />
            <span className="min-w-16 text-center text-sm text-muted-foreground tabular-nums">
              {position + 1} of {sequence.length}
            </span>
            <StepLink screen={next} direction="next" search={search} />
          </div>
        </nav>

        <header className="flex flex-col gap-4">
          <div className="flex min-w-0 flex-col gap-2">
            <h1 className="text-2xl font-semibold tracking-tight break-words sm:text-3xl">
              {screenTitle(screen)}
            </h1>
          </div>
          <Facts screen={screen} manifest={manifest} />
        </header>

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
        <Link to="/" className={cn(buttonVariants({ variant: "outline" }))}>
          <ArrowLeft data-icon="inline-start" aria-hidden="true" />
          Back to all screens
        </Link>
      </EmptyContent>
    </Empty>
  </PageShell>
);

const ScreenPage = () => {
  const load = Route.useLoaderData();
  const { id } = Route.useParams();

  switch (load.kind) {
    case "ok": {
      const screen = load.manifest.screens.find((candidate) => candidate.id === id);

      return screen === undefined ? (
        <UnknownScreen id={id} />
      ) : (
        <ScreenDetail manifest={load.manifest} screen={screen} />
      );
    }

    case "missing":
      return <CrawlMissing message={load.message} />;
    case "failed":
      return <LoadFailed message={load.message} />;
  }
};

export const Route = createFileRoute("/screens/$id")({
  loader: loadManifest,
  pendingComponent: DetailSkeleton,
  component: ScreenPage,
});
