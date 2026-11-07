import { createFileRoute, useNavigate } from "@tanstack/react-router";
import type { Manifest } from "flowshot/manifest";
import { ImageOff, Search, SearchX } from "lucide-react";
import { CrawlErrors } from "@/components/crawl-errors";
import { CrawlSummary } from "@/components/crawl-summary";
import { CrawlMissing, GallerySkeleton, LoadFailed, PageShell } from "@/components/load-states";
import { ScreenCard } from "@/components/screen-card";
import { Button } from "@/components/ui/button";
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
import { pluralize } from "@/lib/format";
import { filterScreens, loadManifest, ScreenKind, type ViewerSearch } from "@/lib/manifest";

const kindFilters = [
  { value: "all", label: "All" },
  { value: "page", label: "Pages" },
  { value: "state", label: "States" },
] as const;

const Toolbar = ({
  manifest,
  search,
}: {
  readonly manifest: Manifest;
  readonly search: ViewerSearch;
}) => {
  const navigate = useNavigate({ from: "/" });

  const counts = {
    all: manifest.screens.length,
    page: manifest.screens.filter((screen) => screen.kind === "page").length,
    state: manifest.screens.filter((screen) => screen.kind === "state").length,
  };

  return (
    <div className="flex flex-col gap-3 sm:flex-row sm:items-center">
      <div className="relative w-full sm:max-w-sm">
        <Search
          aria-hidden="true"
          className="pointer-events-none absolute top-1/2 left-2.5 size-4 -translate-y-1/2 text-muted-foreground"
        />
        <Input
          type="search"
          aria-label="Search screens"
          placeholder="Search titles and URLs"
          className="h-9 pl-8"
          value={search.q ?? ""}
          onChange={(event) => {
            const q = event.currentTarget.value;
            void navigate({
              search: (previous) => ({ ...previous, q: q === "" ? undefined : q }),
              replace: true,
            });
          }}
        />
      </div>
      <ToggleGroup
        aria-label="Screen kind"
        variant="outline"
        spacing={0}
        className="w-full sm:w-fit"
        value={[search.kind ?? "all"]}
        onValueChange={(values) => {
          const picked = values[0];

          if (picked === undefined) return;
          const kind = ScreenKind.safeParse(picked);
          void navigate({
            search: (previous) => ({ ...previous, kind: kind.success ? kind.data : undefined }),
            replace: true,
          });
        }}
      >
        {kindFilters.map((filter) => (
          <ToggleGroupItem
            key={filter.value}
            value={filter.value}
            className="h-9 flex-1 gap-1.5 px-3 sm:flex-none"
          >
            {filter.label}
            <span className="text-xs text-muted-foreground tabular-nums">
              {counts[filter.value]}
            </span>
          </ToggleGroupItem>
        ))}
      </ToggleGroup>
    </div>
  );
};

const NoMatches = ({ search }: { readonly search: ViewerSearch }) => {
  const navigate = useNavigate({ from: "/" });

  const described =
    search.q === undefined ? "No screens of this kind." : `Nothing matches “${search.q}”.`;

  return (
    <Empty className="border py-14">
      <EmptyHeader>
        <EmptyMedia variant="icon">
          <SearchX />
        </EmptyMedia>
        <EmptyTitle>
          <h2>No matching screens</h2>
        </EmptyTitle>
        <EmptyDescription>{described}</EmptyDescription>
      </EmptyHeader>
      <EmptyContent>
        <Button variant="outline" onClick={() => void navigate({ search: {}, replace: true })}>
          Clear search
        </Button>
      </EmptyContent>
    </Empty>
  );
};

const NoScreens = () => (
  <Empty className="border py-14">
    <EmptyHeader>
      <EmptyMedia variant="icon">
        <ImageOff />
      </EmptyMedia>
      <EmptyTitle>
        <h2>This crawl captured no screens</h2>
      </EmptyTitle>
      <EmptyDescription>Check the errors above, then crawl again.</EmptyDescription>
    </EmptyHeader>
  </Empty>
);

const Gallery = ({ manifest }: { readonly manifest: Manifest }) => {
  const search = Route.useSearch();
  const visible = filterScreens(manifest.screens, search);
  const aspectRatio = manifest.viewport.width / manifest.viewport.height;
  const filtered = visible.length !== manifest.screens.length;

  return (
    <PageShell>
      <div className="flex flex-col gap-8">
        <CrawlSummary manifest={manifest} />
        {manifest.errors.length > 0 ? <CrawlErrors errors={manifest.errors} /> : null}
        {manifest.screens.length === 0 ? (
          <NoScreens />
        ) : (
          <section aria-label="Screens" className="flex flex-col gap-4">
            <Toolbar manifest={manifest} search={search} />
            <p aria-live="polite" className="text-sm text-muted-foreground">
              {filtered
                ? `Showing ${visible.length.toLocaleString()} of ${pluralize(manifest.screens.length, "screen")}`
                : pluralize(manifest.screens.length, "screen")}
            </p>
            {visible.length === 0 ? (
              <NoMatches search={search} />
            ) : (
              <ul className="grid grid-cols-1 gap-5 sm:grid-cols-2 lg:grid-cols-3 xl:grid-cols-4">
                {visible.map((screen) => (
                  <ScreenCard
                    key={screen.id}
                    screen={screen}
                    aspectRatio={aspectRatio}
                    search={search}
                  />
                ))}
              </ul>
            )}
          </section>
        )}
      </div>
    </PageShell>
  );
};

const GalleryPage = () => {
  const load = Route.useLoaderData();

  switch (load.kind) {
    case "ok":
      return <Gallery manifest={load.manifest} />;
    case "missing":
      return <CrawlMissing message={load.message} />;
    case "failed":
      return <LoadFailed message={load.message} />;
  }
};

export const Route = createFileRoute("/")({
  loader: loadManifest,
  pendingComponent: GallerySkeleton,
  component: GalleryPage,
});
