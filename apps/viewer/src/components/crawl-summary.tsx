import type { Manifest } from "@/lib/manifest-schema";
import { ExternalLink } from "lucide-react";
import { formatDate, formatDuration } from "@/lib/format";

const Stat = ({
  label,
  value,
  tone,
}: {
  readonly label: string;
  readonly value: number;
  readonly tone?: "danger";
}) => (
  <div className="flex flex-col gap-1 rounded-xl border bg-card px-4 py-3">
    <dt className="text-xs text-muted-foreground">{label}</dt>
    <dd
      className={
        tone === "danger" && value > 0
          ? "text-2xl font-semibold text-destructive tabular-nums"
          : "text-2xl font-semibold tabular-nums"
      }
    >
      {value.toLocaleString()}
    </dd>
  </div>
);

export const CrawlSummary = ({ manifest }: { readonly manifest: Manifest }) => {
  const displayUrl = manifest.startUrl.replace(/^https?:\/\//, "");

  return (
    <section aria-labelledby="crawl-title" className="flex flex-col gap-5">
      <div className="flex min-w-0 flex-col gap-1.5">
        <p className="text-sm text-muted-foreground">Screens of</p>
        <h1
          id="crawl-title"
          className="text-2xl font-semibold tracking-tight break-all sm:text-3xl"
        >
          <a
            href={manifest.startUrl}
            target="_blank"
            rel="noreferrer"
            className="group/start inline rounded-sm outline-none hover:underline hover:underline-offset-4 focus-visible:ring-3 focus-visible:ring-ring/50"
          >
            {displayUrl}
            <ExternalLink
              aria-hidden="true"
              className="ml-2 inline size-4 align-baseline text-muted-foreground group-hover/start:text-foreground"
            />
            <span className="sr-only"> (opens in a new tab)</span>
          </a>
        </h1>
        <p className="text-sm text-muted-foreground">
          Crawled <time dateTime={manifest.createdAt}>{formatDate(manifest.createdAt)}</time>
          <span aria-hidden="true"> · </span>
          took {formatDuration(manifest.stats.durationMs)}
          <span aria-hidden="true"> · </span>
          {manifest.viewport.width}×{manifest.viewport.height} viewport
        </p>
      </div>
      <dl className="grid grid-cols-2 gap-3 md:grid-cols-4">
        <Stat label="Screens" value={manifest.screens.length} />
        <Stat label="Pages loaded" value={manifest.stats.pagesVisited} />
        <Stat label="URLs matched without loading" value={manifest.stats.urlsMatchedWithoutVisit} />
        <Stat label="Errors" value={manifest.errors.length} tone="danger" />
      </dl>
    </section>
  );
};
