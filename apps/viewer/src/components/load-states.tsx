import type { ReactNode } from "react";
import { CameraOff, RefreshCw, TriangleAlert } from "lucide-react";
import { Alert, AlertDescription, AlertTitle } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import {
  Empty,
  EmptyContent,
  EmptyDescription,
  EmptyHeader,
  EmptyMedia,
  EmptyTitle,
} from "@/components/ui/empty";
import { Skeleton } from "@/components/ui/skeleton";
import type { ManifestLoad } from "@/lib/manifest";

export const PageShell = ({ children }: { readonly children: ReactNode }) => (
  <main className="mx-auto w-full max-w-7xl flex-1 px-4 py-6 sm:px-6 sm:py-8">{children}</main>
);

const CrawlMissing = ({ message }: { readonly message: string }) => (
  <PageShell>
    <Empty className="border py-16">
      <EmptyHeader>
        <EmptyMedia variant="icon">
          <CameraOff />
        </EmptyMedia>
        <EmptyTitle>
          <h1>No crawl found</h1>
        </EmptyTitle>
        <EmptyDescription>Run a crawl, then reload this page.</EmptyDescription>
      </EmptyHeader>
      <EmptyContent className="max-w-md">
        <pre className="w-full overflow-x-auto rounded-lg border bg-muted px-4 py-3 text-left font-mono text-sm">
          <code>flowshot crawl &lt;url&gt;</code>
        </pre>
        <p className="text-xs break-words text-muted-foreground">{message}</p>
      </EmptyContent>
    </Empty>
  </PageShell>
);

const LoadFailed = ({ message }: { readonly message: string }) => (
  <PageShell>
    <div className="mx-auto flex max-w-2xl flex-col items-start gap-4 py-10">
      <Alert variant="destructive">
        <TriangleAlert />
        <AlertTitle>
          <h1>Could not load the crawl</h1>
        </AlertTitle>
        <AlertDescription>
          <p className="font-mono text-xs break-words whitespace-pre-wrap">{message}</p>
        </AlertDescription>
      </Alert>
      <Button variant="outline" onClick={() => window.location.reload()}>
        <RefreshCw data-icon="inline-start" />
        Try again
      </Button>
    </div>
  </PageShell>
);

const LoadingNotice = () => <output className="sr-only">Loading screens…</output>;

export const GallerySkeleton = () => (
  <PageShell>
    <div aria-busy="true" className="flex flex-col gap-8">
      <LoadingNotice />
      <div className="flex flex-col gap-3">
        <Skeleton className="h-4 w-24" />
        <Skeleton className="h-8 w-full max-w-md" />
        <Skeleton className="h-4 w-64" />
      </div>
      <div className="grid grid-cols-2 gap-3 md:grid-cols-4">
        {Array.from({ length: 4 }, (_, index) => (
          <Skeleton key={index} className="h-18" />
        ))}
      </div>
      <Skeleton className="h-8 w-full max-w-lg" />
      <div className="grid grid-cols-1 gap-5 sm:grid-cols-2 lg:grid-cols-3 xl:grid-cols-4">
        {Array.from({ length: 8 }, (_, index) => (
          <div key={index} className="flex flex-col gap-3 rounded-xl border p-0">
            <Skeleton className="aspect-[16/10] rounded-b-none" />
            <div className="flex flex-col gap-2 px-3 pb-3">
              <Skeleton className="h-4 w-3/4" />
              <Skeleton className="h-3 w-1/2" />
            </div>
          </div>
        ))}
      </div>
    </div>
  </PageShell>
);

export const DetailSkeleton = () => (
  <PageShell>
    <div aria-busy="true" className="flex flex-col gap-6">
      <LoadingNotice />
      <div className="flex justify-between">
        <Skeleton className="h-8 w-32" />
        <Skeleton className="h-8 w-48" />
      </div>
      <div className="flex flex-col gap-3">
        <Skeleton className="h-8 w-full max-w-md" />
        <Skeleton className="h-4 w-64" />
      </div>
      <Skeleton className="aspect-[16/10] w-full" />
    </div>
  </PageShell>
);

/** What a route shows when the crawl could not be loaded. */
export const ManifestUnavailable = ({
  load,
}: {
  readonly load: Exclude<ManifestLoad, { kind: "ok" }>;
}) =>
  load.kind === "missing" ? (
    <CrawlMissing message={load.message} />
  ) : (
    <LoadFailed message={load.message} />
  );
