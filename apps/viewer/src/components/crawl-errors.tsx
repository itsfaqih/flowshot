import type { CrawlError } from "@/lib/manifest-schema";
import { ChevronDown, TriangleAlert } from "lucide-react";
import { Collapsible, CollapsibleContent, CollapsibleTrigger } from "@/components/ui/collapsible";
import { pluralize } from "@/lib/format";

export const CrawlErrors = ({ errors }: { readonly errors: readonly CrawlError[] }) => (
  <Collapsible className="rounded-xl border border-destructive/30 bg-destructive/5">
    <CollapsibleTrigger className="group/errors flex w-full items-center gap-2 rounded-xl px-4 py-3 text-left text-sm font-medium text-destructive outline-none focus-visible:ring-3 focus-visible:ring-destructive/30">
      <TriangleAlert aria-hidden="true" className="size-4 shrink-0" />
      <span className="flex-1">{pluralize(errors.length, "URL")} failed during the crawl</span>
      <ChevronDown
        aria-hidden="true"
        className="size-4 shrink-0 transition-transform group-data-[panel-open]/errors:rotate-180"
      />
    </CollapsibleTrigger>
    <CollapsibleContent>
      <ul className="flex flex-col divide-y divide-destructive/15 border-t border-destructive/20">
        {errors.map((error, index) => (
          <li key={`${error.url}-${index}`} className="flex min-w-0 flex-col gap-1 px-4 py-3">
            <a
              href={error.url}
              target="_blank"
              rel="noreferrer"
              className="w-fit max-w-full rounded-sm font-mono text-xs break-all underline-offset-4 outline-none hover:underline focus-visible:ring-3 focus-visible:ring-ring/50"
            >
              {error.url}
            </a>
            <p className="text-sm break-words text-muted-foreground">{error.message}</p>
          </li>
        ))}
      </ul>
    </CollapsibleContent>
  </Collapsible>
);
