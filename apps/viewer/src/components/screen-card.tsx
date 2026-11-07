import { Link } from "@tanstack/react-router";
import { shotUrl, type Screen } from "flowshot/manifest";
import { MousePointerClick } from "lucide-react";
import { Badge } from "@/components/ui/badge";
import { pluralize } from "@/lib/format";
import type { ViewerSearch } from "@/lib/manifest";

export const triggerLabel = (screen: Extract<Screen, { kind: "state" }>): string =>
  `${screen.trigger.role} “${screen.trigger.name}”`;

export const screenTitle = (screen: Screen): string =>
  screen.title.trim() === "" ? "Untitled screen" : screen.title;

export const ScreenCard = ({
  screen,
  aspectRatio,
  search,
}: {
  readonly screen: Screen;
  readonly aspectRatio: number;
  readonly search: ViewerSearch;
}) => (
  <li className="group/card relative flex flex-col overflow-hidden rounded-xl border bg-card text-card-foreground transition-[border-color,box-shadow] hover:border-foreground/25 hover:shadow-sm has-[a:focus-visible]:border-ring has-[a:focus-visible]:ring-3 has-[a:focus-visible]:ring-ring/50">
    <div className="overflow-hidden border-b bg-muted" style={{ aspectRatio }}>
      <img
        src={shotUrl(screen)}
        alt={screenTitle(screen)}
        loading="lazy"
        decoding="async"
        className="size-full object-cover object-top transition-transform duration-300 ease-out group-hover/card:scale-[1.015]"
      />
    </div>
    <div className="flex min-w-0 flex-1 flex-col gap-2 p-3">
      <h2 className="truncate text-sm leading-snug font-medium">
        <Link
          to="/screens/$id"
          params={{ id: screen.id }}
          search={search}
          className="outline-none after:absolute after:inset-0 after:content-['']"
        >
          {screenTitle(screen)}
        </Link>
      </h2>
      <p className="truncate font-mono text-xs text-muted-foreground" title={screen.urlPattern}>
        {screen.urlPattern}
      </p>
      <div className="mt-auto flex flex-wrap gap-1.5 pt-1">
        <Badge variant="secondary">{pluralize(screen.examples.length, "URL")}</Badge>
        {screen.kind === "state" ? (
          <Badge variant="outline" className="max-w-full">
            <MousePointerClick data-icon="inline-start" aria-hidden="true" />
            <span className="truncate">
              <span className="sr-only">State opened by </span>
              {triggerLabel(screen)}
            </span>
          </Badge>
        ) : null}
      </div>
    </div>
  </li>
);
