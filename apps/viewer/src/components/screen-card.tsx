import { Link } from "@tanstack/react-router";
import { shotUrl, type Screen, type Trigger } from "flowshot/manifest";
import { cn } from "cn";
import { Badge } from "@/components/ui/badge";
import { pluralize } from "@/lib/format";
import type { ViewerSearch } from "@/lib/manifest";

export const triggerLabel = (trigger: Trigger): string => `${trigger.role} “${trigger.name}”`;

export const screenTitle = (screen: Screen): string =>
  screen.title.trim() === "" ? "Untitled screen" : screen.title;

export const ScreenCard = ({
  screen,
  aspectRatio,
  search,
  context,
}: {
  readonly screen: Screen;
  readonly aspectRatio: number;
  readonly search: ViewerSearch;
  readonly context: boolean;
}) => (
  <div
    className={cn(
      "group/card relative flex w-(--flow-card) shrink-0 flex-col overflow-hidden rounded-xl border bg-card text-card-foreground transition-[border-color,box-shadow,opacity] hover:border-foreground/25 hover:shadow-sm has-[a:focus-visible]:border-ring has-[a:focus-visible]:ring-3 has-[a:focus-visible]:ring-ring/50",
      context && "opacity-55 hover:opacity-100 has-[a:focus-visible]:opacity-100",
    )}
  >
    <div className="overflow-hidden border-b bg-muted" style={{ aspectRatio }}>
      <img
        src={shotUrl(screen)}
        alt={screenTitle(screen)}
        loading="lazy"
        decoding="async"
        className="size-full object-cover object-top transition-transform duration-300 ease-out group-hover/card:scale-[1.015]"
      />
    </div>
    <div className="flex min-w-0 flex-col gap-1.5 p-3">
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
      <div className="flex flex-wrap items-center gap-1.5 pt-1">
        <Badge variant="secondary">{pluralize(screen.examples.length, "URL")}</Badge>
        {context ? <span className="sr-only">Shown for context; does not match</span> : null}
      </div>
    </div>
  </div>
);
