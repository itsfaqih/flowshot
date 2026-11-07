import type { FlowNode } from "flowshot/flow";
import type { Trigger } from "flowshot/manifest";
import { Link2, MousePointerClick } from "lucide-react";
import { ScreenCard, screenTitle, triggerLabel } from "@/components/screen-card";
import type { ViewerSearch } from "@/lib/manifest";

type BranchProps = {
  readonly node: FlowNode;
  readonly aspectRatio: number;
  readonly search: ViewerSearch;
};

const EdgeLabel = ({ trigger }: { readonly trigger: Trigger }) => {
  const Icon = trigger.role === "link" ? Link2 : MousePointerClick;

  return (
    <div className="relative w-(--flow-edge) shrink-0 self-stretch before:absolute before:inset-x-0 before:top-(--flow-y) before:border-t before:border-foreground/25">
      <span
        className="absolute inset-x-2 bottom-[calc(100%-var(--flow-y)+0.25rem)] flex min-w-0 items-center gap-1 text-xs text-muted-foreground"
        title={triggerLabel(trigger)}
      >
        <Icon aria-hidden="true" className="size-3 shrink-0" />
        <span className="truncate">{triggerLabel(trigger)}</span>
      </span>
    </div>
  );
};

const FlowBranch = ({ node, aspectRatio, search }: BranchProps) => (
  <div className="flex items-start">
    <ScreenCard
      screen={node.screen}
      aspectRatio={aspectRatio}
      search={search}
      context={!node.matched}
    />
    {node.children.length === 0 ? null : (
      <ul
        aria-label={`Screens reached from ${screenTitle(node.screen)}`}
        className="relative flex flex-col pl-(--flow-stub) before:absolute before:top-(--flow-y) before:left-0 before:w-(--flow-stub) before:border-t before:border-foreground/25"
      >
        {node.children.map((child) => (
          <li
            key={child.screen.id}
            className="relative flex items-start pb-6 before:absolute before:inset-y-0 before:left-0 before:border-l before:border-foreground/25 first:before:top-(--flow-y) last:pb-0 last:before:bottom-auto last:before:h-[calc(var(--flow-y)+1px)] only:before:hidden"
          >
            {child.screen.reachedFrom === null ? null : (
              <EdgeLabel trigger={child.screen.reachedFrom.trigger} />
            )}
            <FlowBranch node={child} aspectRatio={aspectRatio} search={search} />
          </li>
        ))}
      </ul>
    )}
  </div>
);

export const FlowTree = ({
  flows,
  aspectRatio,
  search,
}: {
  readonly flows: readonly FlowNode[];
  readonly aspectRatio: number;
  readonly search: ViewerSearch;
}) => (
  <section
    aria-label="Flows"
    // oxlint-disable-next-line jsx-a11y/no-noninteractive-tabindex -- keyboard users scroll this region, so it takes focus
    tabIndex={0}
    className="-mx-4 overflow-x-auto px-4 pb-4 outline-none focus-visible:ring-3 focus-visible:ring-ring/50 sm:mx-0 sm:rounded-xl sm:px-0"
    style={{
      "--flow-card": "15rem",
      "--flow-stub": "1.25rem",
      "--flow-edge": "10rem",
      "--flow-y": `calc(var(--flow-card) / ${aspectRatio} / 2)`,
    }}
  >
    <ul className="flex w-max flex-col gap-8">
      {flows.map((node) => (
        <li key={node.screen.id}>
          <FlowBranch node={node} aspectRatio={aspectRatio} search={search} />
        </li>
      ))}
    </ul>
  </section>
);
