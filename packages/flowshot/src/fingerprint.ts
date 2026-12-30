import { createHash } from "node:crypto";
import { z } from "zod";

export type AriaNode = {
  readonly role: string;
  readonly level?: number | undefined;
  readonly checked?: boolean | "mixed" | undefined;
  readonly selected?: boolean | undefined;
  readonly pressed?: boolean | "mixed" | undefined;
  readonly expanded?: boolean | undefined;
  readonly disabled?: boolean | undefined;
  readonly text?: string | undefined;
  readonly states?: readonly string[] | undefined;
  readonly children?: readonly AriaNode[] | undefined;
};

const TriState = z.union([z.boolean(), z.literal("mixed")]);

/** A snapshot node, or a bare string, which the snapshot uses for a run of text. */
const AriaNode: z.ZodType<AriaNode> = z.lazy(() =>
  z.union([
    z.string().transform((text): AriaNode => ({ role: "text", text })),
    z.object({
      role: z.string(),
      level: z.number().optional(),
      checked: TriState.optional(),
      selected: z.boolean().optional(),
      pressed: TriState.optional(),
      expanded: z.boolean().optional(),
      disabled: z.boolean().optional(),
      text: z.string().optional(),
      states: z.array(z.string()).optional(),
      children: z.array(AriaNode).optional(),
    }),
  ]),
);

export const AriaTree = z.array(AriaNode);

const collections = new Set([
  "list",
  "listbox",
  "table",
  "rowgroup",
  "grid",
  "treegrid",
  "tree",
  "feed",
  "menu",
  "radiogroup",
]);

const dataOnlyRoles = new Set(["text", "img"]);

const collapseRuns = (keys: readonly string[]): string[] =>
  keys.filter((key, i) => key !== keys[i - 1]);

const distinct = (keys: readonly string[]): string[] => [...new Set(keys)].toSorted();

const skeletonOf = (node: AriaNode): string => {
  const children = layoutChildren(node.children ?? []);
  const kept = collections.has(node.role) ? distinct(children) : collapseRuns(children);
  const level = node.level === undefined ? "" : `@${node.level}`;

  return kept.length === 0 ? `${node.role}${level}` : `${node.role}${level}(${kept.join(",")})`;
};

function layoutChildren(nodes: readonly AriaNode[]): string[] {
  return nodes.flatMap((node) => (dataOnlyRoles.has(node.role) ? [] : [skeletonOf(node)]));
}

export const structureOf = (tree: readonly AriaNode[]): string =>
  collapseRuns(layoutChildren(tree)).join(",");

export const shortHash = (text: string): string =>
  createHash("sha256").update(text).digest("hex").slice(0, 12);
