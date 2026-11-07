import { createHash } from "node:crypto";
import { z } from "zod";

export type AriaNode = {
  readonly role: string;
  readonly level?: number | undefined;
  readonly children?: readonly AriaNode[] | undefined;
};

/** A snapshot node, or a bare string, which the snapshot uses for a run of text. */
const AriaNode: z.ZodType<AriaNode> = z.lazy(() =>
  z.union([
    z.string().transform((): AriaNode => ({ role: "text" })),
    z.object({
      role: z.string(),
      level: z.number().optional(),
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

/** Skeletons of the nodes that carry layout, dropping text and images, which carry data. */
function layoutChildren(nodes: readonly AriaNode[]): string[] {
  return nodes.flatMap((node) => (dataOnlyRoles.has(node.role) ? [] : [skeletonOf(node)]));
}

export const structureOf = (tree: readonly AriaNode[]): string =>
  collapseRuns(layoutChildren(tree)).join(",");

export const hashStructure = (structure: string): string =>
  createHash("sha256").update(structure).digest("hex").slice(0, 12);
