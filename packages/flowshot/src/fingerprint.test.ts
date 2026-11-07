import fc from "fast-check";
import { describe, expect, test } from "vite-plus/test";
import { AriaTree, structureOf, type AriaNode } from "./fingerprint.ts";

const roles = [
  "heading",
  "paragraph",
  "link",
  "button",
  "list",
  "listitem",
  "region",
  "navigation",
  "table",
  "row",
];

const node: fc.Arbitrary<AriaNode> = fc.letrec<{ node: AriaNode }>((tie) => ({
  node: fc.record(
    {
      role: fc.constantFrom(...roles),
      level: fc.integer({ min: 1, max: 6 }),
      children: fc.array(tie("node"), { maxLength: 3 }),
    },
    { requiredKeys: ["role"] },
  ),
})).node;

const tree = fc.array(node, { minLength: 1, maxLength: 4 });

const withData = (input: AriaNode): AriaNode => ({
  ...input,
  children: [{ role: "text" }, ...(input.children ?? []).map(withData), { role: "img" }],
});

describe("structureOf", () => {
  test("ignores text and image nodes, which carry data, not layout", () => {
    fc.assert(
      fc.property(tree, (nodes) => structureOf(nodes.map(withData)) === structureOf(nodes)),
    );
  });

  test("reads bare strings in the snapshot as text", () => {
    const mixed = AriaTree.parse([
      { role: "paragraph", children: ["Price: ", { role: "strong" }, " per month"] },
    ]);

    const plain = AriaTree.parse([{ role: "paragraph", children: [{ role: "strong" }] }]);
    expect(structureOf(mixed)).toBe(structureOf(plain));
  });

  test("ignores names and text in the snapshot JSON", () => {
    const a = AriaTree.parse([
      { role: "heading", name: "Product 1", level: 1 },
      { role: "paragraph", text: "$10" },
    ]);

    const b = AriaTree.parse([
      { role: "heading", name: "Product 2", level: 1 },
      { role: "paragraph", text: "$99" },
    ]);

    expect(structureOf(a)).toBe(structureOf(b));
  });

  test("treats a collection's items as a set, so item count and order do not matter", () => {
    fc.assert(
      fc.property(fc.array(node, { minLength: 1, maxLength: 4 }), fc.nat(), (items, shift) => {
        const rotated = [
          ...items.slice(shift % items.length),
          ...items.slice(0, shift % items.length),
        ];

        const list = (children: readonly AriaNode[]): AriaNode[] => [{ role: "list", children }];

        return structureOf(list([...items, ...items])) === structureOf(list(rotated));
      }),
    );
  });

  test("collapses repeated siblings outside collections", () => {
    const paragraphs = (n: number): AriaNode[] =>
      Array.from({ length: n }, () => ({ role: "paragraph" }));

    expect(structureOf([{ role: "article", children: paragraphs(2) }])).toBe(
      structureOf([{ role: "article", children: paragraphs(5) }]),
    );
  });

  test("distinguishes heading levels and roles", () => {
    expect(structureOf([{ role: "heading", level: 1 }])).not.toBe(
      structureOf([{ role: "heading", level: 2 }]),
    );
    expect(structureOf([{ role: "main", children: [{ role: "table" }] }])).not.toBe(
      structureOf([{ role: "main", children: [{ role: "list" }] }]),
    );
  });
});
