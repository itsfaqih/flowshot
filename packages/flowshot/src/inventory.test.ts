import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { afterEach, describe, expect, test } from "vite-plus/test";
import { extractStaticInventory, filterInventoryForPlatform, readSeedConfig } from "./inventory.ts";

const tempDirs: string[] = [];

const makeTempDir = async (): Promise<string> => {
  const dir = await mkdtemp(join(tmpdir(), "flowshot-inv-"));
  tempDirs.push(dir);

  return dir;
};

const write = async (root: string, rel: string, content = "export default {};"): Promise<void> => {
  const full = join(root, rel);
  await mkdir(join(full, ".."), { recursive: true });
  await writeFile(full, content);
};

afterEach(async () => {
  await Promise.all(tempDirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })));
});

describe("extractStaticInventory", () => {
  test("extracts Next.js App Router and Pages Router routes with dynamic params normalized", async () => {
    const dir = await makeTempDir();
    await write(dir, "app/page.tsx");
    await write(dir, "app/(marketing)/pricing/page.tsx");
    await write(dir, "app/products/[id]/page.tsx");
    await write(dir, "app/docs/[...slug]/page.tsx");
    await write(dir, "pages/legacy/index.tsx");
    await write(dir, "pages/api/health.ts");
    await write(dir, "pages/_app.tsx");

    const targets = await extractStaticInventory(dir);

    expect(targets).toEqual([
      { id: "route:/", kind: "route", pattern: "/", sourceFile: "app/page.tsx" },
      {
        id: "route:/docs/:param",
        kind: "route",
        pattern: "/docs/:param",
        sourceFile: "app/docs/[...slug]/page.tsx",
      },
      {
        id: "route:/legacy",
        kind: "route",
        pattern: "/legacy",
        sourceFile: "pages/legacy/index.tsx",
      },
      {
        id: "route:/pricing",
        kind: "route",
        pattern: "/pricing",
        sourceFile: "app/(marketing)/pricing/page.tsx",
      },
      {
        id: "route:/products/:id",
        kind: "route",
        pattern: "/products/:id",
        sourceFile: "app/products/[id]/page.tsx",
      },
    ]);
  });

  test("extracts SvelteKit, TanStack Router, and declarative flowshot.inventory.json targets", async () => {
    const dir = await makeTempDir();
    await write(dir, "src/routes/+page.svelte", "<main />");
    await write(dir, "src/routes/settings/+page.svelte", "<main />");
    await write(dir, "src/routes/items/$itemId.tsx");
    await write(dir, "src/routes/__root.tsx");
    await write(
      dir,
      "flowshot.inventory.json",
      JSON.stringify({
        targets: [
          {
            id: "modal:checkout",
            kind: "modal",
            pattern: "Checkout modal",
            sourceFile: "src/components/CheckoutModal.tsx",
          },
        ],
      }),
    );

    const targets = await extractStaticInventory(dir);

    expect(targets).toEqual([
      {
        id: "modal:checkout",
        kind: "modal",
        pattern: "Checkout modal",
        sourceFile: "src/components/CheckoutModal.tsx",
      },
      { id: "route:/", kind: "route", pattern: "/", sourceFile: "src/routes/+page.svelte" },
      {
        id: "route:/items/:id",
        kind: "route",
        pattern: "/items/:id",
        sourceFile: "src/routes/items/$itemId.tsx",
      },
      {
        id: "route:/settings",
        kind: "route",
        pattern: "/settings",
        sourceFile: "src/routes/settings/+page.svelte",
      },
    ]);
  });

  test("parses a declarative seed configuration file", async () => {
    const dir = await makeTempDir();
    const seedPath = join(dir, "flowshot.seed.json");
    await writeFile(
      seedPath,
      JSON.stringify({
        formValues: [{ match: "email", value: "qa@example.com" }],
        extraUrls: ["/hidden-admin"],
        targets: [
          {
            id: "route:/hidden-admin",
            kind: "route",
            pattern: "/hidden-admin",
            sourceFile: "app/hidden-admin/page.tsx",
          },
        ],
      }),
    );

    const seed = await readSeedConfig(seedPath);

    expect(seed).toEqual({
      formValues: [{ match: "email", value: "qa@example.com" }],
      extraUrls: ["/hidden-admin"],
      targets: [
        {
          id: "route:/hidden-admin",
          kind: "route",
          pattern: "/hidden-admin",
          sourceFile: "app/hidden-admin/page.tsx",
        },
      ],
    });
  });

  test("extracts Rust/Rune DEMO_SCENES, docs/features.map.json, and static HTML landing pages, and filters by platform", async () => {
    const dir = await makeTempDir();
    await write(dir, "landing/index.html", "<!doctype html><html><body>Hi</body></html>");
    await write(
      dir,
      "docs/features.map.json",
      JSON.stringify({
        version: 1,
        features: [
          {
            slug: "board",
            desktopScenes: ["board", "decision"],
            sidecarRoutes: ["/api/board"],
          },
        ],
      }),
    );
    await write(
      dir,
      "desktop/src/scenes.rs",
      `const DEMO_SCENES: &[DemoScene] = &[
    ("board", demo_board),
    (
        "settings",
        demo_settings,
    ),
];
`,
    );

    const all = await extractStaticInventory(dir);

    expect(all).toEqual([
      { id: "page:/", kind: "page", pattern: "/", sourceFile: "landing/index.html" },
      { id: "scene:board", kind: "scene", pattern: "board", sourceFile: "docs/features.map.json" },
      {
        id: "scene:decision",
        kind: "scene",
        pattern: "decision",
        sourceFile: "docs/features.map.json",
      },
      {
        id: "scene:settings",
        kind: "scene",
        pattern: "settings",
        sourceFile: "desktop/src/scenes.rs",
      },
    ]);

    expect(filterInventoryForPlatform(all, "web").map((t) => t.id)).toEqual(["page:/"]);
    expect(filterInventoryForPlatform(all, "desktop").map((t) => t.id)).toEqual([
      "scene:board",
      "scene:decision",
      "scene:settings",
    ]);
  });
});
