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
    await write(dir, "src/routes/+layout.ts", "export const load = () => ({});");
    await write(dir, "src/routes/settings/+page.svelte", "<main />");
    await write(dir, "src/routes/settings/+page.server.ts", "export const load = () => ({});");
    await write(
      dir,
      "src/routes/api/health/+server.ts",
      "export const GET = () => new Response();",
    );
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

  test("extracts monorepo TanStack flat dot routes, code-defined createRoute, Astro pages, and SwiftUI screens while skipping non-HTML endpoints", async () => {
    const dir = await makeTempDir();
    // TanStack Router flat dot-delimited file routes (monorepo path)
    await write(dir, "apps/web/src/routes/__root.tsx");
    await write(dir, "apps/web/src/routes/_app.tsx");
    await write(dir, "apps/web/src/routes/_signin.tsx");
    await write(dir, "apps/web/src/routes/index.tsx");
    await write(dir, "apps/web/src/routes/_app.courses.index.tsx");
    await write(dir, "apps/web/src/routes/_app.courses.$courseId.tsx");
    await write(dir, "apps/web/src/routes/_signin.sign-in.tsx");
    await write(dir, "apps/web/src/routes/s.$slug.tsx");
    // Code-defined TanStack Router
    await write(
      dir,
      "apps/admin/src/router.tsx",
      `const users = createRoute({ getParentRoute: () => root, path: "/users" });
const user = createRoute({ getParentRoute: () => root, path: "/users/$userId" });
const reports = createRoute({ getParentRoute: () => root, path: "/reports" });`,
    );
    // Astro pages + non-HTML endpoints
    await write(dir, "apps/landing/src/pages/privacy.astro", "<main />");
    await write(dir, "apps/landing/src/pages/id/terms.astro", "<main />");
    await write(dir, "apps/landing/src/pages/404.astro", "<main />");
    await write(dir, "apps/landing/src/pages/robots.txt.ts", "export function GET() {}");
    await write(dir, "apps/landing/src/pages/sitemap.xml.ts", "export function GET() {}");
    // SwiftUI screens
    await write(
      dir,
      "apps/ios/UI/Sources/FLScreens/CoursesScreen.swift",
      "struct CoursesScreen {}",
    );
    await write(dir, "apps/ios/UI/Sources/FLPlayer/PlayerScreen.swift", "struct PlayerScreen {}");

    const all = await extractStaticInventory(dir);
    const ids = all.map((t) => t.id);

    expect(ids).toEqual([
      "route:/",
      "route:/courses",
      "route:/courses/:id",
      "route:/id/terms",
      "route:/privacy",
      "route:/reports",
      "route:/s/:id",
      "route:/sign-in",
      "route:/users",
      "route:/users/:id",
      "screen:CoursesScreen",
      "screen:PlayerScreen",
    ]);

    expect(filterInventoryForPlatform(all, "mobile").map((t) => t.id)).toEqual([
      "screen:CoursesScreen",
      "screen:PlayerScreen",
    ]);
    expect(filterInventoryForPlatform(all, "web").map((t) => t.id)).not.toContain(
      "screen:CoursesScreen",
    );
  });

  test("resolves Vite SPA index.html module entry and extracts Kotlin/Compose and React Native screens", async () => {
    const dir = await makeTempDir();

    await write(
      dir,
      "index.html",
      `<!doctype html><html><body><script type="module" src="/src/main.ts"></script></body></html>`,
    );
    await write(dir, "src/main.ts", `export const boot = true;`);
    await write(dir, "android/app/HomeScreen.kt", `@Composable fun HomeScreen() {}`);
    await write(
      dir,
      "mobile/CheckoutScreen.tsx",
      `import { View } from "react-native"; export function CheckoutScreen() { return <View />; }`,
    );
    // Web component named *Screen.tsx without react-native import must NOT be emitted as a native screen
    await write(
      dir,
      "src/web/ProjectScreen.tsx",
      `export function ProjectScreen() { return <main />; }`,
    );

    const targets = await extractStaticInventory(dir);

    expect(targets).toEqual([
      { id: "page:/", kind: "page", pattern: "/", sourceFile: "src/main.ts" },
      {
        id: "screen:CheckoutScreen",
        kind: "screen",
        pattern: "CheckoutScreen",
        sourceFile: "mobile/CheckoutScreen.tsx",
      },
      {
        id: "screen:HomeScreen",
        kind: "screen",
        pattern: "HomeScreen",
        sourceFile: "android/app/HomeScreen.kt",
      },
    ]);
  });
});
