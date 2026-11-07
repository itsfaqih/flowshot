import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { afterEach, beforeEach, describe, expect, test } from "vite-plus/test";
import { z } from "zod";
import { Manifest } from "./manifest.ts";
import { startViewer, type Viewer } from "./server.ts";

const ErrorBody = z.object({ error: z.string() });

const manifest: Manifest = {
  version: 2,
  startUrl: "http://site.test/",
  createdAt: "2026-11-07T00:00:00.000Z",
  viewport: { width: 1280, height: 720 },
  stats: { pagesVisited: 1, urlsMatchedWithoutVisit: 0, statesExplored: 0, durationMs: 5 },
  screens: [
    {
      kind: "page",
      id: "abc",
      title: "Home",
      urlPattern: "/",
      structureHash: "0123456789ab",
      image: "screens/abc.png",
      examples: [{ url: "http://site.test/", visited: true }],
      reachedFrom: null,
    },
  ],
  errors: [],
};

let root: string;
let crawlDir: string;
let assetsDir: string;
let viewer: Viewer | undefined;

const serve = async (dir = crawlDir, assets = assetsDir): Promise<string> => {
  viewer = await startViewer({ dir, assetsDir: assets });

  return viewer.url;
};

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "flowshot-server-"));
  crawlDir = join(root, "crawl");
  assetsDir = join(root, "assets");
  await mkdir(join(crawlDir, "screens"), { recursive: true });
  await mkdir(join(assetsDir, "assets"), { recursive: true });
  await writeFile(join(crawlDir, "manifest.json"), JSON.stringify(manifest));
  await writeFile(join(crawlDir, "screens", "abc.png"), "png-bytes");
  await writeFile(join(assetsDir, "index.html"), "<!doctype html><title>viewer</title>");
  await writeFile(join(assetsDir, "assets", "app.js"), "console.log(1)");
});

afterEach(async () => {
  await viewer?.close();
  viewer = undefined;
  await rm(root, { recursive: true, force: true });
});

describe("viewer server", () => {
  test("serves the manifest as JSON", async () => {
    const response = await fetch(new URL("api/manifest", await serve()));
    expect(response.status).toBe(200);
    expect(Manifest.parse(await response.json())).toEqual(manifest);
  });

  test("answers 404 with a hint when no crawl exists", async () => {
    const response = await fetch(new URL("api/manifest", await serve(join(root, "nowhere"))));
    expect(response.status).toBe(404);
    expect(ErrorBody.parse(await response.json()).error).toContain("flowshot crawl");
  });

  test("answers 500 naming the problem when the manifest is invalid", async () => {
    await writeFile(join(crawlDir, "manifest.json"), JSON.stringify({ version: 2 }));
    const response = await fetch(new URL("api/manifest", await serve()));
    expect(response.status).toBe(500);
    expect(ErrorBody.parse(await response.json()).error).toContain("not a flowshot manifest");
  });

  test("answers 500 asking for a new crawl when another flowshot version wrote the manifest", async () => {
    await writeFile(join(crawlDir, "manifest.json"), JSON.stringify({ ...manifest, version: 1 }));
    const response = await fetch(new URL("api/manifest", await serve()));
    expect(response.status).toBe(500);
    expect(ErrorBody.parse(await response.json()).error).toContain(
      "This manifest was written by another flowshot version. Crawl again.",
    );
  });

  test("serves screenshots as PNG", async () => {
    const response = await fetch(new URL("shots/abc.png", await serve()));
    expect(response.status).toBe(200);
    expect(response.headers.get("content-type")).toBe("image/png");
    expect(await response.text()).toBe("png-bytes");
  });

  test.each([["shots/..%2Fmanifest.json"], ["shots/%E0%A4%A"], ["shots/missing.png"]])(
    "refuses %s with 404",
    async (path) => {
      const response = await fetch(new URL(path, await serve()));
      expect(response.status).toBe(404);
    },
  );

  test("serves built assets and falls back to index.html for app routes", async () => {
    const url = await serve();
    const asset = await fetch(new URL("assets/app.js", url));
    expect(asset.headers.get("content-type")).toContain("text/javascript");
    const route = await fetch(new URL("screens/abc", url));
    expect(route.status).toBe(200);
    expect(await route.text()).toContain("<title>viewer</title>");
  });

  test("says the viewer is not built when assets are missing", async () => {
    const response = await fetch(new URL("", await serve(crawlDir, join(root, "no-assets"))));
    expect(response.status).toBe(500);
    expect(ErrorBody.parse(await response.json()).error).toContain("Build the viewer");
  });

  test("rejects writes", async () => {
    const response = await fetch(new URL("api/manifest", await serve()), { method: "POST" });
    expect(response.status).toBe(405);
  });
});
