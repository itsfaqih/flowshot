import { mkdtemp, readFile, readdir, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { chromium, type Browser } from "playwright-core";
import { afterAll, beforeAll, describe, expect, test } from "vite-plus/test";
import { crawl } from "./crawl.ts";
import { Manifest, type Screen } from "./manifest.ts";
import {
  postSlugs,
  productIds,
  startFixtureSite,
  type FixtureSite,
} from "./testing/fixture-site.ts";

let site: FixtureSite;
let browser: Browser;
let outDir: string;
let manifest: Manifest;

const pageWith = (pattern: string): Screen | undefined =>
  manifest.screens.find((screen) => screen.kind === "page" && screen.urlPattern === pattern);

beforeAll(async () => {
  site = await startFixtureSite();
  browser = await chromium.launch();
  outDir = await mkdtemp(join(tmpdir(), "flowshot-crawl-"));
  const context = await browser.newContext({ viewport: { width: 800, height: 600 } });
  manifest = await crawl(context, { startUrl: site.url, outDir });
  await context.close();
});

afterAll(async () => {
  await browser.close();
  await site.close();
  await rm(outDir, { recursive: true, force: true });
});

describe("crawl", () => {
  test("records every product URL under one screen and loads only the sampled ones", () => {
    const products = pageWith("/products/:id");
    expect(products?.examples.map((example) => example.url).toSorted()).toEqual(
      productIds.map((id) => `${site.url}products/${id}`).toSorted(),
    );
    expect(products?.examples.filter((example) => example.visited)).toHaveLength(2);
    const loaded = site.requests.filter((path) => path.startsWith("/products/"));
    expect(new Set(loaded).size).toBe(2);
  });

  test("learns a slug parameter after three distinct posts and stops loading the rest", () => {
    const posts = pageWith("/blog/:param");
    expect(posts?.examples).toHaveLength(postSlugs.length);
    expect(posts?.examples.filter((example) => example.visited)).toHaveLength(3);
  });

  test("groups pages by structure: one screen per template", () => {
    const pages = manifest.screens.flatMap((screen) =>
      screen.kind === "page"
        ? [
            screen.examples
              .map((example) => new URL(example.url).pathname)
              .toSorted()
              .join(" "),
          ]
        : [],
    );

    expect(pages.toSorted()).toEqual(
      [
        "/",
        "/about",
        "/pricing",
        "/blog /products",
        "/privacy /terms",
        productIds.map((id) => `/products/${id}`).join(" "),
        postSlugs
          .map((slug) => `/blog/${slug}`)
          .toSorted()
          .join(" "),
      ].toSorted(),
    );
  });

  test("captures dialogs and unselected tabs as states, skipping destructive triggers", () => {
    const triggers = manifest.screens.flatMap((screen) =>
      screen.kind === "state" ? [screen.trigger.name] : [],
    );

    expect(triggers).toEqual(expect.arrayContaining(["Open settings", "History"]));
    expect(triggers).not.toContain("Delete account");
  });

  test("never follows the logout link", () => {
    expect(site.requests).not.toContain("/logout");
  });

  test("reports broken links as errors without stopping", () => {
    expect(manifest.errors).toContainEqual({ url: `${site.url}missing`, message: "HTTP 404" });
  });

  test("writes a valid manifest and one PNG per screen", async () => {
    const written = Manifest.parse(
      JSON.parse(await readFile(join(outDir, "manifest.json"), "utf8")),
    );

    expect(written.screens.map((screen) => screen.id)).toEqual(
      manifest.screens.map((screen) => screen.id),
    );
    const files = await readdir(join(outDir, "screens"));
    expect(files.toSorted()).toEqual(
      manifest.screens.map((screen) => `${screen.id}.png`).toSorted(),
    );
  });
});
