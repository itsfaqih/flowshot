import { copyFile, mkdir, rm, writeFile } from "node:fs/promises";
import { extname, join, resolve } from "node:path";
import { test as base, expect, mergeTests } from "@playwright/test";
import { test as flowshotTest } from "../packages/flowshot/src/playwright.ts";

const artifactsRoot = resolve(import.meta.dirname, "../e2e-artifacts");

const slug = (text: string): string =>
  text
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-|-$/g, "");

const env = (name: string): string => {
  const value = process.env[name];

  if (value === undefined) throw new Error(`${name} is not set; global setup did not run`);

  return value;
};

type Fixtures = {
  /** The viewer serving a crawl of the fixture site. */
  readonly viewerUrl: string;
  /** The viewer serving a directory with no crawl. */
  readonly emptyViewerUrl: string;
  /** The fixture site that was crawled. */
  readonly siteUrl: string;
  /** Runs `body` as a named report step, then saves and attaches a full-page screenshot. */
  readonly step: (title: string, body: () => Promise<void>) => Promise<void>;
};

const e2eTest = base.extend<Fixtures>({
  viewerUrl: async ({}, use) => use(env("FLOWSHOT_E2E_URL")),
  emptyViewerUrl: async ({}, use) => use(env("FLOWSHOT_E2E_EMPTY_URL")),
  siteUrl: async ({}, use) => use(env("FLOWSHOT_E2E_SITE_URL")),
  step: async ({ page }, use, testInfo) => {
    const dir = join(artifactsRoot, slug(testInfo.title));
    const writes = testInfo.repeatEachIndex === 0;

    if (writes) {
      await rm(dir, { recursive: true, force: true });
      await mkdir(dir, { recursive: true });
    }

    let count = 0;
    await use(async (title, body) => {
      await base.step(title, body);
      count += 1;
      const path = join(dir, `${String(count).padStart(2, "0")}-${slug(title)}.png`);

      const shot = await page.screenshot({
        fullPage: true,
        mask: [page.locator('input[type="password"]')],
      });

      if (writes) await writeFile(path, shot);
      await testInfo.attach(title, { body: shot, contentType: "image/png" });
    });
    const video = page.video();

    if (video === null || !writes) return;
    await page.context().close();
    const source = await video.path();
    const target = join(dir, `video${extname(source)}`);
    await copyFile(source, target);
    await testInfo.attach("video", { path: target, contentType: "video/webm" });
  },
});

/** The e2e fixtures plus flowshot's own Playwright fixture, so a spec can crawl the fixture site. */
export const test = mergeTests(e2eTest, flowshotTest);

export { expect };
