import { join } from "node:path";
import { test as base } from "@playwright/test";
import { crawl, type CrawlOptions } from "./crawl.ts";
import { manifestFileName, type Manifest } from "./manifest.ts";

export type FixtureCrawlOptions = Omit<CrawlOptions, "startUrl" | "outDir"> & {
  /** Start URL, resolved against the project's `baseURL`. Defaults to `baseURL` itself. */
  readonly startUrl?: string | undefined;
  /** Defaults to `flowshot/` in the test's output directory. */
  readonly outDir?: string | undefined;
};

export type Flowshot = {
  /** Crawls in the test's own browser context, so cookies, storage and routes set up by the test apply. */
  readonly crawl: (options?: FixtureCrawlOptions) => Promise<Manifest>;
};

export const test = base.extend<{ flowshot: Flowshot }>({
  flowshot: async ({ context, baseURL }, use, testInfo) => {
    await use({
      crawl: async (options = {}) => {
        const target = options.startUrl ?? baseURL;

        if (target === undefined)
          throw new Error("flowshot.crawl needs a startUrl or a baseURL in the Playwright config");
        const outDir = options.outDir ?? testInfo.outputPath("flowshot");

        const manifest = await crawl(context, {
          ...options,
          startUrl: new URL(target, baseURL).href,
          outDir,
        });

        await testInfo.attach("flowshot manifest", {
          path: join(outDir, manifestFileName),
          contentType: "application/json",
        });

        return manifest;
      },
    });
  },
});

export { expect } from "@playwright/test";
