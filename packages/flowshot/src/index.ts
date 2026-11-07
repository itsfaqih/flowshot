import { openBrowser, type BrowserSource } from "./browser.ts";
import { crawl, type CrawlOptions } from "./crawl.ts";
import type { Manifest } from "./manifest.ts";

export {
  agentBrowserEndpoint,
  openBrowser,
  type BrowserSource,
  type OpenBrowser,
} from "./browser.ts";

export { crawl, crawlDefaults, type CrawlEvent, type CrawlOptions } from "./crawl.ts";

export {
  Manifest,
  Screen,
  manifestFileName,
  type Example,
  type Trigger,
  type CrawlError,
} from "./manifest.ts";

export { readManifest, type ManifestRead } from "./manifest-file.ts";

export { startViewer, type Viewer, type ViewerOptions } from "./server.ts";

/** Opens a browser from `source`, crawls, and closes it (or detaches, for an attached browser). */
export const crawlSite = async (
  options: CrawlOptions,
  source: BrowserSource = { kind: "launch" },
): Promise<Manifest> => {
  const browser = await openBrowser(source);

  try {
    return await crawl(browser.context, options);
  } finally {
    await browser.close();
  }
};
