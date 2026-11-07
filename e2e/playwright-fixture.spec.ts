import { expect, test } from "./fixtures.ts";

test("a Playwright test crawls with its own browser context", async ({
  context,
  flowshot,
  siteUrl,
}, testInfo) => {
  await context.route("**/pricing", (route) => route.fulfill({ status: 503, body: "down" }));

  const manifest = await flowshot.crawl({ startUrl: siteUrl, maxPages: 6, states: false });

  expect(manifest.errors).toContainEqual({ url: `${siteUrl}pricing`, message: "HTTP 503" });
  expect(testInfo.attachments.map((attachment) => attachment.name)).toContain("flowshot manifest");
});
