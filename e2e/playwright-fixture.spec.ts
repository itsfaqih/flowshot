import { expect, test } from "../packages/flowshot/src/playwright.ts";

test("a Playwright test crawls with its own browser context", async ({
  context,
  flowshot,
}, testInfo) => {
  const site = process.env["FLOWSHOT_E2E_SITE_URL"];

  if (site === undefined)
    throw new Error("FLOWSHOT_E2E_SITE_URL is not set; global setup did not run");
  await context.route("**/pricing", (route) => route.fulfill({ status: 503, body: "down" }));

  const manifest = await flowshot.crawl({ startUrl: site, maxPages: 6, states: false });

  expect(manifest.errors).toContainEqual({ url: `${site}pricing`, message: "HTTP 503" });
  expect(testInfo.attachments.map((attachment) => attachment.name)).toContain("flowshot manifest");
});
