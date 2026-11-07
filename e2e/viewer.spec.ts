import { expect, test } from "./fixtures.ts";

test("user browses the screens of a crawl", async ({
  page,
  screenshotStep,
  viewerUrl,
  siteUrl,
}) => {
  const screens = page.getByRole("region", { name: "Screens" }).getByRole("listitem");
  const productCard = screens.filter({ hasText: "/products/:id" });

  await screenshotStep("open the gallery", async () => {
    await page.goto(viewerUrl);
    await expect(page.getByRole("heading", { level: 1 })).toContainText(new URL(siteUrl).host);
    await expect(productCard).toHaveCount(1);
    await expect(productCard.getByRole("img")).toHaveJSProperty("complete", true);
    await expect(page.getByText("1 URL failed during the crawl")).toBeVisible();
  });

  await screenshotStep("open the product template", async () => {
    await productCard.getByRole("link").click();
    await expect(page.getByRole("heading", { name: /Example URLs/ })).toContainText("(8)");
    await expect(page.getByRole("img").first()).toBeVisible();
  });

  await screenshotStep("see which product URLs were loaded", async () => {
    const examples = page.getByRole("region", { name: /Example URLs/ });
    await expect(examples.getByRole("listitem")).toHaveCount(5);
    await page.getByRole("button", { name: "Show all 8 URLs" }).click();
    await expect(examples.getByRole("listitem")).toHaveCount(8);
    await expect(examples.getByRole("listitem").filter({ hasText: /loaded$/ })).toHaveCount(2);
  });

  await screenshotStep("screenshotStep to the next screen and back to the gallery", async () => {
    const title = await page.getByRole("heading", { level: 1 }).textContent();
    await page.getByRole("link", { name: "Next" }).click();
    await expect(page.getByRole("heading", { level: 1 })).not.toHaveText(title ?? "");
    await page.getByRole("link", { name: "All screens" }).click();
    await expect(productCard).toBeVisible();
  });
});

test("user searches and filters screens", async ({ page, screenshotStep, viewerUrl }) => {
  const screens = page.getByRole("region", { name: "Screens" }).getByRole("listitem");
  const search = page.getByRole("searchbox", { name: "Search screens" });

  await screenshotStep("show only states", async () => {
    await page.goto(viewerUrl);
    await page.getByRole("button", { name: /^States/ }).click();
    await expect(screens.filter({ hasText: "Open settings" })).toHaveCount(1);
    await expect(screens.filter({ hasText: "/products/:id" })).toHaveCount(0);
  });

  await screenshotStep("search all screens for blog posts", async () => {
    await page.getByRole("button", { name: /^All/ }).click();
    await search.fill("/blog/");
    await expect(screens).toHaveCount(1);
    await expect(screens).toContainText("/blog/:param");
  });

  await screenshotStep("search for something that is not there", async () => {
    await search.fill("no such screen");
    await expect(page.getByRole("heading", { name: "No matching screens" })).toBeVisible();
  });
});

test("user opens the viewer before any crawl", async ({ page, screenshotStep, emptyViewerUrl }) => {
  await screenshotStep("see how to run a crawl", async () => {
    await page.goto(emptyViewerUrl);
    await expect(page.getByRole("heading", { name: "No crawl found" })).toBeVisible();
    await expect(page.getByText("flowshot crawl <url>", { exact: true })).toBeVisible();
  });
});
