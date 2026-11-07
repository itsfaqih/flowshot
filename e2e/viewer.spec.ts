import { expect, test } from "./fixtures.ts";

test("user browses the screens of a crawl", async ({
  page,
  screenshotStep,
  viewerUrl,
  siteUrl,
}) => {
  const flows = page.getByRole("region", { name: "Flows" });
  const productLink = flows.getByRole("link", { name: "Product 101", exact: true });

  await screenshotStep("open the gallery", async () => {
    await page.goto(viewerUrl);
    await expect(page.getByRole("heading", { level: 1 })).toContainText(new URL(siteUrl).host);
    await expect(productLink).toHaveCount(1);
    await expect(flows.getByRole("img", { name: "Product 101" })).toHaveJSProperty(
      "complete",
      true,
    );
    await expect(page.getByText("1 URL failed during the crawl")).toBeVisible();
  });

  await screenshotStep("open the product template", async () => {
    await productLink.click();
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
    await expect(productLink).toBeVisible();
  });
});

test("user searches and filters screens", async ({ page, screenshotStep, viewerUrl }) => {
  const flows = page.getByRole("region", { name: "Flows" });
  const search = page.getByRole("searchbox", { name: "Search screens" });

  await screenshotStep("show only states", async () => {
    await page.goto(viewerUrl);
    await page.getByRole("button", { name: /^States/ }).click();
    await expect(page.getByText("2 of 9 screens match")).toBeVisible();
    await expect(flows.getByRole("link", { name: "Home · Open settings" })).toBeVisible();
    await expect(flows.getByRole("link", { name: "Product 101" })).toHaveCount(0);
  });

  await screenshotStep("search all screens for blog posts", async () => {
    await page.getByRole("button", { name: /^All/ }).click();
    await search.fill("/blog/");
    await expect(page.getByText("1 of 9 screens match")).toBeVisible();
    await expect(flows.getByRole("link", { name: "hello-world" })).toBeVisible();
    await expect(flows.getByRole("link", { name: "About" })).toHaveCount(0);
  });

  await screenshotStep("search for something that is not there", async () => {
    await search.fill("no such screen");
    await expect(page.getByRole("heading", { name: "No matching screens" })).toBeVisible();
  });
});

test("user follows a crawl's flows", async ({ page, screenshotStep, viewerUrl }) => {
  const flows = page.getByRole("region", { name: "Flows" });
  const fromProducts = flows.getByRole("list", { name: "Screens reached from Products" });
  const fromAbout = flows.getByRole("list", { name: "Screens reached from About" });

  await screenshotStep("see each screen under the screen it was reached from", async () => {
    await page.goto(viewerUrl);
    await expect(fromProducts.getByRole("link", { name: "Product 101" })).toBeVisible();
    await expect(fromProducts.getByText("link “Product 101”")).toBeVisible();
    await expect(fromAbout.getByRole("link", { name: "About · History" })).toBeVisible();
    await expect(fromAbout.getByText("tab “History”")).toBeVisible();
  });

  await screenshotStep("open a nested screen", async () => {
    await fromProducts.getByRole("link", { name: "Product 101" }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Product 101");
    await expect(page.getByRole("link", { name: "Products", exact: true })).toBeVisible();
    await expect(page.getByText("link “Product 101”")).toBeVisible();
  });

  await screenshotStep("step to the next screen in flow order", async () => {
    await page.getByRole("link", { name: "Next" }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("hello-world");
    await expect(page.getByText("5 of 9")).toBeVisible();
  });
});

test("user opens the viewer before any crawl", async ({ page, screenshotStep, emptyViewerUrl }) => {
  await screenshotStep("see how to run a crawl", async () => {
    await page.goto(emptyViewerUrl);
    await expect(page.getByRole("heading", { name: "No crawl found" })).toBeVisible();
    await expect(page.getByText("flowshot crawl <url>", { exact: true })).toBeVisible();
  });
});
