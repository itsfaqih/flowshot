import { expect, test } from "./fixtures.ts";

test("user browses the screens of a crawl", async ({
  page,
  screenshotStep,
  viewerUrl,
  siteUrl,
}) => {
  const flows = page.getByRole("tree", { name: "Flows" });
  const productCard = flows.getByRole("treeitem", { name: /^Product 101,/ });

  await screenshotStep("open the gallery", async () => {
    await page.goto(viewerUrl);
    await expect(page.getByRole("heading", { level: 1 })).toContainText(new URL(siteUrl).host);
    await expect(productCard).toHaveCount(1);
    await expect
      .poll(() => productCard.locator("img").evaluate((img: HTMLImageElement) => img.naturalWidth))
      .toBeGreaterThan(0);
    await expect(page.getByText("1 URL failed during the crawl")).toBeVisible();
  });

  await screenshotStep("open the product template", async () => {
    await productCard.click();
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

  await screenshotStep("step back to the screen that led here, then to the gallery", async () => {
    await page.getByRole("link", { name: "Previous" }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Products");
    await page.getByRole("link", { name: "All screens" }).click();
    await expect(productCard).toBeVisible();
  });
});

test("user searches and filters screens", async ({ page, screenshotStep, viewerUrl }) => {
  const flows = page.getByRole("tree", { name: "Flows" });
  const search = page.getByRole("searchbox", { name: "Search screens" });

  await screenshotStep("show only states", async () => {
    await page.goto(viewerUrl);
    await page.getByRole("button", { name: /^States/ }).click();
    await expect(page.getByText("2 of 9 screens match")).toBeVisible();
    await expect(flows.getByRole("treeitem", { name: /^Home · Open settings,/ })).toBeVisible();
    await expect(flows.getByRole("treeitem", { name: /^Product 101,/ })).toHaveCount(0);
  });

  await screenshotStep("search all screens for blog posts", async () => {
    await page.getByRole("button", { name: /^All/ }).click();
    await search.fill("/blog/");
    await expect(page.getByText("1 of 9 screens match")).toBeVisible();
    await expect(flows.getByRole("treeitem", { name: /^hello-world,/ })).toBeVisible();
    await expect(flows.getByRole("treeitem", { name: /^About,/ })).toHaveCount(0);
  });

  await screenshotStep("search for something that is not there", async () => {
    await search.fill("no such screen");
    await expect(page.getByRole("heading", { name: "No matching screens" })).toBeVisible();
  });
});

test("user follows a crawl's flows", async ({ page, screenshotStep, viewerUrl }) => {
  const flows = page.getByRole("tree", { name: "Flows" });

  const product = flows.getByRole("treeitem", {
    name: /^Product 101, .*; reached by link “Product 101” from Products$/,
  });

  const history = flows.getByRole("treeitem", {
    name: /^About · History, .*; reached by tab “History” from About$/,
  });

  const next = page.getByRole("navigation", { name: /^Next/ });

  await screenshotStep("see each screen under the screen it was reached from", async () => {
    await page.goto(viewerUrl);
    await expect(product).toHaveAttribute("aria-level", "3");
    await expect(history).toHaveAttribute("aria-level", "3");
  });

  await screenshotStep("open a nested screen from the keyboard", async () => {
    await product.focus();
    await page.keyboard.press("Enter");
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Product 101");
    await expect(page.getByRole("link", { name: "Products", exact: true })).toBeVisible();
    await expect(page.getByText("link “Product 101”")).toBeVisible();
  });

  await screenshotStep("see that the flow ends here and step back to its source", async () => {
    await expect(next).toContainText(
      "End of this flow. The crawl reached no other screen from here.",
    );
    await page.getByRole("link", { name: "Previous" }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Products");
  });

  await screenshotStep("go back to the start and see every branch it leads to", async () => {
    await page.keyboard.press("ArrowLeft");
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Home");
    await expect(next.getByRole("list")).toMatchAriaSnapshot(`
      - list:
        - /children: equal
        - listitem:
          - link "Open settings"
        - listitem:
          - link "Products"
        - listitem:
          - link "About"
        - listitem:
          - link "Pricing"
        - listitem:
          - link "Terms"
    `);
  });

  await screenshotStep("follow a branch, then its first branch from the keyboard", async () => {
    await next.getByRole("link", { name: "About", exact: true }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("About");
    await page.keyboard.press("ArrowRight");
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("About · History");
  });

  await screenshotStep("see only the branches that lead to a search match", async () => {
    await page.goto(viewerUrl);
    await page.getByRole("searchbox", { name: "Search screens" }).fill("/blog/");
    await flows.getByRole("treeitem", { name: /^Home,/ }).click();
    await expect(page.getByRole("heading", { level: 1 })).toHaveText("Home");
    await expect(next.getByRole("listitem")).toHaveCount(1);
    await expect(next.getByRole("listitem").getByRole("link")).toHaveAccessibleName("Products");
    await expect(next).toContainText("4 more screens hidden by the filter.");
  });

  await screenshotStep("show every branch again", async () => {
    await next.getByRole("link", { name: "Show all" }).click();
    await expect(next.getByRole("listitem")).toHaveCount(5);
    await expect(next).not.toContainText("hidden by the filter");
  });
});

test("user opens the viewer before any crawl", async ({ page, screenshotStep, emptyViewerUrl }) => {
  await screenshotStep("see how to run a crawl", async () => {
    await page.goto(emptyViewerUrl);
    await expect(page.getByRole("heading", { name: "No crawl found" })).toBeVisible();
    await expect(page.getByText("flowshot crawl <url>", { exact: true })).toBeVisible();
  });
});
