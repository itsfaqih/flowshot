import { describe, expect, test } from "vite-plus/test";
import { buildFlows, filterFlows, findFlowPlace, flowOrder } from "./flow.ts";
import type { Reach, Screen } from "./manifest.ts";

const base = (id: string) => ({
  id,
  title: id,
  urlPattern: `/${id}`,
  structureHash: id,
  image: `screens/${id}.png`,
  examples: [{ url: `http://site.test/${id}`, visited: true }],
});

const page = (id: string, reachedFrom: Reach | null): Screen => ({
  ...base(id),
  kind: "page",
  reachedFrom,
});

const state = (id: string, reachedFrom: Reach): Screen => ({
  ...base(id),
  kind: "state",
  reachedFrom,
});

const home = page("home", null);

const settings = state("settings", {
  screenId: "home",
  trigger: { role: "button", name: "Open settings" },
});

const products = page("products", {
  screenId: "home",
  trigger: { role: "link", name: "Products" },
});

const about = page("about", { screenId: "home", trigger: { role: "link", name: "About" } });

const history = state("history", {
  screenId: "about",
  trigger: { role: "tab", name: "History" },
});

const product = page("product", {
  screenId: "products",
  trigger: { role: "link", name: "Product 101" },
});

const crawl = [home, settings, products, about, history, product];

describe("buildFlows", () => {
  test("nests each screen under the screen it was reached from, siblings in manifest order", () => {
    expect(buildFlows(crawl)).toEqual([
      {
        screen: home,
        matched: true,
        children: [
          { screen: settings, matched: true, children: [] },
          {
            screen: products,
            matched: true,
            children: [{ screen: product, matched: true, children: [] }],
          },
          {
            screen: about,
            matched: true,
            children: [{ screen: history, matched: true, children: [] }],
          },
        ],
      },
    ]);
  });

  test("starts a separate flow at a screen whose source is not in the manifest", () => {
    const orphan = page("orphan", {
      screenId: "gone",
      trigger: { role: "link", name: "Gone" },
    });

    expect(buildFlows([home, orphan])).toEqual([
      { screen: home, matched: true, children: [] },
      { screen: orphan, matched: true, children: [] },
    ]);
  });

  test("starts a separate flow at a screen whose source is listed after it", () => {
    const first = page("first", {
      screenId: "second",
      trigger: { role: "link", name: "First" },
    });

    const second = page("second", {
      screenId: "first",
      trigger: { role: "link", name: "Second" },
    });

    expect(buildFlows([first, second])).toEqual([
      {
        screen: first,
        matched: true,
        children: [{ screen: second, matched: true, children: [] }],
      },
    ]);
  });
});

describe("filterFlows", () => {
  test("keeps matching screens with their ancestors, marking the ancestors as context", () => {
    expect(filterFlows(buildFlows(crawl), (candidate) => candidate.kind === "state")).toEqual([
      {
        screen: home,
        matched: false,
        children: [
          { screen: settings, matched: true, children: [] },
          {
            screen: about,
            matched: false,
            children: [{ screen: history, matched: true, children: [] }],
          },
        ],
      },
    ]);
  });

  test("keeps a matching parent's children only when they match too", () => {
    expect(filterFlows(buildFlows(crawl), (candidate) => candidate.id === "about")).toEqual([
      {
        screen: home,
        matched: false,
        children: [{ screen: about, matched: true, children: [] }],
      },
    ]);
  });

  test("drops every flow when nothing matches", () => {
    expect(filterFlows(buildFlows(crawl), () => false)).toEqual([]);
  });
});

describe("flowOrder", () => {
  test("lists each screen before its children, and a child's whole flow before the next sibling", () => {
    expect(flowOrder(buildFlows(crawl)).map((node) => node.screen.id)).toEqual([
      "home",
      "settings",
      "products",
      "product",
      "about",
      "history",
    ]);
  });
});

describe("findFlowPlace", () => {
  test("finds a root screen with no parent", () => {
    const place = findFlowPlace(buildFlows(crawl), "home");

    expect(place?.node.screen).toBe(home);
    expect(place?.parent).toBeUndefined();
  });

  test("finds a nested screen with the screen it was reached from and the screens it leads to", () => {
    const place = findFlowPlace(buildFlows(crawl), "products");

    expect(place?.parent?.screen).toBe(home);
    expect(place?.node.children.map((child) => child.screen.id)).toEqual(["product"]);
  });

  test("finds a leaf two levels down under its own parent", () => {
    const place = findFlowPlace(buildFlows(crawl), "history");

    expect(place?.parent?.screen).toBe(about);
    expect(place?.node.children).toEqual([]);
  });

  test("finds nothing for a screen the flows do not hold", () => {
    expect(findFlowPlace(buildFlows(crawl), "gone")).toBeUndefined();
  });

  test("in filtered flows, lists only the children the filter kept", () => {
    const flows = filterFlows(buildFlows(crawl), (candidate) => candidate.kind === "state");

    expect(findFlowPlace(flows, "home")?.node.children.map((child) => child.screen.id)).toEqual([
      "settings",
      "about",
    ]);
    expect(findFlowPlace(flows, "products")).toBeUndefined();
  });
});
