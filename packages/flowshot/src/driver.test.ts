import { describe, expect, test } from "vite-plus/test";
import { runeTreeToA11yTree, runeTreeToActions, type RuneTreeDump } from "./driver.ts";

describe("Rune desktop tree conversion", () => {
  test("reconstructs nested hierarchy, preserves state flags and route markers, and drops inert/invisible subtrees", () => {
    const dump: RuneTreeDump = {
      viewport: [1280, 800],
      elements: [
        { path: "root", role: "group", key: "hq-root-ready", rect: [0, 0, 1280, 800], opacity: 1 },
        {
          path: "root/topbar",
          role: "toolbar",
          key: "hq-topbar",
          rect: [0, 0, 1280, 48],
          opacity: 1,
        },
        {
          path: "root/topbar/btn-filters",
          role: "button",
          key: "btn-filters",
          label: "Filters",
          rect: [10, 8, 80, 30],
          opacity: 1,
          focusable: true,
          expanded: true,
        },
        {
          path: "root/modal",
          role: "dialog",
          key: "hq-settings-modal",
          rect: [100, 100, 500, 400],
          opacity: 1,
        },
        {
          path: "root/modal/status",
          role: "status",
          key: "save-status",
          text: "Saved",
          rect: [120, 120, 100, 20],
          opacity: 1,
        },
        {
          path: "root/hidden-inert",
          role: "group",
          key: "inert-panel",
          rect: [10, 10, 200, 100],
          opacity: 1,
          inert: true,
        },
        {
          path: "root/hidden-inert/child-btn",
          role: "button",
          key: "dead-child-btn",
          label: "Child of inert",
          rect: [20, 20, 80, 30],
          opacity: 1,
          focusable: true,
        },
        {
          path: "root/invisible",
          role: "group",
          key: "zero-opacity-panel",
          rect: [10, 10, 200, 100],
          opacity: 0,
        },
        {
          path: "root/invisible/child-btn",
          role: "button",
          key: "hidden-child-btn",
          label: "Child of hidden",
          rect: [20, 20, 80, 30],
          opacity: 1,
          focusable: true,
        },
      ],
    };

    const tree = runeTreeToA11yTree(dump);
    const actions = runeTreeToActions(dump);

    expect(actions).toEqual([
      { kind: "tap", role: "button", name: "Filters", target: "btn-filters" },
    ]);

    expect(tree).toEqual([
      {
        role: "group",
        children: [
          {
            role: "toolbar",
            children: [{ role: "button", states: ["expanded"] }],
          },
          {
            role: "dialog",
            states: ["key:hq-settings-modal"],
            children: [{ role: "status", states: ["nonempty"] }],
          },
        ],
      },
    ]);
  });

  test("filters offscreen and scroll-clipped controls while keeping visible interactive controls", () => {
    const dump: RuneTreeDump = {
      viewport: [1280, 800],
      elements: [
        { path: "root", role: "group", key: "root", rect: [0, 0, 1280, 800], opacity: 1 },
        {
          path: "root/btn-settings",
          role: "button",
          key: "btn-settings",
          label: "Settings",
          rect: [1000, 10, 90, 30],
          opacity: 1,
          focusable: true,
        },
        {
          path: "root/btn-disabled",
          role: "button",
          key: "btn-disabled",
          label: "Disabled",
          rect: [900, 10, 90, 30],
          opacity: 1,
          focusable: true,
          disabled: true,
        },
        {
          path: "root/scroll",
          role: "region",
          key: "board-scroll",
          rect: [0, 60, 1280, 740],
          clips: true,
          opacity: 1,
        },
        {
          path: "root/scroll/card-visible",
          role: "button",
          key: "card-visible",
          label: "Open visible card",
          rect: [40, 120, 200, 40],
          opacity: 1,
          focusable: true,
        },
        {
          path: "root/scroll/card-below-fold",
          role: "button",
          key: "card-below-fold",
          label: "Open offscreen card",
          rect: [40, 2400, 200, 40],
          opacity: 1,
          focusable: true,
        },
        {
          path: "root/search-input",
          role: "textbox",
          key: "board-search",
          label: "Filter tasks",
          rect: [20, 60, 200, 30],
          opacity: 1,
          focusable: true,
        },
      ],
    };

    const actions = runeTreeToActions(dump);

    expect(actions).toEqual([
      { kind: "tap", role: "button", name: "Settings", target: "btn-settings" },
      { kind: "tap", role: "button", name: "Open visible card", target: "card-visible" },
    ]);
  });
});
