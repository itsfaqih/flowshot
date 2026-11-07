# Flows

The viewer draws a crawl as **flows**: trees of screens in which each screen sits under the screen that led to it.

## What `reachedFrom` records

Every screen in `manifest.json` (version 2) has a `reachedFrom` field:

- A **page** records the page whose link first queued its URL: `{ screenId, trigger: { role: "link", name } }`. The name is the link's `aria-label`, else its text (whitespace collapsed, at most 80 characters), else the URL's path. `screenId` is the screen that page was grouped into, so a link on `/blog` reports the screen that `/blog` and `/products` share.
- A **state** records the page it was opened on and the control that opened it, such as `{ role: "tab", name: "History" }`.
- `reachedFrom` is `null` only for a page no link led to: the start page, or the page a redirecting start URL landed on.

A URL that merges into an existing screen adds no edge. The screen keeps the source of the URL that created it.

## First discovery, not every link

Only the link that first queued a URL counts. Most sites repeat one navigation bar on every page, so recording every link would connect every page to every page and the tree would carry no information. The first discovery is the path the crawl actually took, which makes each flow a route a user can follow from the start page.

## Order

`manifest.screens` lists screens in the order the crawl created them: pages in visit order, each state right after the page it was found on. A screen's source therefore always comes before it, and siblings keep the order the crawl discovered them. `flowshot/flow` builds the trees from that order (`buildFlows`), filters them while keeping matching screens' ancestors as context (`filterFlows`), and walks them parent first (`flowOrder`), which is the order Previous and Next follow on a screen's page. A screen whose source is missing from the list, or listed after it, starts its own flow.

## How the viewer draws them

`apps/viewer/src/components/flow-tree.tsx` renders each flow as nested lists. A screen's children form a list to its right, top-aligned with it, and CSS pseudo-elements draw the connectors: a stub from the parent card, a spine down the children, and a stub into each child carrying the trigger's label. All lines sit at one height, `--flow-y`, the middle of a card's thumbnail, so they meet the cards without measuring the layout.
