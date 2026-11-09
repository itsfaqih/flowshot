# Flows

The viewer draws a crawl as **flows**: trees of screens in which each screen sits under the screen that led to it.

## What `reachedFrom` records

Every screen in `manifest.json` (version 2) has a `reachedFrom` field:

- A **page** records the page whose link first queued its URL: `{ screenId, trigger: { role: "link", name } }`. The name is the first of these that is not empty: the text of the elements its `aria-labelledby` points to, its `aria-label`, the text of the first heading inside it, its whole rendered text, or the URL's path. A card link usually wraps a tag, a heading, and a description, and the heading is what tells cards apart. Text is read as rendered (`innerText`), so a line break between block children becomes a space; whitespace is collapsed and the name is cut at 80 characters. `screenId` is the screen that page was grouped into, so a link on `/blog` reports the screen that `/blog` and `/products` share.
- A **state** records the page it was opened on and the control that opened it, such as `{ role: "tab", name: "History" }`.
- `reachedFrom` is `null` only for a page no link led to: the start page, or the page a redirecting start URL landed on.

A URL that merges into an existing screen adds no edge. The screen keeps the source of the URL that created it.

## First discovery, not every link

Only the link that first queued a URL counts. Most sites repeat one navigation bar on every page, so recording every link would connect every page to every page and the tree would carry no information. The first discovery is the path the crawl actually took, which makes each flow a route a user can follow from the start page.

## Order

`manifest.screens` lists screens in the order the crawl created them: pages in visit order, each state right after the page it was found on. A screen's source therefore always comes before it, and siblings keep the order the crawl discovered them. `flowshot/flow` builds the trees from that order (`buildFlows`), filters them while keeping matching screens' ancestors as context (`filterFlows`), walks them parent first (`flowOrder`), and finds a screen with its parent (`findFlowPlace`). A screen whose source is missing from the list, or listed after it, starts its own flow.

On a screen's page, Previous goes to the screen it was reached from, and Next lists the screens it leads to, each named by the trigger that reached it, in up to two lines. While a search or kind filter is active, Next keeps only the branches that lead to a match and says how many it hides.

## How the viewer draws them

`apps/viewer/src/components/flow-canvas.tsx` draws the flows with `@diagram/view`, the read-only WebGL2 canvas from the Diagram project. The component turns the filtered flows into plain data: one card per screen in flow order, and one edge from each screen to each child, labelled with the child's trigger. A child that is a state gets a dashed `state` edge; a page gets a solid `navigation` edge. The canvas lays the forest out left to right, pans and zooms, and makes every card a `treeitem` whose name says how it was reached. Clicking a card or pressing Enter on it opens the screen's page.

While a search or kind filter is active, matching screens get the accent ring and the ancestors kept for context are dimmed.

The package draws nothing of its own look; the viewer passes every colour and font as a theme. `apps/viewer/src/lib/canvas-theme.ts` names each canvas colour in the viewer's shadcn tokens, resolves them as the page currently does, and hands the canvas the `#rrggbbaa` values it takes. The component resolves them again whenever `prefers-color-scheme` changes, so the canvas follows light and dark mode with the rest of the viewer.

The package has no buttons either. The viewer draws Zoom out, Zoom in and Fit to view in the canvas's bottom-right corner and calls the view's `zoom` and `fit`. The view's own keys (`+`, `-`, `0`) still work. A browser without WebGL2 gets a short message in place of the canvas.

### Updating `@diagram/view`

The package is not published. The viewer depends on a packed tarball checked in at `vendor/diagram-view-<version>-<commit>.tgz`, where `<commit>` is the Diagram commit it was built from. The commit keeps each build's file name unique, so pnpm never reuses an older tarball of the same version. To take a newer build, run `vp run build`, then `vp pm pack --pack-destination <dir>` in the Diagram repo's `packages/view`, copy the tarball into `vendor/` with the commit added to its name, point `apps/viewer/package.json` at the new file, run `vp install`, and delete the old tarball.
