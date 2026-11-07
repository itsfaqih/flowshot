# Template-aware site screenshots: feasibility and prior art

Research date: 2026-11-07. Playwright version at time of writing: v1.65.0 (released 2026-11-05, per `gh release list -R microsoft/playwright`).

Notation: **[S]** means the claim is backed by the cited source. **[I]** means it is my own inference or design proposal. Source code citations use commit permalinks where possible, with file and line.

## Summary

flowshot is feasible, and no existing tool does all of it. The parts exist separately:

- **Crawling UI states, including clicks without URL change**, is solved research. Crawljax builds a state-flow graph by firing events on candidate clickables and comparing DOMs **[S]** ([Mesbah et al. 2012](https://people.ece.ubc.ca/amesbah/resources/papers/tweb-final.pdf)).
- **"Same page, different data"** has a name in the literature: the _Nd2 dynamic-data near-duplicate_, "both states of the pair are generated from the same template and populated with dynamic data" **[S]** ([Yandrapally et al., ICSE 2020](https://people.ece.ubc.ca/amesbah/resources/papers/icse20.pdf), Sec. 5.2.3). In their hand-labelled sample it was 219 of 275 near-duplicate pairs **[S]**, so it is the dominant case.
- **No single similarity threshold works across apps.** The same study tested 10 techniques (DOM, text hash, and visual) and found that "even with the best thresholds, no algorithm is able to accurately detect all functional near-duplicates" **[S]**. App-specific thresholds improved model F1 by 34% on average **[S]**.
- **A threshold-free approach exists.** FragGen splits a page into fragments, and calls two fragments Nd2 when their text-and-attribute-stripped DOM is equal but the screenshots differ **[S]** ([Yandrapally & Mesbah, TSE](https://arxiv.org/pdf/2110.14043), Algorithm 1).
- **Visual testing tools do not dedupe by template.** Percy, Chromatic, Argos, Lost Pixel and BackstopJS screenshot what you list or what your tests visit. Their docs describe no template grouping **[S]** (see Q1).
- **AI explorers do not dedupe by template either.** WebExplor treats different URLs as different states by construction **[S]** ([Zheng et al., ICSE 2021](https://arxiv.org/pdf/2103.06018), Algorithm 2 line 5). browser-use, Stagehand and Playwright MCP are action layers with no state model in their READMEs **[S]**.

Recommendation **[I]**: build flowshot as a library and CLI on the `playwright` package, with an optional `@playwright/test` fixture. Use a layered dedup key. First, the framework route pattern when one is known; then a URL-shape heuristic; then a _structure_ fingerprint from Playwright's aria snapshot with names stripped and repeated siblings collapsed. Use a visual hash only to break ties. Show ambiguous merges to a human or an LLM rather than tuning one global threshold. The research above predicts that a global threshold will fail.

---

## Q1. Prior art

### Crawljax (research crawler, Java/WebDriver)

- **What it does [S].** Crawljax infers a state-flow graph of an Ajax app. It scans the DOM for candidate clickables (by default elements such as `A`, `BUTTON`, `INPUT type=submit`), fires events, and calls an element a clickable "if and only if" the DOM differs after the event ([TWEB 2012](https://people.ece.ubc.ca/amesbah/resources/papers/tweb-final.pdf), Sec. 3.3, Definition 2). New states are compared against every visited state, and similar ones are merged (Sec. 3.4).
- **How it compares states [S].** The paper describes two mechanisms. One is a Levenshtein edit distance over the DOM with a threshold τ. The other is a chain of "oracle comparators", each filtering part of the DOM. For example, a date comparator strips timestamps so two otherwise equal states merge (Sec. 3.4). In code, a state's identity is the hash of its `strippedDom`, the DOM after comparators run ([`StateVertexImpl.java:111-119`](https://github.com/crawljax/crawljax/blob/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/core/state/StateVertexImpl.java#L111-L119)).
- **Template-level stripping exists [S].** `PlainStructureComparator` removes all attributes and all text content with two regexes, leaving tag structure only ([`PlainStructureComparator.java:18-38`](https://github.com/crawljax/crawljax/blob/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/oraclecomparator/comparators/PlainStructureComparator.java#L18-L38)). Two product pages with the same markup but different data hash the same, provided their lists have the same length.
- **Pluggable near-duplicate abstractions [S].** The `StateVertex` interface has `inThreshold`, `getDist` and `hasNearDuplicate` ([`StateVertex.java:76-92`](https://github.com/crawljax/crawljax/blob/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/core/state/StateVertex.java#L76-L92)). The repo ships implementations for RTED and APTED tree edit distance, Levenshtein, TLSH, SSIM, PDiff, SIFT, color histograms, several image hashes (pHash, dHash, block mean), and a FragGen hybrid ([`stateabstractions/`](https://github.com/crawljax/crawljax/tree/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/stateabstractions)). RTED treats states within the threshold as equal ([`RTEDStateVertexImpl.java:30-65`](https://github.com/crawljax/crawljax/blob/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/stateabstractions/dom/RTEDStateVertexImpl.java#L30-L65)).
- **Screenshots [S].** The `crawloverview-plugin` writes per-state screenshots ([`plugins/crawloverview-plugin`](https://github.com/crawljax/crawljax/tree/5771f6161c645c75f710a8cdc14e3c6898727e06/plugins/crawloverview-plugin)). Crawljax has a plugin interface with hooks such as `OnNewStatePlugin` and `OnRevisitStatePlugin` ([`core/plugin/`](https://github.com/crawljax/crawljax/tree/5771f6161c645c75f710a8cdc14e3c6898727e06/core/src/main/java/com/crawljax/core/plugin)).
- **Template dedup? Partly.** Equality by stripped DOM or a distance threshold covers some Nd2 cases. It is closest to flowshot in design.
- **Status [S].** The last commit on the default branch is from 2023-06-19 (`git log` on a fresh clone, commit `5771f61`). It is Java and Selenium WebDriver based, not Playwright.

### Playwright's own features

- **Codegen [S]** records actions you perform and writes test code with resilient locators ([codegen](https://playwright.dev/docs/codegen), [`docs/src/codegen.md:8-10`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/codegen.md)). It is a human-driven recorder, not an explorer.
- **Test agents [S].** Since v1.56, Playwright ships planner, generator and healer agent definitions. "Planner agent explores your app and produces a test plan" in Markdown, starting from a seed test ([test agents](https://playwright.dev/docs/test-agents), [`docs/src/test-agents-js.md:12,59`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/test-agents-js.md)). This is LLM exploration that produces tests, not screenshots, and it has no template dedup.
- **`toHaveScreenshot` [S]** compares against a stored baseline with the [pixelmatch](https://github.com/mapbox/pixelmatch) library, with `threshold` measured in YIQ color space ([visual comparisons](https://playwright.dev/docs/test-snapshots), [`test-snapshots-js.md:97`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/test-snapshots-js.md)). It is regression diffing of the same screen over time, not similarity across screens.
- **Aria snapshots [S].** `locator.ariaSnapshot()` (v1.49) returns a YAML accessibility tree of roles, names and attributes ([Locator.ariaSnapshot](https://playwright.dev/docs/api/class-locator#locator-aria-snapshot)). `page.ariaSnapshot()` (v1.59) and `locator.ariaSnapshotJSON()` / `page.ariaSnapshotJSON()` (v1.63, JS only) return the same tree as JSON nodes with `role`, `name`, `text`, `children`, state flags, and optional `box` ([`class-page.md:4442-4510`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/api/class-page.md), [`class-locator.md:243-295`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/api/class-locator.md)). The `mode: "ai"` variant adds element refs, `cursor: "pointer"` on clickable elements, and iframe content.
- **`toMatchAriaSnapshot` [S]** matches a _template_: names can be omitted or given as regexes, and children match by subset unless `/children: equal` or `deep-equal` is set. Matching is order-sensitive ([aria snapshots](https://playwright.dev/docs/aria-snapshots), [`aria-snapshots.md:216-300`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/aria-snapshots.md)). This is close to the idea of a page template, but Playwright exposes it as an assertion, not as a clustering function.
- **`page.route` [S]** intercepts network requests by URL pattern ([Page.route](https://playwright.dev/docs/api/class-page#page-route)).

### Scrapy and Crawlee (URL crawlers)

- **Scrapy [S]** drops a request when its fingerprint has been seen. The default fingerprint is a SHA1 of the canonical URL (`w3lib.url.canonicalize_url`), method and body ([`utils/request.py:125-140`](https://github.com/scrapy/scrapy/blob/1bc0473909e4e5a3d0b62710715b6383c5641765/scrapy/utils/request.py#L125-L140), [`dupefilters.py:72-140`](https://github.com/scrapy/scrapy/blob/1bc0473909e4e5a3d0b62710715b6383c5641765/scrapy/dupefilters.py#L72-L140)). A custom fingerprinter is set with `REQUEST_FINGERPRINTER_CLASS` (`dupefilters.py:113`). Dedup is by URL, not by template.
- **Crawlee [S]** dedupes requests by `uniqueKey`, which you can set yourself or let Crawlee derive from the URL. "Two requests with the same `uniqueKey` are considered as pointing to the same web resource" ([`request.ts:85-88`](https://github.com/apify/crawlee/blob/31467aada097da7acd3a25dc0e6d06ad8fa2a5d9/packages/core/src/request.ts#L85-L88)). `enqueueLinks` accepts globs, regexps, `exclude`, `limit`, and a `transformRequestFunction` that can rewrite or skip each request ([`enqueue-links.ts:28,79,109`](https://github.com/apify/crawlee/blob/31467aada097da7acd3a25dc0e6d06ad8fa2a5d9/packages/basic-crawler/src/internals/enqueue-links/enqueue-links.ts)). `enqueueLinksByClickingElements` clicks elements and intercepts the navigations they trigger, for links that live in click handlers ([`click-elements.ts:174-214`](https://github.com/apify/crawlee/blob/31467aada097da7acd3a25dc0e6d06ad8fa2a5d9/packages/playwright-crawler/src/internals/enqueue-links/click-elements.ts#L174-L214)).
- **Template dedup? No, but it is easy to bolt on [I].** A `transformRequestFunction` that sets `uniqueKey` to a URL pattern (for example `/products/:id`) gives "one request per pattern" for free. It only covers URL-level templates, not in-page states.

### Visual testing services

| Tool       | What decides which screens are captured                                                                                                                                                                                                                                                                                                                                                                                                                                                   | Template dedup?                                                                                                                                                                                                                                                                       |
| ---------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Percy CLI  | `percy snapshot <dir\|file\|sitemap>` with `--include`/`--exclude` globs ([`cli-snapshot/README.md:11-47`](https://github.com/percy/cli/blob/master/packages/cli-snapshot/README.md)) **[S]**                                                                                                                                                                                                                                                                                             | Not described **[S]**                                                                                                                                                                                                                                                                 |
| Chromatic  | Storybook stories, or a Playwright `test` fixture that archives DOM, styles and assets at the end of each test, plus `takeSnapshot` mid-test ([`playwright/setup.mdx:25,206`](https://github.com/chromaui/chromatic-docs/blob/380cdd4892697671a8d4af80ed3d5470ee51a361/src/content/playwright/setup.mdx), [`targeted-snapshots.md:10-25`](https://github.com/chromaui/chromatic-docs/blob/380cdd4892697671a8d4af80ed3d5470ee51a361/src/content/playwright/targeted-snapshots.md)) **[S]** | No. TurboSnap skips stories whose _code_ dependency graph did not change ([`turbosnap.mdx:9-19`](https://github.com/chromaui/chromatic-docs/blob/380cdd4892697671a8d4af80ed3d5470ee51a361/src/content/turbosnap/turbosnap.mdx)). That dedupes by code change, not by template **[S]** |
| Argos      | `argosScreenshot(page, name)` calls in Playwright tests, plus a reporter ([`packages/playwright/README.md:53-62`](https://github.com/argos-ci/argos-javascript/blob/main/packages/playwright/README.md)) **[S]**                                                                                                                                                                                                                                                                          | Not described **[S]**                                                                                                                                                                                                                                                                 |
| Lost Pixel | Storybook, Ladle or Histoire builds, or "Pages": you provide paths to test ([`README.md:57-65`](https://github.com/lost-pixel/lost-pixel/blob/main/README.md)) **[S]**                                                                                                                                                                                                                                                                                                                    | Not described **[S]**                                                                                                                                                                                                                                                                 |
| BackstopJS | A `scenarios` array with `url`, `label`, and interaction options such as `clickSelector`, `hideSelectors`, `onReadyScript` ([`README.md:127-190`](https://github.com/garris/BackstopJS/blob/master/README.md)) **[S]**                                                                                                                                                                                                                                                                    | Not described **[S]**                                                                                                                                                                                                                                                                 |

All five take screenshots of an input list. flowshot's contribution would be to _produce_ that list. Its output could feed any of them **[I]**.

### Storybook-style approaches

Storybook, Ladle and Histoire enumerate components and states by hand-written stories. Lost Pixel and Chromatic consume those builds (above). This sidesteps the template problem: a "ProductPage" story _is_ the template, rendered with fixture data **[I]**. It needs the app to be built in isolation, which is the opposite of black-box crawling.

### AI-driven explorers

- **WebExplor [S]** ([Zheng et al., ICSE 2021](https://arxiv.org/pdf/2103.06018)) uses curiosity-driven reinforcement learning and builds a DFA of states. State abstraction: if URLs differ, the states are different. If URLs match, it compares tag sequences with gestalt pattern matching against a threshold (Algorithm 2, Sec. "State Abstraction"). It fills inputs with random W3C-valid values. **It does not merge /products/1 and /products/2** **[S]**.
- **browser-use [S]**, "the open-source browser agent", runs a task with any LLM ([README](https://github.com/browser-use/browser-use/blob/main/README.md)). **Stagehand [S]** offers `act`, `extract`, `observe` and `agent` primitives over Playwright ([README](https://github.com/browserbase/stagehand/blob/main/README.md)). **Playwright MCP [S]** exposes the browser to LLMs through "structured accessibility snapshots", with `browser_snapshot` and `browser_take_screenshot` tools ([README](https://github.com/microsoft/playwright-mcp/blob/main/README.md)). None of their READMEs describe a state graph or template dedup **[S]**. They are useful as the _actor_ inside flowshot's loop (form filling, deciding what is safe to click), not as the crawler **[I]**.
- **Android GUI explorers.** DroidBot hashes a "content-free" state string: the foreground activity plus a _sorted set_ of `(class, resource_id)` signatures, ignoring text ([`device_state.py:127-145, 256-268`](https://github.com/honeynet/droidbot/blob/cc4cc93cc53941ccc188c59ef45ab173e2347113/droidbot/device_state.py#L127-L145)) **[S]**. Because it is a set, ten list rows and three list rows produce the same signature **[I, follows from the code]**. Firebase Robo test "analyzes the structure of your app's UI and then explores it methodically", reports the number of "distinct screens", draws a crawl graph with screens as nodes and actions as edges, and supports test-account sign-in and predefined text input ([Robo test docs](https://firebase.google.com/docs/test-lab/android/robo-ux-test)) **[S]**. The page does not say how it decides that two screens are distinct. APE (Gu et al., ICSE 2019) refines its GUI abstraction at runtime instead of fixing it up front ([ICSE page](https://2019.icse-conferences.org/details/icse-2019-Technical-Papers/75/Practical-GUI-Testing-of-Android-Applications-via-Model-Abstraction-and-Refinement), [code](https://github.com/tianxiaogu/ape)). I read only the abstract-level description; the full PDF did not download.

---

## Q2. Detecting "same page, different data"

### What the research says overall

- The ICSE 2020 study defines three near-duplicate types **[S]** ([Yandrapally et al.](https://people.ece.ubc.ca/amesbah/resources/papers/icse20.pdf), Sec. 5.2.3):
  - **Nd1, cosmetic:** ads or background images change.
  - **Nd2, dynamic data:** the same template filled with different data. This is flowshot's target.
  - **Nd3, duplication:** extra elements that repeat functionality already on the page, such as one more list row.
- In 1,000 hand-labelled pairs from Crawljax crawls of 1,031 sites, they found 441 clones, 275 near-duplicates (45 Nd1, 219 Nd2, 11 Nd3), and 284 distinct pairs **[S]**.
- **Pair classification [S]:** PDiff, a visual technique, was best with F1 0.60. Five of the top six techniques were visual. SimHash was worst, with F1 0.17 on the held-out subject set (Sec. 6.3.3).
- **Crawl model quality [S]:** RTED tree edit distance was best, with an average F1 of 0.62, 29% better than Levenshtein. Visual techniques were slower and did worse inside a crawl than in pair classification (Sec. 7, Table 8). RTED's model F1 fell from 0.95 early in the crawl to 0.45 at the end, as near-duplicates accumulated (Sec. 1).
- **Thresholds [S]:** optimal thresholds vary by app, and "universal thresholds that can classify any given state-pair may not be feasible" (Sec. 6.3.3). Nd3 overlaps with distinct pairs, and no threshold separates them (Sec. 7.2).
- **Follow-ups [S]:** tree kernels ([Corazza et al., arXiv 2108.13322](https://arxiv.org/pdf/2108.13322)) and Siamese transformer embeddings, WebEmbed, which reports a 56% average F1 improvement on nine apps ([Kanaththage et al., arXiv 2306.07400](https://arxiv.org/pdf/2306.07400)).

### Technique by technique

**1. URL pattern clustering**

- **Heuristic segment typing [I].** Treat path segments that are integers, UUIDs, long hex strings, dates, or slugs as parameters. This is cheap and needs no page load. It fails on slugs that look like words (`/about` vs `/alice`), on query-string routing, and on SPAs that never change the URL.
- **Learned URL rules [S].** Search-engine work learns URL rewrite rules from crawl logs: DustBuster ("Do not crawl in the DUST", [Bar-Yossef, Keidar, Schonfeld, WWW 2007](https://doi.org/10.1145/1242572.1242588)) and Koppula et al. ([WSDM 2010](https://doi.org/10.1145/1718487.1718535)). Caveat: those papers target _duplicate content_ under different URLs, the opposite of flowshot's need (same template, different content). I could not download either PDF from this machine, so I rely on their DOI records and abstracts.
- **Framework route manifests [S]**, which give ground truth when available:
  - **Next.js:** `.next/routes-manifest.json` (`ROUTES_MANIFEST` in [`constants.ts:99`](https://github.com/vercel/next.js/blob/f4294f6e4286251d399780ebb554a0ff9274c8f4/packages/next/src/shared/lib/constants.ts#L99)) has `staticRoutes` and `dynamicRoutes`. Each entry has `page`, `regex`, `namedRegex` and `routeKeys` ([`build/index.ts:574-615`](https://github.com/vercel/next.js/blob/f4294f6e4286251d399780ebb554a0ff9274c8f4/packages/next/src/build/index.ts#L574-L615)). On a running Pages Router site, the `__NEXT_DATA__` payload carries `page`, the route pattern ([`shared/lib/utils.ts:88-91`](https://github.com/vercel/next.js/blob/f4294f6e4286251d399780ebb554a0ff9274c8f4/packages/next/src/shared/lib/utils.ts#L88-L91)). These are build internals, not documented public API, so they can change between versions **[I]**.
  - **SvelteKit:** adapters receive `builder.routes: RouteDefinition[]`, each with `id`, `pattern: RegExp` and `segments` ([`public.d.ts:173, 728-741`](https://github.com/sveltejs/kit/blob/5c7f430b99c792a5b030e90d5cf2cf4f3c1fc836/packages/kit/src/exports/public.d.ts#L728-L741)).
  - **React Router:** route config uses `:param` segments ([routing docs](https://github.com/remix-run/react-router/blob/main/docs/start/framework/routing.md)). `matchRoutes` matches a location against the route tree, and `useMatches` returns each match's route `id` and `params` in data routers ([matchRoutes](https://github.com/remix-run/react-router/blob/main/docs/api/utils/matchRoutes.md), [useMatches](https://github.com/remix-run/react-router/blob/main/docs/api/hooks/useMatches.md)).
  - **Nuxt:** `pages/[id].vue` creates a dynamic parameter, and `extendPages` lets a module read and alter the page list ([pages docs](https://github.com/nuxt/nuxt/blob/main/docs/2.directory-structure/1.app/1.pages.md), [kit pages](https://github.com/nuxt/nuxt/blob/main/docs/4.api/5.kit/7.pages.md)).
- **sitemap.xml [S]** lists `<loc>` URLs with optional `lastmod`, `changefreq` and `priority`, up to 50,000 URLs per file ([sitemaps.org protocol](https://www.sitemaps.org/protocol.html)). It gives seeds, not templates.
- **URLPattern [S]** is a web platform primitive "for matching URLs based on a convenient pattern syntax" ([URLPattern spec](https://urlpattern.spec.whatwg.org/)). It is a natural format for storing inferred patterns such as `/products/:id` **[I]**.
- **Edge cases [I].**
  - Varying list lengths, empty states and personalization are invisible to URL clustering. `/products/1` with no reviews and `/products/2` with reviews share a pattern, which is correct as a template but loses the "empty reviews" variant.
  - Conditional sections can make one URL pattern hide two real templates, for example `/item/:id` rendering either a product or a bundle.

**2. DOM structure fingerprinting**

- **Strip text and attributes, then hash or compare [S].** This is Crawljax's `PlainStructureComparator` (cited above). FragGen's structural check also uses "the nodes on the DOM subtree of the fragment after pruning textual content and attributes" ([arXiv 2110.14043](https://arxiv.org/pdf/2110.14043), Sec. on fragment comparison).
- **Tree edit distance [S].** RTED/APTED give a distance rather than a hash. Crawljax ships both. RTED performed best in crawl-model quality (above). Cost: pairwise comparison against every known state, which is slow on big DOMs **[I]**.
- **Tag-sequence similarity [S].** WebExplor uses gestalt pattern matching on tag sequences, with a threshold.
- **SimHash / MinHash [S].** SimHash was designed for web-scale near-duplicate _content_ detection ([Manku, Jain, Das Sarma, WWW 2007](https://doi.org/10.1145/1242572.1242592); I did not retrieve the PDF). In the ICSE 2020 study it scored worst at separating states _within one app_ (F1 0.17).
- **Edge cases [I].**
  - Lists of varying length change an exact hash and inflate edit distance. Fix by collapsing runs of sibling subtrees that have the same shape into a single "repeated" node before hashing. DroidBot gets a similar effect with set semantics.
  - Conditional sections (an "out of stock" banner) produce a real structural difference. FragGen calls this Nd3 if the changed nodes map to an equivalent existing fragment, and distinct otherwise **[S]**.
  - Empty states usually _are_ a different structure, which is often what you want as a separate screenshot.
  - CSS-in-JS class hashes, A/B test wrappers and ad slots add noise. Stripping attributes removes the class noise but not the extra wrapper elements.

**3. Accessibility tree fingerprinting**

- **[S]** `ariaSnapshotJSON()` gives a tree of `{role, name, text, children, checked, level, ...}` nodes (see Q1). Dropping `name`, `text` and value properties leaves a role tree. Keeping `level` and state flags keeps meaningful structure such as heading levels.
- **[I] Pros:**
  - It ignores purely presentational `div` soup and class names.
  - It is stable across CSS refactors.
  - It is smaller than the DOM, so hashing and edit distance are cheaper.
  - It matches how Playwright MCP and the test agents already "see" pages.
- **[I] Cons:**
  - Sites with poor semantics (everything `generic`) collapse distinct layouts into one fingerprint.
  - Visual-only differences (a two-column vs one-column layout) disappear.
  - Hidden elements are excluded, so a closed modal and no modal look the same, which is correct for screenshots.
- **[I] Edge cases:** apply the same repeated-sibling collapse for lists. `toMatchAriaSnapshot`'s `/children: contain` mode already expresses "these children, plus any others" as a template **[S]**. A flowshot template can be stored in that YAML form for humans to read.

**4. Visual similarity**

- **[S]** Crawljax implements pHash, dHash, block-mean, SSIM, PDiff, histograms and SIFT. In the ICSE 2020 study, visual techniques won at pair classification but were slower and weaker inside crawls.
- FragGen uses the screenshot diff only _after_ structure matches, to tell clones (identical) from Nd2 (same structure, different pixels) **[S]**.
- **[I] Masking.** Text is the main source of visual difference between two pages of one template. Playwright's `style` screenshot option can inject CSS such as `* { color: transparent !important }`, and `mask` can paint over image elements **[S for the options, I for the use]** ([screenshot options](https://playwright.dev/docs/api/class-page#page-screenshot), [`params.md:1366-1465`](https://github.com/microsoft/playwright/blob/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src/api/params.md)). A perceptual hash of that "layout render" approximates a template fingerprint.
- **[I] Edge cases:**
  - Varying list length changes page height. Hash the viewport only, or compare above-the-fold.
  - Personalized avatars and images need masking.
  - Empty states look different, which again is usually desirable.

**5. Crawljax state abstraction and near-duplicate research**

This is covered above. In short:

- Crawljax lets you plug in a `StateVertexFactory` (`CrawljaxConfiguration.java:374`) **[S]**.
- FragGen's Algorithm 1 is the most directly reusable idea **[S]**:
  1. Segment the page into fragments with VIPS.
  2. Pruned DOM equal and screenshot equal: clone.
  3. Pruned DOM equal and screenshot different: Nd2-data.
  4. DOM different: map each changed node to its closest fragment and look for an equivalent sibling fragment. Found: Nd3-struct. Not found: distinct.

  FragGen reported 123% more near-duplicates detected than whole-page techniques, and crawl models with 62% higher precision and 70% higher recall. These are the authors' own figures.

---

## Q3. Covering flows, not just URLs

| Concern                                    | What prior tools do                                                                                                                                                                                                                                                  | Source                                               |
| ------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------- |
| Clicks, modals and tabs without URL change | Fire events on candidate clickables. A DOM change after the event means a new state. Diff the DOM to find newly injected clickables.                                                                                                                                 | Crawljax TWEB Sec. 3.3-3.5 **[S]**                   |
| Links hidden in click handlers             | Click elements and intercept the navigation requests they cause.                                                                                                                                                                                                     | Crawlee `enqueueLinksByClickingElements` **[S]**     |
| SPA navigation                             | Playwright emits `framenavigated` when a frame navigates ([Page events](https://playwright.dev/docs/api/class-page#page-event-frame-navigated), `class-page.md:384`). `addInitScript` plus `exposeBinding` can report `history.pushState` calls to Node.             | **[S]** for the APIs, **[I]** for the pushState hook |
| Returning to a previous state              | Use browser Back if the app registers history. Otherwise reload and replay the recorded event path from the initial state.                                                                                                                                           | Crawljax TWEB Sec. 3.6, Algorithm 2 **[S]**          |
| Auth                                       | Save `storageState` after login and reuse it ([auth](https://playwright.dev/docs/auth)). Robo test supports test-account sign-in.                                                                                                                                    | **[S]**                                              |
| Forms that need valid input                | Crawljax has `setInputSpec` and `FormFillMode` {NORMAL, RANDOM, TRAINING, XPATH_TRAINING} (`CrawlRules.java:275-313, 463`). Robo takes predefined text per field. WebExplor uses random W3C-valid values.                                                            | **[S]**                                              |
| Destructive actions (delete, logout)       | Crawljax has `dontClick` / `dontClickChildrenOf` exclusions (`CrawlRules.java:586, 594`). The Crawljax paper notes that revisiting a state can differ because of server-side state, and that syncing client and server state "could be challenging" (TWEB Sec. 7.2). | **[S]**                                              |
| Infinite scroll                            | Not addressed in the sources I read. Proposal: cap scroll iterations per state, and treat appended same-shape rows as Nd3 so they never create new screens.                                                                                                          | **[I]**                                              |
| Crawl budget                               | Crawljax: `setMaximumStates`, `setMaximumRunTime`, `setMaximumDepth`, `clickOnce` (`CrawljaxConfiguration.java:271-314`, `CrawlRules.java:482`). Crawlee: `limit` on `enqueueLinks`.                                                                                 | **[S]**                                              |

**[I] The biggest budget lever is template-aware exploration.** Once `/products/:id` has been explored from one or two instances, skip the actions on other instances, because they lead to the same templates. A URL crawler cannot do this.

**[I] Safe mode for mutations.** Use `context.route('**', ...)` to abort non-GET requests to the app's API unless allowed. Run destructive exploration only against a seeded, disposable environment.

---

## Q4. Playwright extension points

**Is "Playwright plugin" a real concept? Not in Playwright Test for JS [S].** In the docs source, "plugin" appears only for pytest, Maven and similar language tooling (`gh search code plugin repo:microsoft/playwright path:docs/src` returns language and runner pages only). The supported extension surfaces are:

| Surface                                                              | What it gives flowshot                                                                                                                                                                                                                                       | Source                                                                                          |
| -------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | ----------------------------------------------------------------------------------------------- |
| Fixtures (`test.extend`, auto fixtures, worker fixtures)             | Wrap every test's `page`, observe navigation, capture screens during an existing suite. This is how Chromatic integrates.                                                                                                                                    | [fixtures](https://playwright.dev/docs/test-fixtures) **[S]**                                   |
| Custom reporters (`onTestEnd`, `onEnd`, ...)                         | Collect attachments after the run, dedupe across tests, write a gallery.                                                                                                                                                                                     | [reporters](https://playwright.dev/docs/test-reporters), `test-reporters-js.md:535-557` **[S]** |
| Custom matchers (`expect.extend`)                                    | A `toMatchTemplate()`-style assertion.                                                                                                                                                                                                                       | `test-assertions-js.md:283` **[S]**                                                             |
| `page.on('framenavigated')`, `popup`, `dialog`, `request`            | Detect state transitions and new windows.                                                                                                                                                                                                                    | `class-page.md:289-504` **[S]**                                                                 |
| `page.route` / `context.route`                                       | Block mutations, stub flaky third parties, fake data.                                                                                                                                                                                                        | `class-page.md:3746` **[S]**                                                                    |
| `exposeBinding` / `exposeFunction` + `addInitScript`                 | Push in-page events (pushState, DOM mutations) to Node. The callback receives `{ browserContext, page, frame }`.                                                                                                                                             | `class-page.md:1717`, `class-browsercontext.md:622` **[S]**                                     |
| `ariaSnapshot` / `ariaSnapshotJSON` (`mode: "ai"`, `depth`, `boxes`) | Structure fingerprint, and the list of clickable refs.                                                                                                                                                                                                       | see Q1 **[S]**                                                                                  |
| `page.screenshot` options                                            | `animations: "disabled"` fast-forwards finite and cancels infinite animations. `caret: "hide"` is the default. `mask` + `maskColor` overlay locators. `style` / `stylePath` inject CSS that pierces Shadow DOM and frames. Also `fullPage`, `clip`, `scale`. | `params.md:1366-1465` **[S]**                                                                   |
| `page.clock.setFixedTime`                                            | Freeze `Date.now()` for stable screenshots.                                                                                                                                                                                                                  | [clock](https://playwright.dev/docs/clock), `clock.md:12` **[S]**                               |

**Packaging [I].** The crawl needs a long-running loop with its own frontier, which does not fit the one-test-one-page model. So the core should be a library plus CLI on the `playwright` package (`flowshot crawl https://app --auth storage.json`). Add two thin adapters:

1. A `@playwright/test` fixture plus reporter, so existing E2E suites produce deduplicated screens, as Chromatic does.
2. An MCP server or tool, so an agent can drive "explore this flow and give me the screens".

---

## Q5. Recommendation

### Data shape [I]

```ts
type Screen = {
  id: string; // stable hash of templateKey + variant
  templateKey: string; // dedup key, see below
  variant?: string; // "empty", "error", "logged-out", "modal:share"
  urlPattern?: string; // URLPattern syntax, e.g. "/products/:id"
  routeSource: "framework" | "heuristic" | "none";
  examples: { url: string; path: Action[] }[]; // all URLs/paths that mapped here
  fingerprints: {
    route?: string; // e.g. Next "page", SvelteKit route id
    aria: string; // hash of normalized role tree
    dom?: string; // hash of stripped, collapsed tag tree
    visual?: string; // pHash of text-masked viewport render
  };
  screenshot: { path: string; viewport: { width: number; height: number }; role: string };
  reviewed?: "auto" | "human" | "llm";
};
type Action = {
  kind: "goto" | "click" | "fill" | "press";
  target: string /* aria ref or locator */;
  value?: string;
};
```

### Fingerprint normalization [I]

1. Take `page.ariaSnapshotJSON()`.
2. Drop `name`, `text`, `url`, `placeholder` and value fields. Keep `role`, `level`, and boolean state flags.
3. Remove nodes inside known global chrome (header, footer, nav) once they are seen on every page, so templates differ by main content. This is optional and configurable.
4. Collapse each run of 2 or more consecutive siblings with equal subtree hashes into one node marked `repeat`. This makes 3 rows and 30 rows equal.
5. Hash the canonical JSON.

Repeat the same steps on the DOM, with tags only, for sites with weak ARIA.

### Dedup key and decision [I]

```
routeKey = frameworkRoute ?? urlHeuristicPattern ?? "(no-url)"
templateKey = routeKey + "#" + ariaHash        (SPA states: add the action that opened them, e.g. "modal")
```

| Same route key? | Same aria hash? | Decision                                                                                                                                       |
| --------------- | --------------- | ---------------------------------------------------------------------------------------------------------------------------------------------- |
| yes             | yes             | Same screen. Add the URL to `examples` and skip the screenshot.                                                                                |
| yes             | no              | Variant of the template (empty or error state, permissions). Keep it, labelled as a variant. Ask for review if variants per template exceed N. |
| no              | yes             | Possible shared template across routes (`/terms` and `/privacy`). Keep both, flag them as a merge candidate for human or LLM review.           |
| no              | no              | Distinct screen.                                                                                                                               |

When the URL shape is ambiguous, for example `/alice` vs `/about`, use the structure hash to decide whether a segment is a parameter. A position becomes `:param` after K distinct values under one prefix all produce the same aria hash. This mirrors the ICSE 2020 finding that application knowledge beats universal thresholds **[S for the finding, I for the rule]**.

### Crawl loop [I]

1. **Seed.** Start URL, sitemap, and framework manifest if a path to the build output is given. Load `storageState` per role.
2. **Pop a frontier item** (URL plus action path). Navigate or replay, then wait for network idle and fonts. Freeze the clock. Disable animations.
3. **Compute fingerprints.** Look up `templateKey`.
4. **If the screen is new**, take a screenshot with `animations: "disabled"`, `mask` for configured dynamic regions, and `style` for user CSS.
5. **Enumerate actions.** Take the clickable refs from `ariaSnapshot({ mode: "ai" })`. Skip denylisted actions: logout, delete, destructive verbs, external links.
6. **Explore each action**, but only on the first M instances of a template. Observe `framenavigated`, dialogs, popups and DOM change. Enqueue the resulting state with its action path.
7. **Backtrack** by reload and replay, as in Crawljax.
8. **Stop** at the budget: max screens, max time, max depth, max instances per template.
9. **Emit** a `screens.json` manifest, PNGs, and an HTML gallery. Optionally emit a Playwright test per screen that reproduces its path, so screens can be re-shot later without crawling.

### Where a human or an LLM helps [I]

- **Merge review:** confirm or split flagged merges and variants. This is the step research says cannot be fully automated with thresholds.
- **Form filling:** an LLM proposes valid inputs from labels, or the human provides an input spec, as Crawljax and Robo do.
- **Safety:** classify an action as destructive before clicking it.
- **Naming:** give templates human names ("Product detail", "Checkout: payment step").

### Tradeoffs

| Dedup method                     | Catches /products/1 = /products/2                         | List length changes                                                                                                    | Conditional sections                    | Empty state                      | Personalized content                            | SPA states (no URL change) | Cost                                                  | Notes                                                                        |
| -------------------------------- | --------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------- | --------------------------------------- | -------------------------------- | ----------------------------------------------- | -------------------------- | ----------------------------------------------------- | ---------------------------------------------------------------------------- |
| URL pattern (heuristic)          | Yes, when IDs look like IDs **[I]**                       | Ignored, merges correctly **[I]**                                                                                      | Ignored, can hide real variants **[I]** | Merged, variant lost **[I]**     | Merged **[I]**                                  | No signal **[I]**          | No page load **[I]**                                  | Fails on word-like slugs and query routing **[I]**                           |
| URL pattern (framework manifest) | Yes, ground truth **[S: manifests list patterns]**        | Same as above **[I]**                                                                                                  | Same as above **[I]**                   | Same as above **[I]**            | Same as above **[I]**                           | No signal **[I]**          | Needs build output or runtime hook **[I]**            | Internal formats can change **[I]**                                          |
| DOM fingerprint, stripped        | Yes, if markup is equal **[S: PlainStructureComparator]** | Breaks exact hash unless repeats are collapsed **[I]**; tree edit distance tolerates it with a threshold **[S: RTED]** | Splits, FragGen can call it Nd3 **[S]** | Splits (usually desired) **[I]** | Splits if markup differs **[I]**                | Yes **[S: Crawljax]**      | Medium; edit distance is pairwise **[I]**             | RTED was best for crawl models, F1 0.62 avg **[S]**                          |
| Aria fingerprint, names stripped | Yes **[I]**                                               | Same as DOM; collapse repeats **[I]**                                                                                  | Splits **[I]**                          | Splits **[I]**                   | Mostly merges, since names are stripped **[I]** | Yes **[I]**                | Low; small tree **[I]**                               | Weak on non-semantic markup. Not evaluated in the literature I found **[I]** |
| Visual hash (text-masked)        | Often **[I]**                                             | Changes height; hash the viewport only **[I]**                                                                         | Splits **[I]**                          | Splits **[I]**                   | Needs masks **[I]**                             | Yes **[I]**                | Screenshot per state; slower **[S: ICSE'20 Table 9]** | Best pair classifier (PDiff F1 0.60) but weaker in crawls **[S]**            |
| FragGen (fragments + visual)     | Yes, as Nd2 **[S]**                                       | Nd3 if rows map to an equivalent fragment **[S]**                                                                      | Nd3 or distinct **[S]**                 | Distinct **[I]**                 | Nd2 if structure matches **[I]**                | Yes **[S]**                | Highest; VIPS segmentation plus screenshots **[I]**   | Threshold-free; Java reference implementation in Crawljax **[S]**            |

**Bottom line [I].** Combine URL or route keys, which are cheap and handle the common case, with an aria-structure hash with repeat collapsing, which is cheap and catches SPA states and variants. Keep FragGen-style fragment comparison and visual hashes as a second-stage check for ambiguous pairs. Make review a first-class step.

### Open questions I could not verify

- How Firebase Robo decides that two screens are distinct. Its docs page does not say.
- Whether aria-tree fingerprints have been evaluated against the ICSE 2020 dataset. I found no paper that does this.
- Full texts of DUST, Koppula et al., Manku et al., and APE. Their hosts timed out or returned 404 from this machine, so claims about them are limited to DOI records and abstracts.

---

## Sources

Papers

- Mesbah, van Deursen, Lenselink. Crawling Ajax-based Web Applications through Dynamic Analysis of User Interface State Changes. ACM TWEB 6(1), 2012. https://people.ece.ubc.ca/amesbah/resources/papers/tweb-final.pdf (DOI 10.1145/2109205.2109208)
- Yandrapally, Stocco, Mesbah. Near-Duplicate Detection in Web App Model Inference. ICSE 2020. https://people.ece.ubc.ca/amesbah/resources/papers/icse20.pdf (DOI 10.1145/3377811.3380416)
- Yandrapally, Mesbah. Fragment-Based Test Generation for Web Apps. IEEE TSE. https://arxiv.org/pdf/2110.14043
- Zheng et al. Automatic Web Testing Using Curiosity-Driven Reinforcement Learning (WebExplor). ICSE 2021. https://arxiv.org/pdf/2103.06018
- Corazza, Di Martino, Peron, Starace. Web Application Testing: Using Tree Kernels to Detect Near-duplicate States in Automated Model Inference. ESEM 2021. https://arxiv.org/pdf/2108.13322
- Kanaththage, Starace, Biagiola, Tonella, Stocco. Neural Embeddings for Web Testing (WebEmbed). https://arxiv.org/pdf/2306.07400
- Bar-Yossef, Keidar, Schonfeld. Do Not Crawl in the DUST. WWW 2007. https://doi.org/10.1145/1242572.1242588 (abstract only)
- Koppula et al. Learning URL Patterns for Webpage De-duplication. WSDM 2010. https://doi.org/10.1145/1718487.1718535 (abstract only)
- Manku, Jain, Das Sarma. Detecting Near-Duplicates for Web Crawling. WWW 2007. https://doi.org/10.1145/1242572.1242592 (abstract only)
- Gu et al. Practical GUI Testing of Android Applications via Model Abstraction and Refinement (APE). ICSE 2019. https://2019.icse-conferences.org/details/icse-2019-Technical-Papers/75/Practical-GUI-Testing-of-Android-Applications-via-Model-Abstraction-and-Refinement (abstract only)

Source code (commit-pinned)

- Crawljax @ 5771f61: https://github.com/crawljax/crawljax/tree/5771f6161c645c75f710a8cdc14e3c6898727e06
- Playwright docs source @ 07c7069: https://github.com/microsoft/playwright/tree/07c7069cdbb1f5c7331d3f4d2abd864dcfde745a/docs/src
- Crawlee @ 31467aa: https://github.com/apify/crawlee/tree/31467aada097da7acd3a25dc0e6d06ad8fa2a5d9
- Scrapy @ 1bc0473: https://github.com/scrapy/scrapy/tree/1bc0473909e4e5a3d0b62710715b6383c5641765
- Next.js @ f4294f6: https://github.com/vercel/next.js/tree/f4294f6e4286251d399780ebb554a0ff9274c8f4
- SvelteKit @ 5c7f430: https://github.com/sveltejs/kit/tree/5c7f430b99c792a5b030e90d5cf2cf4f3c1fc836
- DroidBot @ cc4cc93: https://github.com/honeynet/droidbot/tree/cc4cc93cc53941ccc188c59ef45ab173e2347113
- Chromatic docs @ 380cdd4: https://github.com/chromaui/chromatic-docs/tree/380cdd4892697671a8d4af80ed3d5470ee51a361
- APE: https://github.com/tianxiaogu/ape

Official docs and specs

- Playwright: https://playwright.dev/docs/aria-snapshots, https://playwright.dev/docs/api/class-page, https://playwright.dev/docs/api/class-locator, https://playwright.dev/docs/test-snapshots, https://playwright.dev/docs/test-fixtures, https://playwright.dev/docs/test-reporters, https://playwright.dev/docs/codegen, https://playwright.dev/docs/test-agents, https://playwright.dev/docs/auth, https://playwright.dev/docs/clock
- Playwright MCP README: https://github.com/microsoft/playwright-mcp/blob/main/README.md
- Percy CLI snapshot: https://github.com/percy/cli/blob/master/packages/cli-snapshot/README.md
- Argos Playwright: https://github.com/argos-ci/argos-javascript/blob/main/packages/playwright/README.md
- Lost Pixel: https://github.com/lost-pixel/lost-pixel/blob/main/README.md
- BackstopJS: https://github.com/garris/BackstopJS/blob/master/README.md
- browser-use: https://github.com/browser-use/browser-use/blob/main/README.md
- Stagehand: https://github.com/browserbase/stagehand/blob/main/README.md
- React Router docs: https://github.com/remix-run/react-router/tree/main/docs
- Nuxt pages: https://github.com/nuxt/nuxt/blob/main/docs/2.directory-structure/1.app/1.pages.md
- Firebase Robo test: https://firebase.google.com/docs/test-lab/android/robo-ux-test
- Sitemaps protocol: https://www.sitemaps.org/protocol.html
- URLPattern spec: https://urlpattern.spec.whatwg.org/
