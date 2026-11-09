import { mkdir, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import type { BrowserContext, Page } from "playwright-core";
import { AriaTree, shortHash, structureOf } from "./fingerprint.ts";
import {
  formatTrigger,
  imagePath,
  manifestFileName,
  screensDirName,
  type CrawlError,
  type Example,
  type Manifest,
  manifestVersion,
  type Reach,
  type Screen,
  type Trigger,
} from "./manifest.ts";
import {
  alignable,
  canonicalize,
  formatPattern,
  generalize,
  matches,
  pathSegments,
  patternOf,
  type UrlPattern,
} from "./url-pattern.ts";

export type CrawlEvent =
  | {
      readonly kind: "visited";
      readonly url: string;
      readonly screenId: string;
      readonly isNew: boolean;
    }
  | { readonly kind: "matched"; readonly url: string; readonly screenId: string }
  | { readonly kind: "state"; readonly screenId: string; readonly trigger: Trigger }
  | { readonly kind: "error"; readonly url: string; readonly message: string };

export type CrawlOptions = {
  readonly startUrl: string;
  readonly outDir: string;
  readonly maxPages?: number | undefined;
  readonly maxDepth?: number | undefined;
  readonly samplesPerPattern?: number | undefined;
  readonly states?: boolean | undefined;
  readonly maxStatesPerScreen?: number | undefined;
  readonly fullPage?: boolean | undefined;
  readonly exclude?: RegExp | undefined;
  readonly onEvent?: ((event: CrawlEvent) => void) | undefined;
};

export const crawlDefaults = {
  maxPages: 50,
  maxDepth: 5,
  samplesPerPattern: 2,
  states: true,
  maxStatesPerScreen: 5,
  fullPage: true,
  exclude: /\/(log-?out|sign-?out|logoff)\b/i,
  viewport: { width: 1280, height: 720 },
};

const destructiveName =
  /\b(log ?out|sign ?out|delete|remove|destroy|discard|unsubscribe|deactivate|reset)\b/i;

const triggerSelector = [
  '[role="tab"]:not([aria-selected="true"])',
  '[aria-haspopup]:not([aria-haspopup="false"])',
  '[aria-expanded="false"]',
  "button[popovertarget]",
  "details:not([open]) > summary",
].join(", ");

type PageRecord = {
  readonly kind: "page";
  readonly id: string;
  readonly title: string;
  readonly structureHash: string;
  pattern: UrlPattern;
  readonly examples: Example[];
  readonly reachedFrom: Reach | null;
};

type StateRecord = {
  readonly kind: "state";
  readonly id: string;
  readonly url: string;
  readonly title: string;
  readonly structureHash: string;
  readonly parent: PageRecord;
  readonly trigger: Trigger;
};

type QueueItem = { readonly url: URL; readonly depth: number; readonly from: Reach | null };

type ElementNames = {
  readonly role: string;
  readonly href: string;
  readonly labelledBy: string;
  readonly label: string | null;
  readonly heading: string | null;
  readonly text: string | null;
};

// Playwright serializes this into the page, so it must not reference anything outside its body.
const readNames = (elements: Element[]): ElementNames[] =>
  elements.map((element) => {
    const rendered = (node: Element | null): string | null =>
      node instanceof HTMLElement ? node.innerText : (node?.textContent ?? null);

    return {
      role: element.getAttribute("role") ?? element.tagName.toLowerCase(),
      href: element.getAttribute("href") ?? "",
      labelledBy: (element.getAttribute("aria-labelledby") ?? "")
        .split(/\s+/)
        .map((id) => rendered(document.getElementById(id)) ?? "")
        .join(" "),
      label: element.getAttribute("aria-label"),
      heading: rendered(element.querySelector("h1, h2, h3, h4, h5, h6, [role='heading']")),
      text: rendered(element),
    };
  });

const accessibleName = ({ labelledBy, label, heading, text }: ElementNames): string =>
  [labelledBy, label, heading, text]
    .map((name) => (name ?? "").trim().replace(/\s+/g, " ").slice(0, 80))
    .find((name) => name !== "") ?? "";

const firstLine = (text: string): string => text.split("\n")[0] ?? "";

const structure = async (page: Page): Promise<string> =>
  structureOf(AriaTree.parse(await page.ariaSnapshotJSON()));

const nextFrame = (page: Page): Promise<void> =>
  page.evaluate(
    () => new Promise<void>((resolve) => requestAnimationFrame(() => setTimeout(resolve, 100))),
  );

const settledHash = async (page: Page): Promise<string> => {
  await page.evaluate(() => document.fonts.ready.then(() => undefined));
  let previous = await structure(page);

  for (let attempt = 0; attempt < 20; attempt += 1) {
    await nextFrame(page);
    const current = await structure(page);

    if (current === previous) return shortHash(current);
    previous = current;
  }

  return shortHash(previous);
};

const learnedValuesOk = (record: PageRecord, samples: number): boolean => {
  const visited = record.examples.flatMap((example) =>
    example.visited ? [pathSegments(new URL(example.url))] : [],
  );

  if (visited.length < samples) return false;
  const hasLiteral = record.pattern.segments.some((segment) => segment.kind === "literal");

  return record.pattern.segments.every((segment, i) => {
    if (segment.kind === "literal" || segment.source === "id") return true;

    const values = new Set(visited.map((segments) => segments[i]));

    return hasLiteral && values.size >= 3;
  });
};

export const crawl = async (context: BrowserContext, options: CrawlOptions): Promise<Manifest> => {
  const settings = {
    startUrl: options.startUrl,
    outDir: options.outDir,
    maxPages: options.maxPages ?? crawlDefaults.maxPages,
    maxDepth: options.maxDepth ?? crawlDefaults.maxDepth,
    samplesPerPattern: options.samplesPerPattern ?? crawlDefaults.samplesPerPattern,
    states: options.states ?? crawlDefaults.states,
    maxStatesPerScreen: options.maxStatesPerScreen ?? crawlDefaults.maxStatesPerScreen,
    fullPage: options.fullPage ?? crawlDefaults.fullPage,
    exclude: options.exclude ?? crawlDefaults.exclude,
    onEvent: options.onEvent,
  };

  const started = Date.now();
  const start = canonicalize(settings.startUrl, settings.startUrl);

  if (start === null) throw new Error(`Not an http(s) URL: ${settings.startUrl}`);
  const shotsDir = join(settings.outDir, screensDirName);
  await rm(shotsDir, { recursive: true, force: true });
  await rm(join(settings.outDir, manifestFileName), { force: true });
  await mkdir(shotsDir, { recursive: true });

  const records: (PageRecord | StateRecord)[] = [];

  const pages = (): PageRecord[] =>
    records.flatMap((record) => (record.kind === "page" ? [record] : []));

  const errors: CrawlError[] = [];
  const families = new Map<string, { visits: number; record: PageRecord }>();
  const seen = new Set<string>([start.href]);
  const queue: QueueItem[] = [{ url: start, depth: 0, from: null }];
  let pagesVisited = 0;
  let urlsMatchedWithoutVisit = 0;
  let statesExplored = 0;

  const page = await context.newPage();
  const viewport = page.viewportSize() ?? crawlDefaults.viewport;

  const shoot = async (id: string): Promise<void> => {
    await page.screenshot({
      path: join(settings.outDir, imagePath(id)),
      fullPage: settings.fullPage,
      animations: "disabled",
      caret: "hide",
    });
  };

  const familyKey = (url: URL): string | null => {
    const pattern = patternOf(url);

    return pattern.segments.some((segment) => segment.kind === "param")
      ? formatPattern(pattern)
      : null;
  };

  const skipTarget = (url: URL): PageRecord | null => {
    const key = familyKey(url);
    const family = key === null ? undefined : families.get(key);

    if (family !== undefined && family.visits >= settings.samplesPerPattern) return family.record;

    return (
      pages().find(
        (record) =>
          matches(record.pattern, url) &&
          record.pattern.segments.some(
            (segment) => segment.kind === "param" && segment.source === "learned",
          ) &&
          learnedValuesOk(record, settings.samplesPerPattern),
      ) ?? null
    );
  };

  const recordPage = async (
    url: URL,
    hash: string,
    reachedFrom: Reach | null,
  ): Promise<{ record: PageRecord; isNew: boolean }> => {
    const existing = pages().find(
      (record) => record.structureHash === hash && alignable(record.pattern, url),
    );

    if (existing !== undefined) {
      existing.pattern = generalize(existing.pattern, url);
      existing.examples.push({ url: url.href, visited: true });

      return { record: existing, isNew: false };
    }

    const pattern = patternOf(url);
    const title = (await page.title()).trim() || formatPattern(pattern);

    const record: PageRecord = {
      kind: "page",
      id: shortHash(`page:${formatPattern(pattern)}:${hash}`),
      title,
      structureHash: hash,
      pattern,
      examples: [{ url: url.href, visited: true }],
      reachedFrom,
    };

    records.push(record);
    await shoot(record.id);

    return { record, isNew: true };
  };

  const enqueueLinks = async (from: QueueItem, screenId: string): Promise<void> => {
    if (from.depth >= settings.maxDepth) return;

    const links = await page.locator("a[href]").evaluateAll(readNames);

    for (const link of links) {
      const url = canonicalize(link.href, page.url());

      if (
        url === null ||
        url.origin !== start.origin ||
        seen.has(url.href) ||
        settings.exclude.test(url.pathname)
      )
        continue;
      seen.add(url.href);
      const name = accessibleName(link) || url.pathname;
      queue.push({
        url,
        depth: from.depth + 1,
        from: { screenId, trigger: { role: "link", name } },
      });
    }
  };

  const findTriggers = async (): Promise<Trigger[]> => {
    const elements = await page.locator(triggerSelector).evaluateAll(readNames);

    return elements.map((element) => ({ role: element.role, name: accessibleName(element) }));
  };

  const exploreStates = async (parent: PageRecord, url: URL, parentHash: string): Promise<void> => {
    const triggers = (await findTriggers())
      .map((trigger, index) => ({ trigger, index }))
      .filter(({ trigger }) => trigger.name !== "" && !destructiveName.test(trigger.name))
      .slice(0, settings.maxStatesPerScreen);

    const returnToParent = async (): Promise<void> => {
      await page.goto(url.href, { waitUntil: "load" });
      await settledHash(page);
    };

    for (const [position, { trigger, index }] of triggers.entries()) {
      try {
        const pageIsStillOnParent = position === 0;

        if (!pageIsStillOnParent) await returnToParent();

        await page.locator(triggerSelector).nth(index).click({ timeout: 5_000 });
        const hash = await settledHash(page);
        statesExplored += 1;
        const landed = canonicalize(page.url(), url.href);

        if (landed === null || landed.href !== url.href) continue;

        if (
          hash === parentHash ||
          records.some(
            (record) =>
              record.kind === "state" && record.parent === parent && record.structureHash === hash,
          )
        )
          continue;

        const state: StateRecord = {
          kind: "state",
          id: shortHash(`state:${parent.id}:${hash}`),
          url: url.href,
          title: `${parent.title} · ${trigger.name}`,
          structureHash: hash,
          parent,
          trigger,
        };

        records.push(state);
        await shoot(state.id);
        settings.onEvent?.({ kind: "state", screenId: state.id, trigger });
      } catch (error) {
        errors.push({
          url: `${url.href} (${formatTrigger(trigger)})`,
          message: firstLine(error instanceof Error ? error.message : String(error)),
        });
      }
    }
  };

  try {
    while (queue.length > 0 && pagesVisited < settings.maxPages) {
      const item = queue.shift();

      if (item === undefined) break;
      const target = skipTarget(item.url);

      if (target !== null) {
        target.examples.push({ url: item.url.href, visited: false });
        urlsMatchedWithoutVisit += 1;
        settings.onEvent?.({ kind: "matched", url: item.url.href, screenId: target.id });
        continue;
      }

      try {
        const response = await page.goto(item.url.href, { waitUntil: "load" });

        if (response !== null && response.status() >= 400)
          throw new Error(`HTTP ${response.status()}`);
        const landed = canonicalize(page.url(), item.url.href) ?? item.url;

        if (landed.origin !== start.origin) continue;
        seen.add(landed.href);
        pagesVisited += 1;
        const hash = await settledHash(page);
        const { record, isNew } = await recordPage(landed, hash, item.from);
        const key = familyKey(item.url);

        if (key !== null) {
          const family = families.get(key) ?? { visits: 0, record };
          families.set(key, { visits: family.visits + 1, record: family.record });
        }

        settings.onEvent?.({ kind: "visited", url: landed.href, screenId: record.id, isNew });
        await enqueueLinks(item, record.id);

        if (isNew && settings.states) await exploreStates(record, landed, hash);
      } catch (error) {
        const text = firstLine(error instanceof Error ? error.message : String(error));
        errors.push({ url: item.url.href, message: text });
        settings.onEvent?.({ kind: "error", url: item.url.href, message: text });
      }
    }
  } finally {
    await page.close();
  }

  const screens = records.map((record): Screen => {
    switch (record.kind) {
      case "page":
        return {
          kind: "page",
          id: record.id,
          title: record.title,
          urlPattern: formatPattern(record.pattern),
          structureHash: record.structureHash,
          image: imagePath(record.id),
          examples: record.examples,
          reachedFrom: record.reachedFrom,
        };
      case "state":
        return {
          kind: "state",
          id: record.id,
          title: record.title,
          urlPattern: formatPattern(record.parent.pattern),
          structureHash: record.structureHash,
          image: imagePath(record.id),
          examples: [{ url: record.url, visited: true }],
          reachedFrom: { screenId: record.parent.id, trigger: record.trigger },
        };
    }
  });

  const manifest: Manifest = {
    version: manifestVersion,
    startUrl: start.href,
    createdAt: new Date(started).toISOString(),
    viewport,
    stats: {
      pagesVisited,
      urlsMatchedWithoutVisit,
      statesExplored,
      durationMs: Date.now() - started,
    },
    screens,
    errors,
  };

  await writeFile(
    join(settings.outDir, manifestFileName),
    `${JSON.stringify(manifest, null, 2)}\n`,
  );

  return manifest;
};
