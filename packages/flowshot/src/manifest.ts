import { z } from "zod";

export const manifestFileName = "manifest.json";

export const defaultOutDir = "flowshot-output";

export const screensDirName = "screens";

/** Where a screen's screenshot lives, relative to the crawl directory. */
export const imagePath = (id: string): string => `${screensDirName}/${id}.png`;

/** The viewer server serves the screens folder under this route. */
export const shotsRoute = "/shots/";

export const shotUrl = (screen: { readonly image: string }): string =>
  `${shotsRoute}${screen.image
    .slice(`${screensDirName}/`.length)
    .split("/")
    .map(encodeURIComponent)
    .join("/")}`;

export const manifestVersion = 2;

export const ScreenKind = z.enum(["page", "state"]);

const Example = z.object({
  url: z.string(),
  visited: z.boolean(),
});

const Trigger = z.object({
  role: z.string(),
  name: z.string(),
});

const Reach = z.object({
  screenId: z.string(),
  trigger: Trigger,
});

const ScreenBase = z.object({
  id: z.string(),
  title: z.string(),
  urlPattern: z.string(),
  structureHash: z.string(),
  image: z.string(),
  examples: z.array(Example).min(1),
});

const PageScreen = ScreenBase.extend({
  kind: z.literal(ScreenKind.enum.page),
  reachedFrom: Reach.nullable(),
});

const StateScreen = ScreenBase.extend({
  kind: z.literal(ScreenKind.enum.state),
  reachedFrom: Reach,
});

export const Screen = z.discriminatedUnion("kind", [PageScreen, StateScreen]);

const CrawlError = z.object({
  url: z.string(),
  message: z.string(),
});

export const Manifest = z.object({
  version: z.literal(manifestVersion),
  startUrl: z.string(),
  createdAt: z.string(),
  viewport: z.object({ width: z.number().int().positive(), height: z.number().int().positive() }),
  stats: z.object({
    pagesVisited: z.number().int().nonnegative(),
    urlsMatchedWithoutVisit: z.number().int().nonnegative(),
    statesExplored: z.number().int().nonnegative(),
    durationMs: z.number().nonnegative(),
  }),
  screens: z.array(Screen),
  errors: z.array(CrawlError),
});

export type Example = z.infer<typeof Example>;

export type Trigger = z.infer<typeof Trigger>;

export type Reach = z.infer<typeof Reach>;

export type Screen = z.infer<typeof Screen>;

export type Manifest = z.infer<typeof Manifest>;

export type CrawlError = z.infer<typeof CrawlError>;

export const formatTrigger = (trigger: Trigger): string => `${trigger.role} "${trigger.name}"`;

export const describeCrawl = (manifest: Manifest): string =>
  `${manifest.screens.length} screens from ${manifest.stats.pagesVisited} pages loaded, ${manifest.stats.urlsMatchedWithoutVisit} URLs matched without loading, ${manifest.errors.length} errors.`;
