import { openBrowser, type BrowserSource } from "./browser.ts";
import { crawl, type CrawlOptions } from "./crawl.ts";
import { createPlaywrightWebDriver, type PlaywrightWebDriverOptions } from "./driver.ts";
import { exploreApp, type ExploreOptions, type ExploreResult } from "./explore.ts";
import type { Manifest } from "./manifest.ts";

export {
  agentBrowserEndpoint,
  openBrowser,
  type BrowserSource,
  type OpenBrowser,
} from "./browser.ts";

export { crawl, crawlDefaults, type CrawlEvent, type CrawlOptions } from "./crawl.ts";

export {
  PlatformKind,
  createExternalCliDriver,
  createPlaywrightElectronDriver,
  createPlaywrightWebDriver,
  createRuneDesktopDriver,
  listRuneScenes,
  runeTreeToA11yTree,
  runeTreeToActions,
  type AppDriver,
  type DriverSnapshot,
  type ExternalCliDriverOptions,
  type PlaywrightElectronDriverOptions,
  type PlaywrightWebDriverOptions,
  type RuneDesktopDriverOptions,
  type RuneElement,
  type RuneTreeDump,
} from "./driver.ts";

export {
  QaReport,
  describeQaReport,
  exploreApp,
  qaReportFileName,
  readQaReport,
  type ExploreEvent,
  type ExploreOptions,
  type ExploreResult,
  type QaReportRead,
} from "./explore.ts";

export {
  SeedConfig,
  SeedFieldValue,
  extractStaticInventory,
  filterInventoryForPlatform,
  readSeedConfig,
} from "./inventory.ts";

export {
  analyzeFiles,
  analyzePaths,
  codeGraphFileName,
  codeflowIrToLeanGraph,
  computeImpactForOutputDir,
  describeCodeLinkReport,
  detectDefaultMode,
  emitMermaid,
  linkDiscoveryToSource,
  linkOutputDirToSource,
  loadVirtualFilesFromPaths,
  readCodeGraphBundle,
  type CodeGraphBundle,
  type CodeGraphRead,
  type CodeImpactResult,
  type CodeflowIR,
  type DiagramMode,
  type ZoomLevel,
} from "./code-link.ts";

export {
  ChecklistItem,
  CodeLinkReport,
  CoverageReport,
  EngineAction,
  EngineDiscoveredState,
  EngineExploreError,
  EnginePendingWork,
  EngineTransition,
  ImpactReport,
  ImpactedState,
  LeanCodeComponent,
  LeanCodeEdge,
  LeanCodeGraph,
  LeanCodeModule,
  LeanCodeSymbol,
  LeanEngineSession,
  ScreenCodeLink,
  StaticTarget,
  ZoomProjection,
  ZoomProjectionNode,
  auditWithLeanEngine,
  computeImpactWithLeanEngine,
  fingerprintWithLeanEngine,
  leanEngineVersion,
  linkCodeWithLeanEngine,
  resolveLeanEngineBinary,
  zoomCodeWithLeanEngine,
  type EngineNextCommand,
  type EngineRecordResult,
  type EngineSessionConfig,
} from "./lean-engine.ts";

export {
  Manifest,
  Screen,
  manifestFileName,
  type Example,
  type Trigger,
  type CrawlError,
} from "./manifest.ts";

export { readManifest, type ManifestRead } from "./manifest-file.ts";

export { startViewer, type Viewer, type ViewerOptions } from "./server.ts";

/** Opens a browser from `source`, crawls, and closes it (or detaches, for an attached browser). */
export const crawlSite = async (
  options: CrawlOptions,
  source: BrowserSource = { kind: "launch" },
): Promise<Manifest> => {
  const browser = await openBrowser(source);

  try {
    return await crawl(browser.context, options);
  } finally {
    await browser.close();
  }
};

/** Opens a browser from `source`, runs the Lean-4-verified deep state-graph exploration, and closes it. */
export const exploreSite = async (
  options: ExploreOptions & Omit<PlaywrightWebDriverOptions, "seed">,
  source: BrowserSource = { kind: "launch" },
): Promise<ExploreResult> => {
  const browser = await openBrowser(source);

  try {
    const driver = await createPlaywrightWebDriver(browser.context, {
      startUrl: options.startUrl,
      fullPage: options.fullPage,
      exclude: options.exclude,
      seed: options.seed,
    });

    try {
      return await exploreApp(driver, options);
    } finally {
      await driver.close();
    }
  } finally {
    await browser.close();
  }
};
