import { execFile } from "node:child_process";
import { promisify } from "node:util";
import {
  chromium,
  type Browser,
  type BrowserContext,
  type BrowserContextOptions,
  type LaunchOptions,
} from "playwright-core";
import { crawlDefaults } from "./crawl.ts";

export type BrowserSource =
  | {
      readonly kind: "launch";
      readonly headless?: boolean | undefined;
      readonly channel?: string | undefined;
      readonly storageState?: string | undefined;
      readonly viewport?: { readonly width: number; readonly height: number } | undefined;
    }
  | { readonly kind: "cdp"; readonly endpoint: string }
  | {
      readonly kind: "agent-browser";
      readonly session?: string | undefined;
      readonly binary?: string | undefined;
    };

export type OpenBrowser = {
  readonly context: BrowserContext;
  readonly close: () => Promise<void>;
};

const run = promisify(execFile);

/** Reads the CDP endpoint of the browser an agent-browser session is driving. */
export const agentBrowserEndpoint = async (
  session?: string,
  binary = "agent-browser",
): Promise<string> => {
  const args =
    session === undefined ? ["get", "cdp-url"] : ["--session", session, "get", "cdp-url"];

  const { stdout } = await run(binary, args);
  const endpoint = stdout.trim().split("\n").at(-1) ?? "";

  if (!/^wss?:\/\//.test(endpoint))
    throw new Error(`agent-browser returned no CDP URL: ${stdout.trim()}`);

  return endpoint;
};

const attach = async (endpoint: string): Promise<OpenBrowser> => {
  const browser: Browser = await chromium.connectOverCDP(endpoint);
  const context = browser.contexts()[0] ?? (await browser.newContext());

  return { context, close: () => browser.close() };
};

/** Opens a browser context to crawl in. Attached browsers keep running after close; only the connection ends. */
export const openBrowser = async (source: BrowserSource): Promise<OpenBrowser> => {
  switch (source.kind) {
    case "launch": {
      const launchOptions: LaunchOptions = { headless: source.headless ?? true };

      if (source.channel !== undefined) launchOptions.channel = source.channel;

      const contextOptions: BrowserContextOptions = {
        viewport: source.viewport ?? crawlDefaults.viewport,
      };

      if (source.storageState !== undefined) contextOptions.storageState = source.storageState;
      const browser = await chromium.launch(launchOptions);
      const context = await browser.newContext(contextOptions);

      return { context, close: () => browser.close() };
    }

    case "cdp":
      return attach(source.endpoint);
    case "agent-browser":
      return attach(await agentBrowserEndpoint(source.session, source.binary));
  }
};
