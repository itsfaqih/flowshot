import { spawn, type ChildProcessWithoutNullStreams } from "node:child_process";
import { writeFile } from "node:fs/promises";
import { createInterface, type Interface } from "node:readline";
import {
  _electron as electron,
  type BrowserContext,
  type ElectronApplication,
  type Page,
} from "playwright-core";
import { z } from "zod";
import { crawlDefaults } from "./crawl.ts";
import { AriaTree, structureOf, type AriaNode } from "./fingerprint.ts";
import type { SeedConfig } from "./inventory.ts";
import { EngineAction } from "./lean-engine.ts";
import { canonicalize, formatPattern, patternOf } from "./url-pattern.ts";

export const PlatformKind = z.enum(["web", "electron", "mobile", "desktop"]);

export type PlatformKind = z.infer<typeof PlatformKind>;

export type DriverSnapshot = {
  readonly location: string;
  readonly url: string;
  readonly title: string;
  readonly tree: readonly AriaNode[];
  readonly actions: readonly EngineAction[];
};

export type AppDriver = {
  readonly platform: PlatformKind;
  readonly startTarget: string;
  readonly viewport: { readonly width: number; readonly height: number };
  readonly reset: () => Promise<void>;
  readonly snapshot: () => Promise<DriverSnapshot>;
  readonly perform: (action: EngineAction) => Promise<void>;
  readonly screenshot: (filePath: string) => Promise<void>;
  readonly close: () => Promise<void>;
};

type RawControl = {
  readonly kind: "navigate" | "click" | "fill";
  readonly role: string;
  readonly name: string;
  readonly target: string;
  readonly href: string;
  readonly disabled: boolean;
  readonly visible: boolean;
};

const interactiveSelector = [
  "a[href]",
  "button",
  '[role="button"]',
  '[role="tab"]:not([aria-selected="true"])',
  '[role="menuitem"]',
  '[role="switch"]',
  '[role="checkbox"]',
  '[role="radio"]',
  '[aria-haspopup]:not([aria-haspopup="false"])',
  '[aria-expanded="false"]',
  "button[popovertarget]",
  "details:not([open]) > summary",
].join(", ");

// Serialized into the browser page by Playwright; must remain self-contained.
const readInteractiveControls = (elements: Element[]): RawControl[] => {
  const rendered = (node: Element | null): string =>
    node instanceof HTMLElement ? node.innerText : (node?.textContent ?? "");

  const isVisible = (el: Element): boolean => {
    if (!(el instanceof HTMLElement)) return false;
    const style = window.getComputedStyle(el);

    if (style.display === "none" || style.visibility === "hidden" || style.opacity === "0")
      return false;
    const rect = el.getBoundingClientRect();

    return rect.width > 0 && rect.height > 0;
  };

  const results: RawControl[] = [];

  for (const [idx, el] of elements.entries()) {
    const tag = el.tagName.toLowerCase();
    const roleAttr = el.getAttribute("role");
    const role = roleAttr ?? (tag === "a" ? "link" : tag === "summary" ? "button" : tag);
    const href = el.getAttribute("href") ?? "";

    const labelledBy = (el.getAttribute("aria-labelledby") ?? "")
      .split(/\s+/)
      .map((id) => rendered(document.getElementById(id)))
      .join(" ");

    const label = el.getAttribute("aria-label") ?? "";
    const heading = rendered(el.querySelector("h1, h2, h3, h4, h5, h6, [role='heading']"));
    const text = rendered(el);

    const name =
      [labelledBy, label, heading, text]
        .map((part) => part.trim().replace(/\s+/g, " ").slice(0, 80))
        .find((part) => part !== "") ?? "";

    const disabled =
      el.hasAttribute("disabled") ||
      el.getAttribute("aria-disabled") === "true" ||
      (el instanceof HTMLButtonElement && el.disabled);

    results.push({
      kind: tag === "a" && href !== "" ? "navigate" : "click",
      role,
      name,
      target: tag === "a" && href !== "" ? href : `idx:${idx}:${role}:${name}`,
      href,
      disabled,
      visible: isVisible(el),
    });
  }

  return results;
};

const nextFrame = (page: Page): Promise<void> =>
  page.evaluate(
    () =>
      new Promise<void>((resolveFrame) =>
        requestAnimationFrame(() => setTimeout(resolveFrame, 80)),
      ),
  );

const waitSettled = async (page: Page): Promise<readonly AriaNode[]> => {
  await page.evaluate(() => document.fonts.ready.then(() => undefined));
  let tree = AriaTree.parse(await page.ariaSnapshotJSON());
  let prev = structureOf(tree);

  for (let attempt = 0; attempt < 15; attempt += 1) {
    await nextFrame(page);
    tree = AriaTree.parse(await page.ariaSnapshotJSON());
    const next = structureOf(tree);

    if (next === prev) return tree;
    prev = next;
  }

  return tree;
};

const applySeededInputs = async (page: Page, seed: SeedConfig | undefined): Promise<void> => {
  if (seed === undefined || seed.formValues.length === 0) return;

  for (const field of seed.formValues) {
    const locator = page.getByLabel(new RegExp(field.match, "i")).first();

    if ((await locator.count()) > 0 && (await locator.isVisible())) {
      await locator.fill(field.value);
    }
  }
};

const buildPageDriver = (options: {
  readonly platform: "web" | "electron";
  readonly page: Page;
  readonly startTarget: string;
  readonly fullPage: boolean;
  readonly exclude: RegExp;
  readonly seed?: SeedConfig | undefined;
  readonly onClose: () => Promise<void>;
}): AppDriver => {
  const { page, platform, startTarget, fullPage, exclude, seed, onClose } = options;
  const startUrl = canonicalize(startTarget, startTarget);
  const viewport = page.viewportSize() ?? crawlDefaults.viewport;

  const reset = async (): Promise<void> => {
    if (startUrl !== null) {
      await page.goto(startUrl.href, { waitUntil: "load" });
    } else {
      await page.reload({ waitUntil: "load" });
    }

    await waitSettled(page);
  };

  const snapshot = async (): Promise<DriverSnapshot> => {
    const tree = await waitSettled(page);
    const currentHref = page.url();
    const currentUrl = canonicalize(currentHref, currentHref);

    const location = currentUrl === null ? currentHref : formatPattern(patternOf(currentUrl));

    const title = (await page.title()).trim() || location;

    const rawControls = await page
      .locator(interactiveSelector)
      .evaluateAll(readInteractiveControls);

    const actions: EngineAction[] = [];

    for (const ctrl of rawControls) {
      if (!ctrl.visible || ctrl.disabled) continue;

      if (ctrl.kind === "navigate") {
        const resolved = canonicalize(ctrl.href, currentHref);

        if (
          resolved === null ||
          (startUrl !== null && resolved.origin !== startUrl.origin) ||
          exclude.test(resolved.pathname) ||
          (currentUrl !== null && resolved.href === currentUrl.href)
        )
          continue;

        actions.push({
          kind: "navigate",
          role: "link",
          name: ctrl.name || resolved.pathname,
          target: resolved.href,
        });
      } else {
        if (ctrl.name === "") continue;

        actions.push({
          kind: "click",
          role: ctrl.role,
          name: ctrl.name,
          target: `${ctrl.role}:${ctrl.name}`,
        });
      }
    }

    if (seed !== undefined) {
      for (const extra of seed.extraUrls) {
        const resolved = canonicalize(extra, currentHref);

        if (resolved === null || (startUrl !== null && resolved.origin !== startUrl.origin))
          continue;

        actions.push({
          kind: "navigate",
          role: "link",
          name: resolved.pathname,
          target: resolved.href,
        });
      }
    }

    return { location, url: currentHref, title, tree, actions };
  };

  const perform = async (action: EngineAction): Promise<void> => {
    switch (action.kind) {
      case "navigate": {
        const response = await page.goto(action.target, { waitUntil: "load" });

        if (response !== null && response.status() >= 400)
          throw new Error(`HTTP ${response.status()}`);
        await waitSettled(page);

        return;
      }

      case "fill": {
        const input = page.getByLabel(action.name, { exact: false }).first();
        await input.fill(action.value ?? "");
        await waitSettled(page);

        return;
      }

      default: {
        await applySeededInputs(page, seed);
        const candidates = page.locator(interactiveSelector);
        const controls = await candidates.evaluateAll(readInteractiveControls);

        const matchIndex = controls.findIndex(
          (ctrl) =>
            ctrl.visible &&
            !ctrl.disabled &&
            ctrl.kind === "click" &&
            ctrl.role === action.role &&
            ctrl.name === action.name,
        );

        if (matchIndex === -1)
          throw new Error(`Control not found: ${action.role} "${action.name}"`);

        await candidates.nth(matchIndex).click({ timeout: 5_000 });
        await waitSettled(page);
      }
    }
  };

  const screenshot = async (filePath: string): Promise<void> => {
    await page.screenshot({
      path: filePath,
      fullPage,
      animations: "disabled",
      caret: "hide",
    });
  };

  return {
    platform,
    startTarget,
    viewport,
    reset,
    snapshot,
    perform,
    screenshot,
    close: onClose,
  };
};

export type PlaywrightWebDriverOptions = {
  readonly startUrl: string;
  readonly fullPage?: boolean | undefined;
  readonly exclude?: RegExp | undefined;
  readonly seed?: SeedConfig | undefined;
};

/** Deep Playwright driver for local web apps (supports multi-level clicks, tabs, modals, links, forms). */
export const createPlaywrightWebDriver = async (
  context: BrowserContext,
  options: PlaywrightWebDriverOptions,
): Promise<AppDriver> => {
  const start = canonicalize(options.startUrl, options.startUrl);

  if (start === null) throw new Error(`Not an http(s) URL: ${options.startUrl}`);
  const page = await context.newPage();

  return buildPageDriver({
    platform: "web",
    page,
    startTarget: start.href,
    fullPage: options.fullPage ?? crawlDefaults.fullPage,
    exclude: options.exclude ?? crawlDefaults.exclude,
    seed: options.seed,
    onClose: () => page.close(),
  });
};

export type PlaywrightElectronDriverOptions = {
  readonly executablePath?: string | undefined;
  readonly args: readonly string[];
  readonly fullPage?: boolean | undefined;
  readonly exclude?: RegExp | undefined;
  readonly seed?: SeedConfig | undefined;
};

/** Native Playwright driver for local Electron desktop applications. */
export const createPlaywrightElectronDriver = async (
  options: PlaywrightElectronDriverOptions,
): Promise<AppDriver> => {
  const launchOpts: Parameters<typeof electron.launch>[0] = { args: [...options.args] };

  if (options.executablePath !== undefined) launchOpts.executablePath = options.executablePath;
  const app: ElectronApplication = await electron.launch(launchOpts);

  let page: Page;

  try {
    page = await app.firstWindow();
  } catch (error) {
    await app.close();
    throw error;
  }

  return buildPageDriver({
    platform: "electron",
    page,
    startTarget: page.url() || options.args[0] || "electron://app",
    fullPage: options.fullPage ?? crawlDefaults.fullPage,
    exclude: options.exclude ?? crawlDefaults.exclude,
    seed: options.seed,
    onClose: () => app.close(),
  });
};

const ExternalSnapshotPayload = z.object({
  ok: z.literal(true),
  location: z.string(),
  url: z.string().optional(),
  title: z.string(),
  tree: AriaTree,
  actions: z.array(EngineAction),
});

const ExternalOkPayload = z.object({
  ok: z.literal(true),
  pngBase64: z.string().optional(),
});

const ExternalErrPayload = z.object({
  ok: z.literal(false),
  error: z.string(),
});

export type ExternalCliDriverOptions = {
  readonly platform: "mobile" | "desktop" | "web" | "electron";
  readonly startTarget: string;
  readonly command: string;
  readonly args?: readonly string[] | undefined;
  readonly viewport?: { readonly width: number; readonly height: number } | undefined;
};

/**
 * Pluggable stdio JSON driver for iOS/Android (`agent-device`, Appium) and native desktop
 * (macOS AXUIElement, Windows UIA) bridges. Any local command speaking
 * `reset / snapshot / perform / screenshot / quit` plugs directly into the Lean 4 engine.
 */
export const createExternalCliDriver = (options: ExternalCliDriverOptions): AppDriver => {
  const child: ChildProcessWithoutNullStreams = spawn(options.command, [...(options.args ?? [])], {
    stdio: ["pipe", "pipe", "pipe"],
  });

  child.stdin.on("error", () => undefined);
  child.stdout.setEncoding("utf8");
  child.stderr.setEncoding("utf8");
  let stderr = "";
  child.stderr.on("data", (chunk: string) => {
    stderr += chunk;
  });

  const pending: {
    readonly resolve: (line: string) => void;
    readonly reject: (err: Error) => void;
  }[] = [];

  const buffer: string[] = [];
  let closed = false;
  let exited = false;
  let spawnError: Error | null = null;

  const failAllPending = (err: Error): void => {
    for (const waiter of pending.splice(0)) {
      waiter.reject(err);
    }
  };

  child.once("error", (err: Error) => {
    spawnError = err;
    exited = true;
    failAllPending(new Error(`External driver spawn error: ${err.message}`));
  });

  child.once("close", (code, signal) => {
    exited = true;
    const detail = stderr.trim();
    const why = spawnError?.message ?? `exit ${code ?? signal ?? "unknown"}`;

    failAllPending(
      new Error(
        `External driver exited unexpectedly (${why})${detail === "" ? "" : `: ${detail}`}`,
      ),
    );
  });

  const lines: Interface = createInterface({ input: child.stdout, crlfDelay: Infinity });
  lines.on("line", (line) => {
    const waiter = pending.shift();

    if (waiter !== undefined) {
      waiter.resolve(line);
    } else {
      buffer.push(line);
    }
  });

  const readLine = (): Promise<string> => {
    const queued = buffer.shift();

    if (queued !== undefined) return Promise.resolve(queued);

    if (spawnError !== null)
      return Promise.reject(new Error(`External driver spawn error: ${spawnError.message}`));

    if (closed || exited) {
      const detail = stderr.trim();

      return Promise.reject(
        new Error(`External driver closed unexpectedly${detail === "" ? "" : `: ${detail}`}`),
      );
    }

    return new Promise<string>((resolveLine, rejectLine) => {
      pending.push({ resolve: resolveLine, reject: rejectLine });
    });
  };

  const call = async (
    payload: Readonly<Record<string, z.infer<typeof z.json>>>,
  ): Promise<z.infer<typeof z.json>> => {
    child.stdin.write(`${JSON.stringify(payload)}\n`);
    const line = await readLine();
    const json = z.json().parse(JSON.parse(line));
    const err = ExternalErrPayload.safeParse(json);

    if (err.success) throw new Error(`External driver error: ${err.data.error}`);

    return json;
  };

  return {
    platform: options.platform,
    startTarget: options.startTarget,
    viewport: options.viewport ?? { width: 390, height: 844 },
    reset: async () => {
      ExternalOkPayload.parse(await call({ op: "reset", target: options.startTarget }));
    },
    snapshot: async () => {
      const parsed = ExternalSnapshotPayload.parse(await call({ op: "snapshot" }));

      return {
        location: parsed.location,
        url: parsed.url ?? parsed.location,
        title: parsed.title,
        tree: parsed.tree,
        actions: parsed.actions,
      };
    },
    perform: async (action) => {
      ExternalOkPayload.parse(await call({ op: "perform", action: z.json().parse(action) }));
    },
    screenshot: async (filePath) => {
      const parsed = ExternalOkPayload.parse(await call({ op: "screenshot", path: filePath }));

      if (parsed.pngBase64 !== undefined) {
        await writeFile(filePath, Buffer.from(parsed.pngBase64, "base64"));
      }
    },
    close: async () => {
      if (closed) return;
      closed = true;

      try {
        child.stdin.write(`${JSON.stringify({ op: "quit" })}\n`);
        child.stdin.end();
      } catch {
        // Ignore write-after-close.
      }

      lines.close();

      await new Promise<void>((done) => {
        if (exited || child.exitCode !== null) {
          done();

          return;
        }

        const timer = setTimeout(() => {
          child.kill("SIGKILL");
          done();
        }, 2_000);

        child.once("close", () => {
          clearTimeout(timer);
          done();
        });
      });
    },
  };
};
