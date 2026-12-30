import { execFile, spawn, type ChildProcessWithoutNullStreams } from "node:child_process";
import { copyFile, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createInterface, type Interface } from "node:readline";
import { promisify } from "node:util";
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
import { canonicalize, locationPatternOf } from "./url-pattern.ts";

const execFileAsync = promisify(execFile);

export const PlatformKind = z.enum(["web", "electron", "mobile", "desktop"]);

export type PlatformKind = z.infer<typeof PlatformKind>;

export type DriverSnapshot = {
  readonly location: string;
  readonly url: string;
  readonly title: string;
  readonly tree: readonly AriaNode[];
  readonly actions: readonly EngineAction[];
  readonly errors?: readonly string[] | undefined;
};

export type AppDriver = {
  readonly platform: PlatformKind;
  readonly startTarget: string;
  readonly viewport: { readonly width: number; readonly height: number };
  readonly reset: () => Promise<void>;
  readonly snapshot: () => Promise<DriverSnapshot>;
  readonly perform: (action: EngineAction) => Promise<void>;
  /** Optional atomic replay+act fast path (used by headless native drivers like Anomaly Rune). */
  readonly runPath?: (
    replayPath: readonly EngineAction[],
    action: EngineAction,
  ) => Promise<DriverSnapshot>;
  readonly screenshot: (filePath: string) => Promise<void>;
  readonly close: () => Promise<void>;
};

type RawControl = {
  readonly domIndex: number;
  readonly kind: "navigate" | "click" | "select";
  readonly role: string;
  readonly name: string;
  readonly target: string;
  readonly href: string;
  readonly value?: string | undefined;
  readonly disabled: boolean;
  readonly visible: boolean;
  readonly clickLabel: "none" | "ancestor" | "for";
  readonly inputId: string;
};

const interactiveSelector = [
  "a[href]",
  "button",
  '[role="button"]',
  '[role="tab"]',
  '[role="link"]',
  '[role="menuitem"]',
  '[role="option"]',
  '[role="switch"]',
  '[role="checkbox"]',
  '[role="radio"]',
  '[aria-haspopup]:not([aria-haspopup="false"])',
  "[aria-expanded]",
  "button[popovertarget]",
  "details > summary",
  'input[type="radio"]',
  'input[type="checkbox"]',
  "select",
].join(", ");

// Serialized into the browser page by Playwright; must remain self-contained.
const readInteractiveControls = (elements: Element[]): RawControl[] => {
  const rendered = (node: Element | null): string =>
    node instanceof HTMLElement ? node.innerText : (node?.textContent ?? "");

  const hasVisibleBox = (el: Element): boolean => {
    if (!(el instanceof HTMLElement)) return false;

    if (el.closest('[inert], [aria-hidden="true"], dialog:not([open])') !== null) return false;

    const ownStyle = window.getComputedStyle(el);

    if (
      ownStyle.display === "none" ||
      ownStyle.visibility === "hidden" ||
      ownStyle.opacity === "0" ||
      ownStyle.pointerEvents === "none"
    )
      return false;

    let ancestor: HTMLElement | null = el.parentElement;

    while (ancestor !== null) {
      const style = window.getComputedStyle(ancestor);

      if (style.display === "none" || style.visibility === "hidden" || style.opacity === "0")
        return false;
      ancestor = ancestor.parentElement;
    }

    const rect = el.getBoundingClientRect();

    return rect.width > 1 && rect.height > 1;
  };

  const isUnoccluded = (clickEl: Element, altEl?: Element | null): boolean => {
    const rect = clickEl.getBoundingClientRect();
    const left = Math.max(0, rect.left);
    const top = Math.max(0, rect.top);
    const right = Math.min(window.innerWidth, rect.right);
    const bottom = Math.min(window.innerHeight, rect.bottom);

    if (right - left <= 1 || bottom - top <= 1) return true;

    const hit = document.elementFromPoint((left + right) / 2, (top + bottom) / 2);

    if (hit === null) return true;

    if (clickEl.contains(hit) || hit.contains(clickEl)) return true;

    if (altEl !== null && altEl !== undefined && (altEl.contains(hit) || hit.contains(altEl)))
      return true;

    return false;
  };

  const openModals = [
    ...document.querySelectorAll(
      'dialog[open], [role="dialog"][aria-modal="true"], [role="alertdialog"][aria-modal="true"]',
    ),
  ].filter((modal) => hasVisibleBox(modal));

  const activeModal = openModals.at(-1) ?? null;

  const results: RawControl[] = [];

  for (const [domIndex, el] of elements.entries()) {
    const tag = el.tagName.toLowerCase();
    const roleAttr = el.getAttribute("role");
    const inputType = el instanceof HTMLInputElement ? el.type.toLowerCase() : "";

    const role =
      roleAttr ??
      (tag === "a"
        ? "link"
        : tag === "summary"
          ? "button"
          : tag === "input" && (inputType === "radio" || inputType === "checkbox")
            ? inputType
            : tag === "select"
              ? "combobox"
              : tag);

    const href = el.getAttribute("href") ?? "";

    const disabled =
      el.hasAttribute("disabled") ||
      el.getAttribute("aria-disabled") === "true" ||
      (el instanceof HTMLButtonElement && el.disabled) ||
      (el instanceof HTMLInputElement && el.disabled) ||
      (el instanceof HTMLSelectElement && el.disabled);

    // Skip already-checked radio inputs/ARIA radios and already-selected tabs (no-op clicks).
    if (el instanceof HTMLInputElement && inputType === "radio" && el.checked) continue;

    if (role === "radio" && el.getAttribute("aria-checked") === "true") continue;

    if (role === "tab" && el.getAttribute("aria-selected") === "true") continue;

    let visible = hasVisibleBox(el);
    let clickLabel: "none" | "ancestor" | "for" = "none";
    let labelText = "";
    let clickTarget: Element = el;

    if (el instanceof HTMLInputElement && (inputType === "radio" || inputType === "checkbox")) {
      const ancestorLabel = el.closest("label");
      const associatedLabel = el.labels?.[0] ?? ancestorLabel;

      if (associatedLabel !== null) {
        labelText = rendered(associatedLabel);

        if (!visible && hasVisibleBox(associatedLabel)) {
          visible = true;
          clickLabel = ancestorLabel !== null ? "ancestor" : "for";
          clickTarget = associatedLabel;
        }
      }
    } else if (el instanceof HTMLSelectElement) {
      const labelEl = el.labels?.[0] ?? el.closest("label");

      if (labelEl !== null) {
        const clone = labelEl.cloneNode(true);

        if (clone instanceof HTMLElement) {
          for (const sel of clone.querySelectorAll("select")) sel.remove();
          labelText = clone.textContent ?? "";
        }
      }
    }

    if (visible && activeModal !== null && !activeModal.contains(clickTarget)) {
      visible = false;
    }

    if (visible && !isUnoccluded(clickTarget, el)) {
      visible = false;
    }

    const labelledBy = (el.getAttribute("aria-labelledby") ?? "")
      .split(/\s+/)
      .map((id) => rendered(document.getElementById(id)))
      .join(" ");

    const label = el.getAttribute("aria-label") ?? "";
    const heading = rendered(el.querySelector("h1, h2, h3, h4, h5, h6, [role='heading']"));
    const text = rendered(el);

    const name =
      [labelledBy, label, labelText, heading, text]
        .map((part) => part.trim().replace(/\s+/g, " ").slice(0, 80))
        .find((part) => part !== "") ?? "";

    if (el instanceof HTMLSelectElement) {
      if (!visible || disabled || name === "") continue;

      for (const option of el.options) {
        if (option.disabled || option.selected) continue;
        const optLabel = option.text.trim() || option.value;

        results.push({
          domIndex,
          kind: "select",
          role: "combobox",
          name: `${name}: ${optLabel}`,
          target: `select:${name}:${option.value}`,
          href: "",
          value: option.value,
          disabled: false,
          visible: true,
          clickLabel: "none",
          inputId: "",
        });
      }

      continue;
    }

    results.push({
      domIndex,
      kind: tag === "a" && href !== "" ? "navigate" : "click",
      role,
      name,
      target: tag === "a" && href !== "" ? href : `${role}:${name}`,
      href,
      disabled,
      visible,
      clickLabel,
      inputId: el.id,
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

const isLoadingPlaceholder = (tree: readonly AriaNode[]): boolean => {
  if (tree.length === 0) return true;

  return tree.every(
    (node) =>
      (node.role === "status" || node.role === "progressbar") &&
      (node.children === undefined || node.children.length === 0) &&
      (node.text === undefined || /\bloading\b/i.test(node.text)),
  );
};

const waitSettled = async (page: Page): Promise<readonly AriaNode[]> => {
  await page.waitForLoadState("networkidle", { timeout: 2_000 }).catch(() => undefined);
  await page.evaluate(() => document.fonts.ready.then(() => undefined)).catch(() => undefined);

  let prev = "";
  let prevUrl = "";
  let tree: readonly AriaNode[] = [];

  for (let attempt = 0; attempt < 30; attempt += 1) {
    try {
      await nextFrame(page);
      tree = AriaTree.parse(await page.ariaSnapshotJSON());
      const next = structureOf(tree);
      const nextUrl = page.url();

      if (attempt > 0 && next === prev && nextUrl === prevUrl && !isLoadingPlaceholder(tree))
        return tree;
      prev = next;
      prevUrl = nextUrl;
    } catch {
      // Mid-frame client-side navigation destroys the old execution context; wait for the new document.
      await page.waitForLoadState("load", { timeout: 5_000 }).catch(() => undefined);
      await page.waitForLoadState("networkidle", { timeout: 2_000 }).catch(() => undefined);
      prev = "";
      prevUrl = "";
    }
  }

  return tree;
};

const fillableControlSelector = [
  'input:not([type="hidden"]):not([type="checkbox"]):not([type="radio"]):not([type="submit"]):not([type="button"]):not([type="reset"])',
  "textarea",
  '[contenteditable="true"]',
].join(", ");

const applySeededInputs = async (page: Page, seed: SeedConfig | undefined): Promise<void> => {
  if (seed === undefined || seed.formValues.length === 0) return;

  for (const field of seed.formValues) {
    const locator = page
      .getByLabel(new RegExp(field.match, "i"))
      .and(page.locator(fillableControlSelector))
      .first();

    if ((await locator.count()) > 0 && (await locator.isVisible())) {
      await locator.fill(field.value);
    }
  }
};

const disambiguateTarget = (base: string, counts: Map<string, number>): string => {
  const seen = counts.get(base) ?? 0;
  counts.set(base, seen + 1);

  return seen === 0 ? base : `${base}#${seen}`;
};

const buildPageDriver = (options: {
  readonly platform: "web" | "electron";
  readonly page: Page;
  readonly startTarget: string;
  readonly fullPage: boolean;
  readonly exclude: RegExp;
  readonly seed?: SeedConfig | undefined;
  readonly recreatePage?: (() => Promise<Page>) | undefined;
  readonly onClose: () => Promise<void>;
}): AppDriver => {
  const { platform, startTarget, fullPage, exclude, seed, recreatePage, onClose } = options;
  const startUrl = canonicalize(startTarget, startTarget);
  let page = options.page;
  const viewport = page.viewportSize() ?? crawlDefaults.viewport;
  const stepRuntimeErrors: string[] = [];

  const recordRuntimeError = (message: string): void => {
    if (!stepRuntimeErrors.includes(message)) stepRuntimeErrors.push(message);
  };

  const attachListeners = (target: Page): void => {
    target.on("pageerror", (error: Error) => {
      recordRuntimeError(`Uncaught pageerror: ${error.message}`);
    });

    target.on("response", (response) => {
      if (response.status() >= 500) {
        recordRuntimeError(`HTTP ${response.status()} on ${response.url()}`);
      }
    });
  };

  attachListeners(page);

  const drainRuntimeErrors = (): void => {
    if (stepRuntimeErrors.length === 0) return;
    const joined = stepRuntimeErrors.splice(0).join("; ");
    throw new Error(joined);
  };

  const reset = async (): Promise<void> => {
    stepRuntimeErrors.length = 0;

    if (recreatePage !== undefined) {
      page = await recreatePage();
      attachListeners(page);
    }

    const response =
      startUrl !== null
        ? await page.goto(startUrl.href, { waitUntil: "load" })
        : await page.reload({ waitUntil: "load" });

    if (response !== null && response.status() >= 400) {
      recordRuntimeError(`HTTP ${response.status()} on ${response.url()}`);
    }

    await waitSettled(page);
  };

  const snapshot = async (): Promise<DriverSnapshot> => {
    const tree = await waitSettled(page);
    const currentHref = page.url();
    const currentUrl = canonicalize(currentHref, currentHref);
    const location = locationPatternOf(currentHref);
    const title = (await page.title()).trim() || location;

    const rawControls = await page
      .locator(interactiveSelector)
      .evaluateAll(readInteractiveControls);

    const actions: EngineAction[] = [];
    const targetCounts = new Map<string, number>();

    for (const ctrl of rawControls) {
      if (!ctrl.visible || ctrl.disabled) continue;

      if (ctrl.kind === "navigate") {
        let rawTarget: URL | null = null;

        try {
          rawTarget = new URL(ctrl.href, currentHref);
        } catch {
          rawTarget = null;
        }

        const resolved = canonicalize(ctrl.href, currentHref);

        const isHashRoute =
          rawTarget !== null &&
          (rawTarget.hash.startsWith("#/") || rawTarget.hash.startsWith("#!/"));

        const hashRoutePath =
          isHashRoute && rawTarget !== null
            ? `/${(rawTarget.hash.startsWith("#!/") ? rawTarget.hash.slice(2) : rawTarget.hash.slice(1)).replace(/^\/+/, "")}`
            : "";

        if (
          rawTarget === null ||
          resolved === null ||
          (startUrl !== null && resolved.origin !== startUrl.origin) ||
          exclude.test(resolved.pathname) ||
          (isHashRoute && exclude.test(hashRoutePath))
        )
          continue;

        const targetHref = isHashRoute ? `${resolved.href}${rawTarget.hash}` : resolved.href;

        const currentNormalized = (() => {
          try {
            const parsedCurrent = new URL(currentHref);

            return parsedCurrent.hash.startsWith("#/") || parsedCurrent.hash.startsWith("#!/")
              ? `${currentUrl?.href ?? currentHref}${parsedCurrent.hash}`
              : (currentUrl?.href ?? currentHref);
          } catch {
            return currentUrl?.href ?? currentHref;
          }
        })();

        if (targetHref === currentNormalized) continue;

        actions.push({
          kind: "navigate",
          role: "link",
          name: ctrl.name || (isHashRoute ? rawTarget.hash : resolved.pathname),
          target: targetHref,
        });
      } else if (ctrl.kind === "select") {
        actions.push({
          kind: "select",
          role: ctrl.role,
          name: ctrl.name,
          target: disambiguateTarget(ctrl.target, targetCounts),
          value: ctrl.value,
        });
      } else {
        if (ctrl.name === "") continue;

        actions.push({
          kind: "click",
          role: ctrl.role,
          name: ctrl.name,
          target: disambiguateTarget(`${ctrl.role}:${ctrl.name}`, targetCounts),
        });
      }
    }

    if (seed !== undefined) {
      for (const extra of seed.extraUrls) {
        let rawExtra: URL | null = null;

        try {
          rawExtra = new URL(extra, currentHref);
        } catch {
          rawExtra = null;
        }

        const resolved = canonicalize(extra, currentHref);

        if (
          rawExtra === null ||
          resolved === null ||
          (startUrl !== null && resolved.origin !== startUrl.origin)
        )
          continue;

        const isHashExtra = rawExtra.hash.startsWith("#/") || rawExtra.hash.startsWith("#!/");
        const extraHref = isHashExtra ? `${resolved.href}${rawExtra.hash}` : resolved.href;

        actions.push({
          kind: "navigate",
          role: "link",
          name: isHashExtra ? rawExtra.hash : resolved.pathname,
          target: extraHref,
        });
      }
    }

    const errors = stepRuntimeErrors.length > 0 ? stepRuntimeErrors.splice(0) : undefined;

    return { location, url: currentHref, title, tree, actions, errors };
  };

  const perform = async (action: EngineAction): Promise<void> => {
    stepRuntimeErrors.length = 0;

    switch (action.kind) {
      case "navigate": {
        const response = await page.goto(action.target, { waitUntil: "load" });

        if (response !== null && response.status() >= 400)
          throw new Error(`HTTP ${response.status()}`);
        await waitSettled(page);
        drainRuntimeErrors();

        return;
      }

      case "fill": {
        const input = page
          .getByLabel(action.name, { exact: false })
          .and(page.locator(fillableControlSelector))
          .first();

        await input.fill(action.value ?? "");
        await waitSettled(page);
        drainRuntimeErrors();

        return;
      }

      case "select": {
        const candidates = page.locator(interactiveSelector);
        const controls = await candidates.evaluateAll(readInteractiveControls);
        const targetCounts = new Map<string, number>();
        let matchDomIndex = -1;

        for (const ctrl of controls) {
          if (!ctrl.visible || ctrl.disabled || ctrl.kind !== "select") continue;
          const assigned = disambiguateTarget(ctrl.target, targetCounts);

          if (assigned === action.target) {
            matchDomIndex = ctrl.domIndex;
            break;
          }
        }

        if (matchDomIndex === -1)
          throw new Error(`Select control not found: ${action.name} (${action.target})`);

        await candidates.nth(matchDomIndex).selectOption(action.value ?? "", { timeout: 5_000 });
        await waitSettled(page);
        drainRuntimeErrors();

        return;
      }

      default: {
        await applySeededInputs(page, seed);
        const candidates = page.locator(interactiveSelector);
        const controls = await candidates.evaluateAll(readInteractiveControls);

        const targetCounts = new Map<string, number>();
        let matchDomIndex = -1;
        let clickLabel: "none" | "ancestor" | "for" = "none";
        let inputId = "";

        for (const ctrl of controls) {
          if (!ctrl.visible || ctrl.disabled || ctrl.kind !== "click" || ctrl.name === "") continue;
          const assigned = disambiguateTarget(`${ctrl.role}:${ctrl.name}`, targetCounts);

          if (assigned === action.target) {
            matchDomIndex = ctrl.domIndex;
            clickLabel = ctrl.clickLabel;
            inputId = ctrl.inputId;
            break;
          }
        }

        if (matchDomIndex === -1)
          throw new Error(`Control not found: ${action.role} "${action.name}" (${action.target})`);

        const targetLocator =
          clickLabel === "ancestor"
            ? candidates.nth(matchDomIndex).locator("xpath=ancestor::label[1]")
            : clickLabel === "for" && inputId !== ""
              ? page.locator(`label[for=${JSON.stringify(inputId)}]`).first()
              : candidates.nth(matchDomIndex);

        await targetLocator.click({ timeout: 5_000 });
        await waitSettled(page);
        drainRuntimeErrors();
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
  readonly reducedMotion?: "reduce" | "no-preference" | undefined;
};

/** Deep Playwright driver for local web apps (multi-level clicks, tabs, modals, radios, selects, links, forms). */
export const createPlaywrightWebDriver = async (
  context: BrowserContext,
  options: PlaywrightWebDriverOptions,
): Promise<AppDriver> => {
  const start = canonicalize(options.startUrl, options.startUrl);

  if (start === null) throw new Error(`Not an http(s) URL: ${options.startUrl}`);
  const reducedMotion = options.reducedMotion ?? "reduce";
  const browser = context.browser();
  const initialPage = await context.newPage();
  const viewport = initialPage.viewportSize() ?? crawlDefaults.viewport;

  let workingContext: BrowserContext | null = null;
  let currentPage: Page = initialPage;
  let recreatePage: (() => Promise<Page>) | undefined;

  try {
    await initialPage.emulateMedia({ reducedMotion });

    if (browser !== null) {
      const initialStorageState = await context.storageState();

      recreatePage = async (): Promise<Page> => {
        if (workingContext !== null) {
          await workingContext.close();
        } else if (!initialPage.isClosed()) {
          await initialPage.close();
        }

        workingContext = await browser.newContext({
          viewport,
          storageState: initialStorageState,
          reducedMotion,
        });
        currentPage = await workingContext.newPage();

        return currentPage;
      };
    }
  } catch (error) {
    if (!initialPage.isClosed()) await initialPage.close().catch(() => undefined);
    throw error;
  }

  return buildPageDriver({
    platform: "web",
    page: initialPage,
    startTarget: start.href,
    fullPage: options.fullPage ?? crawlDefaults.fullPage,
    exclude: options.exclude ?? crawlDefaults.exclude,
    seed: options.seed,
    recreatePage,
    onClose: async () => {
      if (workingContext !== null) {
        await workingContext.close();
      } else if (!currentPage.isClosed()) {
        await currentPage.close();
      }
    },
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

// ============================================================================
// Native Anomaly Rune Desktop Driver (e.g. native desktop app)
// ============================================================================

const RuneElement = z.object({
  path: z.string(),
  role: z.string().optional(),
  key: z.string().optional(),
  label: z.string().optional(),
  text: z.string().optional(),
  help: z.string().optional(),
  level: z.number().int().nonnegative().optional(),
  rect: z.tuple([z.number(), z.number(), z.number(), z.number()]).optional(),
  clips: z.boolean().optional(),
  opacity: z.number().optional(),
  layerOpacity: z.number().optional(),
  focusable: z.boolean().optional(),
  inert: z.boolean().optional(),
  disabled: z.boolean().optional(),
  expanded: z.boolean().optional(),
  checked: z.boolean().optional(),
  selected: z.boolean().optional(),
  pressed: z.boolean().optional(),
});

const RuneTreeDump = z.object({
  viewport: z.tuple([z.number(), z.number()]).optional(),
  elements: z.array(RuneElement),
});

export type RuneElement = z.infer<typeof RuneElement>;

export type RuneTreeDump = z.infer<typeof RuneTreeDump>;

const structuralKeyMarker =
  /(?:^hq-board-tab-|-modal$|-popover$|-dialog$|-drawer$|-page$|-pane$|^modal-|^popover-)/;

const liveFeedbackRoles = new Set(["status", "alert", "log", "progressbar"]);

const runeInteractiveRoles = new Set([
  "button",
  "tab",
  "link",
  "checkbox",
  "radio",
  "switch",
  "menuitem",
  "combobox",
  "option",
]);

const isRuneVisible = (el: RuneElement): boolean => {
  if (el.inert === true) return false;

  if ((el.layerOpacity ?? el.opacity ?? 1) <= 0) return false;

  if (el.rect !== undefined && (el.rect[2] <= 0 || el.rect[3] <= 0)) return false;

  return true;
};

type MutableRuneNode = {
  readonly role: string;
  readonly level?: number | undefined;
  readonly states: string[];
  readonly children: MutableRuneNode[];
};

type MutableAriaOutput = {
  role: string;
  level?: number;
  states?: readonly string[];
  children?: readonly AriaNode[];
};

const toAriaNode = (node: MutableRuneNode): AriaNode => {
  const out: MutableAriaOutput = { role: node.role };

  if (node.level !== undefined) out.level = node.level;

  if (node.states.length > 0) out.states = node.states;

  if (node.children.length > 0) out.children = node.children.map(toAriaNode);

  return out;
};

/** Converts an Anomaly Rune `--tree` JSON dump into a nested cross-platform `AriaNode[]`. */
export const runeTreeToA11yTree = (dump: RuneTreeDump): AriaNode[] => {
  const nodesByPath = new Map<string, MutableRuneNode>();
  const hiddenPaths = new Set<string>();
  const roots: MutableRuneNode[] = [];

  for (const el of dump.elements) {
    const slash = el.path.lastIndexOf("/");
    const parentPath = slash === -1 ? undefined : el.path.slice(0, slash);

    if ((parentPath !== undefined && hiddenPaths.has(parentPath)) || !isRuneVisible(el)) {
      hiddenPaths.add(el.path);
      continue;
    }

    const role = el.role ?? "group";
    const states: string[] = [];

    if (el.expanded === true) states.push("expanded");

    if (el.disabled === true) states.push("disabled");

    if (el.checked === true) states.push("checked");

    if (el.selected === true) states.push("selected");

    if (el.pressed === true) states.push("pressed");

    if (
      liveFeedbackRoles.has(role) &&
      ((el.text !== undefined && el.text.trim() !== "") ||
        (el.label !== undefined && el.label.trim() !== ""))
    )
      states.push("nonempty");

    if (el.key !== undefined && structuralKeyMarker.test(el.key)) states.push(`key:${el.key}`);

    const node: MutableRuneNode = {
      role,
      level: el.level,
      states,
      children: [],
    };

    nodesByPath.set(el.path, node);
    const parent = parentPath === undefined ? undefined : nodesByPath.get(parentPath);

    if (parent !== undefined) {
      parent.children.push(node);
    } else {
      roots.push(node);
    }
  }

  return roots.map(toAriaNode);
};

type ClipBox = {
  readonly left: number;
  readonly top: number;
  readonly right: number;
  readonly bottom: number;
};

const intersectBox = (a: ClipBox, rect: readonly [number, number, number, number]): ClipBox => ({
  left: Math.max(a.left, rect[0]),
  top: Math.max(a.top, rect[1]),
  right: Math.min(a.right, rect[0] + rect[2]),
  bottom: Math.min(a.bottom, rect[1] + rect[3]),
});

const centerInBox = (rect: readonly [number, number, number, number], box: ClipBox): boolean => {
  const cx = rect[0] + rect[2] / 2;
  const cy = rect[1] + rect[3] / 2;

  return cx >= box.left && cx <= box.right && cy >= box.top && cy <= box.bottom;
};

/** Extracts deterministic interactive tap actions from a Rune `--tree` JSON dump. */
export const runeTreeToActions = (dump: RuneTreeDump): EngineAction[] => {
  const actions: EngineAction[] = [];

  const rootClip: ClipBox =
    dump.viewport === undefined
      ? {
          left: Number.NEGATIVE_INFINITY,
          top: Number.NEGATIVE_INFINITY,
          right: Number.POSITIVE_INFINITY,
          bottom: Number.POSITIVE_INFINITY,
        }
      : { left: 0, top: 0, right: dump.viewport[0], bottom: dump.viewport[1] };

  const clipsByPath = new Map<string, ClipBox>();
  const hiddenPaths = new Set<string>();

  for (const el of dump.elements) {
    const slash = el.path.lastIndexOf("/");
    const parentPath = slash === -1 ? undefined : el.path.slice(0, slash);

    const inherited =
      parentPath === undefined ? rootClip : (clipsByPath.get(parentPath) ?? rootClip);

    const ownClip =
      el.clips === true && el.rect !== undefined ? intersectBox(inherited, el.rect) : inherited;

    clipsByPath.set(el.path, ownClip);

    if ((parentPath !== undefined && hiddenPaths.has(parentPath)) || !isRuneVisible(el)) {
      hiddenPaths.add(el.path);
      continue;
    }

    if (el.disabled === true) continue;

    if (el.rect !== undefined && !centerInBox(el.rect, inherited)) continue;

    if (el.key === undefined || el.key === "") continue;

    const role = el.role ?? "group";

    if (role === "textbox") continue;

    const isInteractive = el.focusable === true || runeInteractiveRoles.has(role);

    if (!isInteractive) continue;

    const rawName = el.label ?? el.text ?? el.help ?? el.key;
    const name = rawName.trim().replace(/\s+/g, " ").slice(0, 80);

    if (name === "") continue;

    actions.push({
      kind: "tap",
      role,
      name,
      target: el.key,
    });
  }

  return actions;
};

const inferRuneLocation = (dump: RuneTreeDump, fallback: string): string => {
  const modalKey = dump.elements.find(
    (el) =>
      isRuneVisible(el) &&
      el.key !== undefined &&
      /(?:-modal$|-popover$|-dialog$|-drawer$)/.test(el.key),
  )?.key;

  if (modalKey !== undefined) return `${fallback}/${modalKey}`;

  const routePaneKey = dump.elements.find(
    (el) =>
      isRuneVisible(el) &&
      el.key !== undefined &&
      el.key.endsWith("-pane") &&
      el.key !== "hq-board-pane" &&
      el.key !== "hq-chat-pane",
  )?.key;

  if (routePaneKey !== undefined) return `${fallback}/${routePaneKey}`;

  const tabKey = dump.elements.find(
    (el) => isRuneVisible(el) && el.key !== undefined && el.key.startsWith("hq-board-tab-"),
  )?.key;

  if (tabKey !== undefined) return `${fallback}/${tabKey}`;

  return fallback;
};

/** Lists all demo scenes exposed by an Anomaly Rune binary (`--list-scenes`). */
export const listRuneScenes = async (binary: string): Promise<string[]> => {
  const { stdout } = await execFileAsync(binary, ["--list-scenes"], { encoding: "utf8" });

  return stdout
    .split("\n")
    .map((line) => line.trim())
    .filter((line) => line !== "" && !line.startsWith("Available") && !line.includes(" "));
};

export type RuneDesktopDriverOptions = {
  readonly binary: string;
  readonly scene?: string | undefined;
  readonly theme?: "dark" | "light" | undefined;
  readonly size?: string | undefined;
  readonly realtime?: boolean | undefined;
  readonly env?: Readonly<Record<string, string>> | undefined;
};

type ViewportSize = { readonly width: number; readonly height: number };

const parseViewportSize = (size: string): ViewportSize => {
  const match = /^(\d+)x(\d+)$/.exec(size);

  if (match?.[1] !== undefined && match[2] !== undefined)
    return { width: Number(match[1]), height: Number(match[2]) };

  return { width: 1280, height: 800 };
};

/**
 * First-class native desktop driver for Anomaly Rune apps (such as native desktop apps).
 * Replays each BFS action path atomically via Rune's headless `--script`, `--tree`, and `--snap`.
 */
export const createRuneDesktopDriver = async (
  options: RuneDesktopDriverOptions,
): Promise<AppDriver> => {
  const workDir = await mkdtemp(join(tmpdir(), "flowshot-rune-"));
  const size = options.size ?? "1280x800";
  const theme = options.theme ?? "dark";
  const baseLocation = options.scene ?? "live";
  let runSeq = 0;
  let lastSnapPath: string | null = null;
  let pendingActions: EngineAction[] = [];

  const executeSteps = async (steps: readonly EngineAction[]): Promise<DriverSnapshot> => {
    runSeq += 1;
    const treePath = join(workDir, `step-${runSeq}.tree.json`);
    const snapPath = join(workDir, `step-${runSeq}.png`);
    const cliArgs: string[] = [];

    if (options.scene !== undefined) cliArgs.push("--scene", options.scene);

    if (options.realtime === true) cliArgs.push("--realtime");

    cliArgs.push("--theme", theme, "--size", size, "--tree", treePath, "--snap", snapPath);

    if (steps.length > 0) {
      const scriptPath = join(workDir, `step-${runSeq}.script.json`);

      const events = steps.map((step, index) => ({
        t: Number((0.05 + index * 0.12).toFixed(2)),
        type: "tap",
        key: step.target,
      }));

      await writeFile(scriptPath, `${JSON.stringify(events, null, 2)}\n`);
      const settleAt = Number((0.2 + steps.length * 0.12).toFixed(2));
      cliArgs.push("--script", scriptPath, "--at", String(settleAt));
    } else if (options.realtime === true) {
      cliArgs.push("--at", "0.5");
    }

    try {
      await execFileAsync(options.binary, cliArgs, {
        encoding: "utf8",
        env: options.env === undefined ? process.env : { ...process.env, ...options.env },
        maxBuffer: 16 * 1024 * 1024,
      });
    } catch (error) {
      const withStderr = z.object({ stderr: z.string() }).safeParse(error);

      const detail =
        withStderr.success && withStderr.data.stderr.trim() !== ""
          ? withStderr.data.stderr.trim()
          : error instanceof Error
            ? error.message
            : String(error);

      throw new Error(detail || "Rune binary exited with non-zero status");
    }

    const dump = RuneTreeDump.parse(JSON.parse(await readFile(treePath, "utf8")));
    lastSnapPath = snapPath;
    const location = inferRuneLocation(dump, baseLocation);
    const tree = runeTreeToA11yTree(dump);
    const actions = runeTreeToActions(dump);

    return {
      location,
      url: `rune://${location}`,
      title: location,
      tree,
      actions,
    };
  };

  return {
    platform: "desktop",
    startTarget:
      options.scene === undefined ? options.binary : `${options.binary} --scene ${options.scene}`,
    viewport: parseViewportSize(size),
    reset: async () => {
      pendingActions = [];
    },
    snapshot: () => executeSteps(pendingActions),
    perform: async (action) => {
      pendingActions = [...pendingActions, action];
    },
    runPath: (replayPath, action) => executeSteps([...replayPath, action]),
    screenshot: async (filePath) => {
      if (lastSnapPath === null) {
        await executeSteps(pendingActions);
      }

      if (lastSnapPath !== null) {
        await copyFile(lastSnapPath, filePath);
      }
    },
    close: async () => {
      await rm(workDir, { recursive: true, force: true });
    },
  };
};

// ============================================================================
// Pluggable External CLI Driver (Mobile agent-device/Appium, macOS AX, etc.)
// ============================================================================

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
