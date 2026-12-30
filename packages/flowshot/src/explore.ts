import { mkdir, readFile, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { z } from "zod";
import { codeGraphFileName, linkDiscoveryToSource, type CodeGraphBundle } from "./code-link.ts";
import type { AppDriver } from "./driver.ts";
import { PlatformKind } from "./driver.ts";
import { shortHash } from "./fingerprint.ts";
import {
  extractStaticInventory,
  filterInventoryForPlatform,
  type SeedConfig,
} from "./inventory.ts";
import {
  CoverageReport,
  EngineAction,
  EngineDiscoveredState,
  EngineExploreError,
  EngineTransition,
  LeanEngineSession,
  leanEngineVersion,
  type StaticTarget,
} from "./lean-engine.ts";
import {
  imagePath,
  manifestFileName,
  manifestVersion,
  screensDirName,
  type CrawlError,
  type Manifest,
  type Screen,
} from "./manifest.ts";

export const qaReportFileName = "qa-report.json";

export const QaReport = z.object({
  version: z.literal(1),
  platform: PlatformKind,
  startTarget: z.string(),
  engineVersion: z.string(),
  createdAt: z.string(),
  stats: z.object({
    discoveredStates: z.number().int().nonnegative(),
    transitions: z.number().int().nonnegative(),
    stepsExecuted: z.number().int().nonnegative(),
    errors: z.number().int().nonnegative(),
    budgetExhausted: z.boolean(),
    durationMs: z.number().nonnegative(),
  }),
  discovered: z.array(EngineDiscoveredState),
  transitions: z.array(EngineTransition),
  errors: z.array(EngineExploreError),
  coverage: CoverageReport,
});

export type QaReport = z.infer<typeof QaReport>;

export type ExploreEvent =
  | {
      readonly kind: "discovered";
      readonly stateId: string;
      readonly location: string;
      readonly title: string;
      readonly depth: number;
    }
  | {
      readonly kind: "transition";
      readonly fromState: string;
      readonly action: EngineAction;
      readonly toState: string;
    }
  | {
      readonly kind: "error";
      readonly fromState: string;
      readonly action: EngineAction;
      readonly message: string;
    };

export type ExploreOptions = {
  readonly outDir: string;
  readonly maxStates?: number | undefined;
  readonly maxDepth?: number | undefined;
  readonly maxSteps?: number | undefined;
  readonly sourceDir?: string | undefined;
  readonly targets?: readonly StaticTarget[] | undefined;
  readonly seed?: SeedConfig | undefined;
  readonly engineBinary?: string | undefined;
  readonly onEvent?: ((event: ExploreEvent) => void) | undefined;
};

export type ExploreResult = {
  readonly manifest: Manifest;
  readonly report: QaReport;
  readonly codeGraph?: CodeGraphBundle | undefined;
};

type CapturedMeta = {
  readonly id: string;
  readonly title: string;
  readonly location: string;
  readonly url: string;
  readonly structureHash: string;
  readonly kind: "page" | "state";
  readonly reachedFrom: {
    readonly screenId: string;
    readonly trigger: { readonly role: string; readonly name: string };
  } | null;
};

const firstLine = (text: string): string => text.split("\n")[0] ?? "";

const mergeTargets = (
  fromSource: readonly StaticTarget[],
  fromSeed: readonly StaticTarget[],
  explicit: readonly StaticTarget[],
): StaticTarget[] => {
  const byId = new Map<string, StaticTarget>();

  for (const list of [fromSource, fromSeed, explicit]) {
    for (const target of list) {
      if (!byId.has(target.id)) byId.set(target.id, target);
    }
  }

  return [...byId.values()].toSorted((a, b) => a.id.localeCompare(b.id));
};

const makeStateId = (location: string, structureHash: string): string =>
  shortHash(`state:${location}:${structureHash}`);

/**
 * Runs a formally-verified deterministic BFS state-graph exploration driven by the Lean 4
 * `flowshot-engine` binary across any `AppDriver` (Web, Electron, Mobile, or Desktop).
 *
 * Writes both a viewer-compatible `manifest.json` + screenshots and a Lean-certified
 * `qa-report.json` with replay paths and static-vs-dynamic coverage diffs.
 */
export const exploreApp = async (
  driver: AppDriver,
  options: ExploreOptions,
): Promise<ExploreResult> => {
  const started = Date.now();
  const shotsDir = join(options.outDir, screensDirName);
  await rm(shotsDir, { recursive: true, force: true });
  await rm(join(options.outDir, manifestFileName), { force: true });
  await rm(join(options.outDir, qaReportFileName), { force: true });
  await rm(join(options.outDir, codeGraphFileName), { force: true });
  await mkdir(shotsDir, { recursive: true });

  const fromSource =
    options.sourceDir === undefined
      ? []
      : filterInventoryForPlatform(
          await extractStaticInventory(options.sourceDir),
          driver.platform,
        );

  const targets = mergeTargets(fromSource, options.seed?.targets ?? [], options.targets ?? []);
  const engineVersion = await leanEngineVersion(options.engineBinary);

  const session = await LeanEngineSession.start(
    {
      maxStates: options.maxStates,
      maxDepth: options.maxDepth,
      maxSteps: options.maxSteps,
      destructiveKeywords: options.seed?.destructiveKeywords,
    },
    options.engineBinary,
  );

  const captured = new Map<string, CapturedMeta>();
  const screenOrder: string[] = [];

  try {
    await driver.reset();
    const startSnap = await driver.snapshot();
    const startStructure = await session.fingerprint(startSnap.tree);
    const startHash = shortHash(startStructure);
    const startId = makeStateId(startSnap.location, startHash);

    await driver.screenshot(join(options.outDir, imagePath(startId)));
    captured.set(startId, {
      id: startId,
      title: startSnap.title,
      location: startSnap.location,
      url: startSnap.url,
      structureHash: startHash,
      kind: "page",
      reachedFrom: null,
    });
    screenOrder.push(startId);
    options.onEvent?.({
      kind: "discovered",
      stateId: startId,
      location: startSnap.location,
      title: startSnap.title,
      depth: 0,
    });

    const initialErrors: EngineExploreError[] = [];

    if (startSnap.errors !== undefined && startSnap.errors.length > 0) {
      const startAction: EngineAction = {
        kind: "navigate",
        role: "document",
        name: startSnap.location,
        target: startSnap.url,
      };

      for (const message of startSnap.errors) {
        const errMessage = firstLine(message);
        initialErrors.push({ fromState: startId, action: startAction, message: errMessage });
        options.onEvent?.({
          kind: "error",
          fromState: startId,
          action: startAction,
          message: errMessage,
        });
      }
    }

    await session.observeStart({
      stateId: startId,
      title: startSnap.title,
      location: startSnap.location,
      actions: startSnap.actions,
    });

    let donePayload:
      | {
          readonly budgetExhausted: boolean;
          readonly discovered: readonly EngineDiscoveredState[];
          readonly transitions: readonly EngineTransition[];
          readonly errors: readonly EngineExploreError[];
          readonly stepsExecuted: number;
        }
      | undefined;

    for (;;) {
      const cmd = await session.next();

      if (cmd.kind === "done") {
        donePayload = cmd;
        break;
      }

      const { work } = cmd;

      try {
        let snap;

        if (driver.runPath !== undefined) {
          snap = await driver.runPath(work.replayPath, work.action);
        } else {
          await driver.reset();

          for (const stepAction of work.replayPath) {
            await driver.perform(stepAction);
          }

          await driver.perform(work.action);
          snap = await driver.snapshot();
        }

        if (snap.errors !== undefined && snap.errors.length > 0) {
          throw new Error(snap.errors.join("; "));
        }

        const structure = await session.fingerprint(snap.tree);
        const structureHash = shortHash(structure);
        const toStateId = makeStateId(snap.location, structureHash);

        const rec = await session.record({
          work,
          toStateId,
          title: snap.title,
          location: snap.location,
          actions: snap.actions,
        });

        options.onEvent?.({
          kind: "transition",
          fromState: work.fromState,
          action: work.action,
          toState: toStateId,
        });

        if (rec.isNew && !captured.has(toStateId)) {
          await driver.screenshot(join(options.outDir, imagePath(toStateId)));
          const parentMeta = captured.get(work.fromState);
          const sameLocation = parentMeta?.location === snap.location;
          const title = sameLocation ? `${parentMeta.title} · ${work.action.name}` : snap.title;

          captured.set(toStateId, {
            id: toStateId,
            title,
            location: snap.location,
            url: snap.url,
            structureHash,
            kind: sameLocation ? "state" : "page",
            reachedFrom: {
              screenId: work.fromState,
              trigger: { role: work.action.role, name: work.action.name },
            },
          });
          screenOrder.push(toStateId);
          options.onEvent?.({
            kind: "discovered",
            stateId: toStateId,
            location: snap.location,
            title,
            depth: work.depth + 1,
          });
        }
      } catch (error) {
        const message = firstLine(error instanceof Error ? error.message : String(error));
        await session.recordError(work, message);
        options.onEvent?.({
          kind: "error",
          fromState: work.fromState,
          action: work.action,
          message,
        });
      }
    }

    const coverage = await session.audit(targets);
    const durationMs = Date.now() - started;
    const createdAt = new Date(started).toISOString();

    const screens: Screen[] = screenOrder.flatMap((id): Screen[] => {
      const meta = captured.get(id);

      if (meta === undefined) return [];

      if (meta.kind === "state" && meta.reachedFrom !== null) {
        return [
          {
            kind: "state",
            id: meta.id,
            title: meta.title,
            urlPattern: meta.location,
            structureHash: meta.structureHash,
            image: imagePath(meta.id),
            examples: [{ url: meta.url, visited: true }],
            reachedFrom: meta.reachedFrom,
          },
        ];
      }

      return [
        {
          kind: "page",
          id: meta.id,
          title: meta.title,
          urlPattern: meta.location,
          structureHash: meta.structureHash,
          image: imagePath(meta.id),
          examples: [{ url: meta.url, visited: true }],
          reachedFrom: meta.reachedFrom,
        },
      ];
    });

    const allErrors: EngineExploreError[] = [...initialErrors, ...donePayload.errors];

    const manifestErrors: CrawlError[] = allErrors.map((err) => ({
      url: `${err.fromState} (${err.action.role} "${err.action.name}")`,
      message: err.message,
    }));

    const pageCount = screens.filter((screen) => screen.kind === "page").length;
    const stateCount = screens.filter((screen) => screen.kind === "state").length;

    const manifest: Manifest = {
      version: manifestVersion,
      startUrl: driver.startTarget,
      createdAt,
      viewport: driver.viewport,
      stats: {
        pagesVisited: pageCount,
        urlsMatchedWithoutVisit: 0,
        statesExplored: stateCount,
        durationMs,
      },
      screens,
      errors: manifestErrors,
    };

    const report: QaReport = {
      version: 1,
      platform: driver.platform,
      startTarget: driver.startTarget,
      engineVersion,
      createdAt,
      stats: {
        discoveredStates: donePayload.discovered.length,
        transitions: donePayload.transitions.length,
        stepsExecuted: donePayload.stepsExecuted,
        errors: allErrors.length,
        budgetExhausted: donePayload.budgetExhausted,
        durationMs,
      },
      discovered: [...donePayload.discovered],
      transitions: [...donePayload.transitions],
      errors: allErrors,
      coverage,
    };

    await writeFile(
      join(options.outDir, manifestFileName),
      `${JSON.stringify(manifest, null, 2)}\n`,
    );
    await writeFile(join(options.outDir, qaReportFileName), `${JSON.stringify(report, null, 2)}\n`);

    let codeGraph: CodeGraphBundle | undefined;

    if (options.sourceDir !== undefined) {
      codeGraph = await linkDiscoveryToSource({
        sourceDir: options.sourceDir,
        targets,
        discovered: report.discovered,
        excludePaths: [options.outDir],
        engineBinary: options.engineBinary,
      });

      await writeFile(
        join(options.outDir, codeGraphFileName),
        `${JSON.stringify(codeGraph, null, 2)}\n`,
      );
    }

    return { manifest, report, codeGraph };
  } finally {
    await session.close();
  }
};

export type QaReportRead =
  | { readonly kind: "ok"; readonly report: QaReport }
  | { readonly kind: "missing" | "invalid"; readonly message: string };

/** Reads and validates a Lean-certified `qa-report.json` from an output directory. */
export const readQaReport = async (dir: string): Promise<QaReportRead> => {
  const path = join(dir, qaReportFileName);
  let text: string;

  try {
    text = await readFile(path, "utf8");
  } catch (error) {
    if (error instanceof Error && "code" in error && error.code === "ENOENT")
      return { kind: "missing", message: `No QA report found: ${path} does not exist.` };
    throw error;
  }

  let raw: z.infer<typeof z.json>;

  try {
    raw = z.json().parse(JSON.parse(text));
  } catch (error) {
    const detail = error instanceof Error ? error.message : String(error);

    return { kind: "invalid", message: `${path} is not valid JSON: ${detail}` };
  }

  const parsed = QaReport.safeParse(raw);

  if (!parsed.success)
    return {
      kind: "invalid",
      message: `${path} is not a valid QA report: ${z.prettifyError(parsed.error)}`,
    };

  return { kind: "ok", report: parsed.data };
};

export const describeQaReport = (report: QaReport): string => {
  const status = report.coverage.complete
    ? "COMPLETE (0 missed targets, budget not hit)"
    : report.coverage.budgetExhausted
      ? "INCOMPLETE (budget exhausted)"
      : `INCOMPLETE (${report.coverage.uncoveredTargets.length} uncovered static targets)`;

  return [
    `[${report.engineVersion}] ${report.platform} · ${status}`,
    `${report.stats.discoveredStates} states, ${report.stats.transitions} transitions, ${report.stats.stepsExecuted} steps, ${report.stats.errors} errors.`,
  ].join("\n");
};
