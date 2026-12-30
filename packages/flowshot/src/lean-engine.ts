import { execFile, spawn, type ChildProcessWithoutNullStreams } from "node:child_process";
import { accessSync, constants } from "node:fs";
import { dirname, resolve } from "node:path";
import { createInterface, type Interface } from "node:readline";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";
import { z } from "zod";
import type { AriaNode } from "./fingerprint.ts";

const execFileAsync = promisify(execFile);

export const EngineAction = z.object({
  kind: z.string(),
  role: z.string(),
  name: z.string(),
  target: z.string(),
  value: z.string().optional(),
});

export type EngineAction = z.infer<typeof EngineAction>;

export const EngineTransition = z.object({
  fromState: z.string(),
  action: EngineAction,
  toState: z.string(),
});

export type EngineTransition = z.infer<typeof EngineTransition>;

export const EngineDiscoveredState = z.object({
  id: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(EngineAction),
});

export type EngineDiscoveredState = z.infer<typeof EngineDiscoveredState>;

export const EnginePendingWork = z.object({
  fromState: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(EngineAction),
  action: EngineAction,
});

export type EnginePendingWork = z.infer<typeof EnginePendingWork>;

export const EngineExploreError = z.object({
  fromState: z.string(),
  action: EngineAction,
  message: z.string(),
});

export type EngineExploreError = z.infer<typeof EngineExploreError>;

export const StaticTarget = z.object({
  id: z.string(),
  kind: z.string(),
  pattern: z.string(),
  sourceFile: z.string(),
});

export type StaticTarget = z.infer<typeof StaticTarget>;

export const ChecklistItem = z.object({
  stateId: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(EngineAction),
  outgoingTransitions: z.number().int().nonnegative(),
  matchedTargetIds: z.array(z.string()),
});

export type ChecklistItem = z.infer<typeof ChecklistItem>;

export const CoverageReport = z.object({
  complete: z.boolean(),
  budgetExhausted: z.boolean(),
  discoveredCount: z.number().int().nonnegative(),
  transitionCount: z.number().int().nonnegative(),
  coveredTargets: z.array(StaticTarget),
  uncoveredTargets: z.array(StaticTarget),
  checklist: z.array(ChecklistItem),
});

export type CoverageReport = z.infer<typeof CoverageReport>;

export const LeanCodeModule = z.object({
  id: z.string(),
  path: z.string(),
  language: z.string(),
  symbolIds: z.array(z.string()),
});

export type LeanCodeModule = z.infer<typeof LeanCodeModule>;

export const LeanCodeEdge = z.object({
  fromId: z.string(),
  toId: z.string(),
  kind: z.string(),
});

export type LeanCodeEdge = z.infer<typeof LeanCodeEdge>;

export const LeanCodeSymbol = z.object({
  id: z.string(),
  moduleId: z.string(),
  name: z.string(),
  qualifiedName: z.string(),
  kind: z.string(),
  exported: z.boolean(),
  startLine: z.number().int().nonnegative(),
  endLine: z.number().int().nonnegative(),
});

export type LeanCodeSymbol = z.infer<typeof LeanCodeSymbol>;

export const LeanCodeComponent = z.object({
  id: z.string(),
  moduleId: z.string(),
  name: z.string(),
  framework: z.string(),
  symbolId: z.string().nullable().optional(),
  startLine: z.number().int().nonnegative(),
  endLine: z.number().int().nonnegative(),
});

export type LeanCodeComponent = z.infer<typeof LeanCodeComponent>;

export const LeanCodeGraph = z.object({
  modules: z.array(LeanCodeModule),
  moduleEdges: z.array(LeanCodeEdge),
  symbols: z.array(LeanCodeSymbol),
  callEdges: z.array(LeanCodeEdge),
  components: z.array(LeanCodeComponent),
  componentEdges: z.array(LeanCodeEdge),
});

export type LeanCodeGraph = z.infer<typeof LeanCodeGraph>;

export const ScreenCodeLink = z.object({
  stateId: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(EngineAction),
  matchedTargetIds: z.array(z.string()),
  entryModules: z.array(z.string()),
  reachableModules: z.array(z.string()),
  entryComponents: z.array(z.string()),
  reachableComponents: z.array(z.string()),
  handlerSymbols: z.array(z.string()),
  reachableSymbols: z.array(z.string()),
});

export type ScreenCodeLink = z.infer<typeof ScreenCodeLink>;

export const CodeLinkReport = z.object({
  links: z.array(ScreenCodeLink),
  mappedStateIds: z.array(z.string()),
  unmappedStateIds: z.array(z.string()),
  orphanComponentIds: z.array(z.string()),
  orphanModuleIds: z.array(z.string()),
  digest: z.string(),
});

export type CodeLinkReport = z.infer<typeof CodeLinkReport>;

export const ImpactedState = z.object({
  stateId: z.string(),
  title: z.string(),
  location: z.string(),
  depth: z.number().int().nonnegative(),
  replayPath: z.array(EngineAction),
  reasons: z.array(z.string()),
});

export type ImpactedState = z.infer<typeof ImpactedState>;

export const ImpactReport = z.object({
  changedModules: z.array(z.string()),
  impactedModules: z.array(z.string()),
  impactedStates: z.array(ImpactedState),
  unaffectedStateCount: z.number().int().nonnegative(),
  digest: z.string(),
});

export type ImpactReport = z.infer<typeof ImpactReport>;

export const ZoomProjectionNode = z.object({
  id: z.string(),
  label: z.string(),
  kind: z.string(),
  moduleId: z.string(),
});

export type ZoomProjectionNode = z.infer<typeof ZoomProjectionNode>;

export const ZoomProjection = z.object({
  level: z.number().int().nonnegative(),
  focusId: z.string().nullable(),
  nodes: z.array(ZoomProjectionNode),
  edges: z.array(LeanCodeEdge),
  digest: z.string(),
});

export type ZoomProjection = z.infer<typeof ZoomProjection>;

export type EngineSessionConfig = {
  readonly maxStates?: number | undefined;
  readonly maxDepth?: number | undefined;
  readonly maxSteps?: number | undefined;
  readonly destructiveKeywords?: readonly string[] | undefined;
};

const OkResponse = z.object({ ok: z.literal(true) });

const ErrorResponse = z.object({ ok: z.literal(false), error: z.string() });

const FingerprintResponse = z.object({
  ok: z.literal(true),
  structure: z.string(),
});

const StandaloneFingerprintResponse = z.object({
  structure: z.string(),
});

const ObserveStartResponse = z.object({
  ok: z.literal(true),
  queued: z.number().int().nonnegative(),
});

const RecordResponse = z.object({
  ok: z.literal(true),
  isNew: z.boolean(),
  discoveredCount: z.number().int().nonnegative(),
  queued: z.number().int().nonnegative(),
});

const NextExecuteResponse = z.object({
  kind: z.literal("execute"),
  work: EnginePendingWork,
});

const NextDoneResponse = z.object({
  kind: z.literal("done"),
  budgetExhausted: z.boolean(),
  discovered: z.array(EngineDiscoveredState),
  transitions: z.array(EngineTransition),
  errors: z.array(EngineExploreError),
  stepsExecuted: z.number().int().nonnegative(),
});

const NextResponse = z.discriminatedUnion("kind", [NextExecuteResponse, NextDoneResponse]);

const AuditSessionResponse = z.object({
  kind: z.literal("report"),
  report: CoverageReport,
});

export type EngineNextCommand = z.infer<typeof NextResponse>;

export type EngineRecordResult = {
  readonly isNew: boolean;
  readonly discoveredCount: number;
  readonly queued: number;
};

const isExecutable = (path: string): boolean => {
  try {
    accessSync(path, constants.X_OK);

    return true;
  } catch {
    return false;
  }
};

/** Locates the compiled Lean 4 `flowshot-engine` binary. */
export const resolveLeanEngineBinary = (override?: string): string => {
  if (override !== undefined && override !== "") return resolve(override);
  const fromEnv = process.env["FLOWSHOT_ENGINE_BIN"];

  if (fromEnv !== undefined && fromEnv !== "") return resolve(fromEnv);

  const here = dirname(fileURLToPath(import.meta.url));

  const candidates = [
    resolve(here, "../../../lean/.lake/build/bin/flowshot-engine"),
    resolve(here, "../../lean/.lake/build/bin/flowshot-engine"),
    resolve(process.cwd(), "lean/.lake/build/bin/flowshot-engine"),
  ];

  const found = candidates.find(isExecutable);

  if (found !== undefined) return found;

  throw new Error(
    `Lean 4 flowshot-engine binary not found. Run \`vp run build:lean\` (checked: ${candidates.join(", ")}).`,
  );
};

const parseJsonObject = (raw: string, context: string): z.infer<typeof z.json> => {
  try {
    return z.json().parse(JSON.parse(raw));
  } catch (error) {
    const detail = error instanceof Error ? error.message : String(error);
    throw new Error(`Invalid JSON from Lean 4 flowshot-engine (${context}): ${detail}`);
  }
};

const runLeanJsonCommand = async (
  subcommand: string,
  payload: z.infer<typeof z.json>,
  binary?: string,
): Promise<z.infer<typeof z.json>> => {
  const bin = resolveLeanEngineBinary(binary);
  const child = spawn(bin, [subcommand], { stdio: ["pipe", "pipe", "pipe"] });
  child.stdin.on("error", () => undefined);
  let stdout = "";
  let stderr = "";
  child.stdout.setEncoding("utf8");
  child.stderr.setEncoding("utf8");
  child.stdout.on("data", (chunk: string) => {
    stdout += chunk;
  });
  child.stderr.on("data", (chunk: string) => {
    stderr += chunk;
  });

  const code = await new Promise<number>((done, fail) => {
    child.once("error", fail);
    child.once("close", (exitCode) => done(exitCode ?? 1));
    child.stdin.end(`${JSON.stringify(payload)}\n`);
  });

  if (code !== 0)
    throw new Error(
      `flowshot-engine ${subcommand} exited ${code}: ${stderr.trim() || stdout.trim()}`,
    );

  return parseJsonObject(stdout.trim(), subcommand);
};

/** Computes the verified canonical structure skeleton via the Lean 4 binary. */
export const fingerprintWithLeanEngine = async (
  tree: readonly AriaNode[],
  binary?: string,
): Promise<string> => {
  const raw = await runLeanJsonCommand("fingerprint", z.json().parse(tree), binary);
  const parsed = StandaloneFingerprintResponse.parse(raw);

  return parsed.structure;
};

/** Runs the standalone Lean 4 static-vs-dynamic coverage auditor. */
export const auditWithLeanEngine = async (
  input: {
    readonly targets: readonly StaticTarget[];
    readonly discovered: readonly EngineDiscoveredState[];
    readonly transitions: readonly EngineTransition[];
    readonly budgetExhausted: boolean;
  },
  binary?: string,
): Promise<CoverageReport> => {
  const raw = await runLeanJsonCommand("audit", z.json().parse(input), binary);

  return CoverageReport.parse(raw);
};

/** Links discovered UI states/screens to CodeGraph via the Lean 4 verified linker. */
export const linkCodeWithLeanEngine = async (
  input: {
    readonly targets: readonly StaticTarget[];
    readonly discovered: readonly EngineDiscoveredState[];
    readonly codeGraph: LeanCodeGraph;
  },
  binary?: string,
): Promise<CodeLinkReport> => {
  const raw = await runLeanJsonCommand("link", z.json().parse(input), binary);

  return CodeLinkReport.parse(raw);
};

/** Computes Lean 4 verified change-impact from changed file paths to UI states & replay paths. */
export const computeImpactWithLeanEngine = async (
  input: {
    readonly changedPaths: readonly string[];
    readonly codeGraph: LeanCodeGraph;
    readonly links: readonly ScreenCodeLink[];
  },
  binary?: string,
): Promise<ImpactReport> => {
  const raw = await runLeanJsonCommand("impact", z.json().parse(input), binary);

  return ImpactReport.parse(raw);
};

/** Computes Lean 4 verified semantic zoom projection (`L0` / `L1` / `L2`) over CodeGraph. */
export const zoomCodeWithLeanEngine = async (
  input: {
    readonly level: 0 | 1 | 2;
    readonly focusId?: string | null | undefined;
    readonly codeGraph: LeanCodeGraph;
  },
  binary?: string,
): Promise<ZoomProjection> => {
  const raw = await runLeanJsonCommand(
    "code-zoom",
    z.json().parse({
      level: input.level,
      focusId: input.focusId ?? null,
      codeGraph: input.codeGraph,
    }),
    binary,
  );

  return ZoomProjection.parse(raw);
};

/** Prints the Lean 4 engine version string. */
export const leanEngineVersion = async (binary?: string): Promise<string> => {
  const bin = resolveLeanEngineBinary(binary);
  const { stdout } = await execFileAsync(bin, ["version"], { encoding: "utf8" });

  return stdout.trim();
};

type InitRequest = {
  op: "init";
  maxStates?: number;
  maxDepth?: number;
  maxSteps?: number;
  destructiveKeywords?: string[];
};

const makeInitRequest = (config: EngineSessionConfig): InitRequest => {
  const payload: InitRequest = { op: "init" };

  if (config.maxStates !== undefined) payload.maxStates = config.maxStates;

  if (config.maxDepth !== undefined) payload.maxDepth = config.maxDepth;

  if (config.maxSteps !== undefined) payload.maxSteps = config.maxSteps;

  if (config.destructiveKeywords !== undefined)
    payload.destructiveKeywords = [...config.destructiveKeywords];

  return payload;
};

/** Long-lived stdio session communicating with the verified Lean 4 BFS explorer. */
export class LeanEngineSession {
  private readonly child: ChildProcessWithoutNullStreams;
  private readonly lines: Interface;
  private readonly pending: {
    readonly resolve: (line: string) => void;
    readonly reject: (err: Error) => void;
  }[] = [];
  private readonly buffer: string[] = [];
  private closed = false;
  private exited = false;
  private spawnError: Error | null = null;
  private stderrOutput = "";

  private constructor(child: ChildProcessWithoutNullStreams) {
    this.child = child;
    this.child.stdin.on("error", () => undefined);
    this.child.stdout.setEncoding("utf8");
    this.child.stderr.setEncoding("utf8");
    this.child.stderr.on("data", (chunk: string) => {
      this.stderrOutput += chunk;
    });

    const failAllPending = (err: Error): void => {
      for (const waiter of this.pending.splice(0)) {
        waiter.reject(err);
      }
    };

    this.child.once("error", (err: Error) => {
      this.spawnError = err;
      this.exited = true;
      failAllPending(new Error(`Lean 4 flowshot-engine spawn error: ${err.message}`));
    });

    this.child.once("close", (code, signal) => {
      this.exited = true;
      const detail = this.stderrOutput.trim();
      const why = this.spawnError?.message ?? `exit ${code ?? signal ?? "unknown"}`;

      failAllPending(
        new Error(
          `Lean 4 flowshot-engine exited unexpectedly (${why})${detail === "" ? "" : `: ${detail}`}`,
        ),
      );
    });

    this.lines = createInterface({ input: this.child.stdout, crlfDelay: Infinity });
    this.lines.on("line", (line) => {
      const waiter = this.pending.shift();

      if (waiter !== undefined) {
        waiter.resolve(line);
      } else {
        this.buffer.push(line);
      }
    });
  }

  static async start(
    config: EngineSessionConfig = {},
    binary?: string,
  ): Promise<LeanEngineSession> {
    const bin = resolveLeanEngineBinary(binary);
    const child = spawn(bin, ["session"], { stdio: ["pipe", "pipe", "pipe"] });
    const session = new LeanEngineSession(child);

    try {
      const raw = await session.request(makeInitRequest(config), "init");
      OkResponse.parse(raw);

      return session;
    } catch (error) {
      await session.close();
      throw error;
    }
  }

  private readLine(): Promise<string> {
    const queued = this.buffer.shift();

    if (queued !== undefined) return Promise.resolve(queued);

    if (this.spawnError !== null)
      return Promise.reject(
        new Error(`Lean 4 flowshot-engine spawn error: ${this.spawnError.message}`),
      );

    if (this.closed || this.exited) {
      const detail = this.stderrOutput.trim();

      return Promise.reject(
        new Error(
          `Lean 4 flowshot-engine closed unexpectedly${detail === "" ? "" : `: ${detail}`}`,
        ),
      );
    }

    return new Promise<string>((resolveLine, rejectLine) => {
      this.pending.push({ resolve: resolveLine, reject: rejectLine });
    });
  }

  private async request(
    payload: Readonly<Record<string, z.infer<typeof z.json>>>,
    opName: string,
  ): Promise<z.infer<typeof z.json>> {
    this.child.stdin.write(`${JSON.stringify(payload)}\n`);
    const line = await this.readLine();
    const json = parseJsonObject(line, opName);
    const errCheck = ErrorResponse.safeParse(json);

    if (errCheck.success)
      throw new Error(`Lean 4 engine error (${opName}): ${errCheck.data.error}`);

    return json;
  }

  async fingerprint(tree: readonly AriaNode[]): Promise<string> {
    const json = await this.request(
      { op: "fingerprint", tree: z.json().parse(tree) },
      "fingerprint",
    );

    return FingerprintResponse.parse(json).structure;
  }

  async observeStart(input: {
    readonly stateId: string;
    readonly title: string;
    readonly location: string;
    readonly actions: readonly EngineAction[];
  }): Promise<number> {
    const json = await this.request(
      {
        op: "observe_start",
        stateId: input.stateId,
        title: input.title,
        location: input.location,
        actions: z.json().parse(input.actions),
      },
      "observe_start",
    );

    return ObserveStartResponse.parse(json).queued;
  }

  async next(): Promise<EngineNextCommand> {
    const json = await this.request({ op: "next" }, "next");

    return NextResponse.parse(json);
  }

  async record(input: {
    readonly work: EnginePendingWork;
    readonly toStateId: string;
    readonly title: string;
    readonly location: string;
    readonly actions: readonly EngineAction[];
  }): Promise<EngineRecordResult> {
    const json = await this.request(
      {
        op: "record",
        work: z.json().parse(input.work),
        toStateId: input.toStateId,
        title: input.title,
        location: input.location,
        actions: z.json().parse(input.actions),
      },
      "record",
    );

    const parsed = RecordResponse.parse(json);

    return {
      isNew: parsed.isNew,
      discoveredCount: parsed.discoveredCount,
      queued: parsed.queued,
    };
  }

  async recordError(work: EnginePendingWork, message: string): Promise<void> {
    const json = await this.request(
      { op: "record_error", work: z.json().parse(work), message },
      "record_error",
    );

    OkResponse.parse(json);
  }

  async audit(targets: readonly StaticTarget[]): Promise<CoverageReport> {
    const json = await this.request({ op: "audit", targets: z.json().parse(targets) }, "audit");

    return AuditSessionResponse.parse(json).report;
  }

  async close(): Promise<void> {
    if (this.closed) return;
    this.closed = true;

    try {
      this.child.stdin.write(`${JSON.stringify({ op: "quit" })}\n`);
      this.child.stdin.end();
    } catch {
      // Process may already have exited.
    }

    this.lines.close();

    await new Promise<void>((done) => {
      if (this.exited || this.child.exitCode !== null) {
        done();

        return;
      }

      const timer = setTimeout(() => {
        this.child.kill("SIGKILL");
        done();
      }, 2_000);

      this.child.once("close", () => {
        clearTimeout(timer);
        done();
      });
    });
  }
}
