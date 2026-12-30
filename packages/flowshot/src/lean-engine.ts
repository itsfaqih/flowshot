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

/** Computes the verified canonical structure skeleton via the Lean 4 binary. */
export const fingerprintWithLeanEngine = async (
  tree: readonly AriaNode[],
  binary?: string,
): Promise<string> => {
  const bin = resolveLeanEngineBinary(binary);

  const child = spawn(bin, ["fingerprint"], { stdio: ["pipe", "pipe", "pipe"] });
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
    child.stdin.end(`${JSON.stringify(tree)}\n`);
  });

  if (code !== 0)
    throw new Error(
      `flowshot-engine fingerprint exited ${code}: ${stderr.trim() || stdout.trim()}`,
    );

  const parsed = StandaloneFingerprintResponse.parse(parseJsonObject(stdout.trim(), "fingerprint"));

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
  const bin = resolveLeanEngineBinary(binary);
  const child = spawn(bin, ["audit"], { stdio: ["pipe", "pipe", "pipe"] });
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
    child.stdin.end(`${JSON.stringify(input)}\n`);
  });

  if (code !== 0)
    throw new Error(`flowshot-engine audit exited ${code}: ${stderr.trim() || stdout.trim()}`);

  return CoverageReport.parse(parseJsonObject(stdout.trim(), "audit"));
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
