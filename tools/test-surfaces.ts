import { spawn, spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { createServer, request as httpRequest } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { z } from "zod";

const root = resolve(import.meta.dirname, "..");
const bin = process.env["FLOWSHOT_BIN"] ?? resolve(root, "lean/.lake/build/bin/flowshot");

const QaReport = z.object({
  discovered: z.array(z.object({ id: z.string(), location: z.string() })),
  transitions: z.array(
    z.object({
      fromState: z.string(),
      toState: z.string(),
      action: z.object({ kind: z.string(), role: z.string(), name: z.string() }),
    }),
  ),
  errors: z.array(z.string()),
});

const PathResponse = z.object({
  found: z.boolean(),
  fromState: z.string(),
  toState: z.string(),
  length: z.number(),
});

const TopologyResponse = z.object({
  totalStates: z.number(),
  totalTransitions: z.number(),
  reachableStates: z.array(z.string()),
});

const McpToolsList = z.object({
  result: z.object({
    tools: z.array(z.object({ name: z.string(), description: z.string() })),
  }),
});

const McpToolCall = z.object({
  result: z.object({
    content: z.array(
      z.union([
        z.object({ type: z.literal("text"), text: z.string() }),
        z.object({ type: z.literal("image"), data: z.string(), mimeType: z.string() }),
      ]),
    ),
    isError: z.boolean(),
  }),
});

const McpPromptsList = z.object({
  result: z.object({
    prompts: z.array(z.object({ name: z.string() })),
  }),
});

const runBin = (
  args: readonly string[],
  input?: string,
  extraEnv?: Record<string, string>,
): string => {
  const env = extraEnv === undefined ? process.env : { ...process.env, ...extraEnv };

  const res =
    input === undefined
      ? spawnSync(bin, [...args], { cwd: root, encoding: "utf8", env })
      : spawnSync(bin, [...args], { cwd: root, encoding: "utf8", input, env });

  if (res.error !== undefined) throw res.error;

  if (res.status !== 0) {
    throw new Error(
      `flowshot ${args.join(" ")} failed (exit ${res.status ?? "signal"}):\n${res.stdout}\n${res.stderr}`,
    );
  }

  return res.stdout;
};

const runBinAsync = (
  args: readonly string[],
  input?: string,
  extraEnv?: Record<string, string>,
): Promise<string> =>
  new Promise((done, fail) => {
    const env = extraEnv === undefined ? process.env : { ...process.env, ...extraEnv };
    const child = spawn(bin, [...args], { cwd: root, env, stdio: ["pipe", "pipe", "pipe"] });
    let stdout = "";
    let stderr = "";
    child.stdout.on("data", (c: Buffer) => {
      stdout += c.toString();
    });
    child.stderr.on("data", (c: Buffer) => {
      stderr += c.toString();
    });
    child.on("error", fail);
    child.on("close", (code) => {
      if (code !== 0) {
        fail(
          new Error(
            `flowshot ${args.join(" ")} failed (exit ${code ?? "signal"}):\n${stdout}\n${stderr}`,
          ),
        );
      } else {
        done(stdout);
      }
    });

    if (input !== undefined) child.stdin.write(input);
    child.stdin.end();
  });

const readQa = (dir: string) =>
  QaReport.parse(JSON.parse(readFileSync(join(dir, "qa-report.json"), "utf8")));

const assert = (cond: boolean, msg: string): void => {
  if (!cond) throw new Error(`Surface verification failed: ${msg}`);
};

const tmp = mkdtempSync(join(tmpdir(), "flowshot-surfaces-"));

try {
  // 0. Dependency doctor (`flowshot doctor --json` valid JSON + human output exits 0)
  const doctorJson = z
    .object({
      browser: z.object({ status: z.string() }),
      ffmpeg: z.object({ status: z.string() }),
    })
    .parse(JSON.parse(runBin(["doctor", "--json"])));

  assert(
    doctorJson.browser.status === "ok",
    `flowshot doctor --json browser not ok: ${JSON.stringify(doctorJson.browser)}`,
  );
  // Human output must also exit 0 (runBin throws on non-zero exit)
  runBin(["doctor"]);

  // 1. CLI Path-Finding
  const cliOut = join(tmp, "cli-out");
  runBin([
    "explore",
    bin,
    "--platform",
    "cli",
    "-o",
    cliOut,
    "--max-depth",
    "1",
    "--max-steps",
    "12",
  ]);
  const qaCli = readQa(cliOut);
  assert(qaCli.discovered.length >= 2 && qaCli.errors.length === 0, "CLI exploration");
  const goalId = qaCli.discovered[1]?.id ?? "";

  const cliPath = PathResponse.parse(
    JSON.parse(runBin(["path", cliOut, "--to", goalId, "--json"])),
  );

  assert(cliPath.found && cliPath.length >= 1, "CLI shortest path");
  const cliTopo = TopologyResponse.parse(JSON.parse(runBin(["topology", cliOut, "--json"])));
  assert(cliTopo.totalStates === qaCli.discovered.length, "CLI topology count");

  // 2. TUI Path-Finding (dogfooding `flowshot tui` inside a POSIX PTY)
  //    Verify All Paths [a], Shortest Path [g], and Topo [t] resolve to 3 distinct states!
  const tuiOut = join(tmp, "tui-out");
  runBin([
    "explore",
    `${bin} tui ${cliOut}`,
    "--platform",
    "tui",
    "-o",
    tuiOut,
    "--max-depth",
    "1",
    "--max-steps",
    "12",
  ]);
  const qaTui = readQa(tuiOut);
  assert(qaTui.discovered.length >= 4 && qaTui.errors.length === 0, "TUI exploration");
  const tuiAllPaths = qaTui.transitions.find((t) => t.action.name.includes("[a]"))?.toState;
  const tuiShortPath = qaTui.transitions.find((t) => t.action.name.includes("[g]"))?.toState;
  const tuiTopo = qaTui.transitions.find((t) => t.action.name.includes("[t]"))?.toState;
  assert(
    tuiAllPaths !== undefined &&
      tuiShortPath !== undefined &&
      tuiTopo !== undefined &&
      new Set([tuiAllPaths, tuiShortPath, tuiTopo]).size === 3,
    "TUI views [a]/[g]/[t] collapsed onto the same StateId",
  );

  // 3 & 4. HTTP + RFC 6455 WebSocket Path-Finding against live Lean `flowshot view` server
  const srv = spawn(bin, ["view", cliOut, "--port", "0"], {
    cwd: root,
    stdio: ["ignore", "pipe", "pipe"],
  });

  try {
    const { baseUrl, wsUrl } = await new Promise<{ baseUrl: string; wsUrl: string }>(
      (done, fail) => {
        const timer = setTimeout(() => fail(new Error("flowshot view timed out")), 15_000);
        let buf = "";

        srv.stdout.on("data", (chunk: Buffer) => {
          buf += chunk.toString();
          const m1 = /Viewer: (\S+)/.exec(buf);
          const m2 = /WebSocket: (\S+)/.exec(buf);

          if (m1?.[1] !== undefined && m2?.[1] !== undefined) {
            clearTimeout(timer);
            done({ baseUrl: m1[1], wsUrl: m2[1] });
          }
        });

        srv.once("exit", (code) =>
          fail(new Error(`flowshot view exited early (${code ?? "signal"})`)),
        );
      },
    );

    const httpPathResp = await fetch(`${baseUrl}/api/path?to=${encodeURIComponent(goalId)}`);
    const httpPath = PathResponse.parse(await httpPathResp.json());
    assert(httpPath.found && httpPath.length >= 1, "HTTP /api/path");

    const httpTopoResp = await fetch(`${baseUrl}/api/topology`);
    const httpTopo = TopologyResponse.parse(await httpTopoResp.json());
    assert(httpTopo.totalStates >= 2, "HTTP /api/topology");

    // Security regression: leading-slash & dotdot traversal MUST be blocked
    for (const badPath of [
      "/shots//etc/passwd",
      "/screens//etc/passwd",
      "/screens/",
      "/media//etc/passwd",
      "/media/..%2Fqa-report.json",
      "//etc/passwd",
    ]) {
      const badResp = await fetch(`${baseUrl}${badPath}`);
      const badText = await badResp.text();
      assert(
        badResp.status === 400 || badResp.status === 404,
        `Expected 400/404 for ${badPath}, got ${badResp.status}`,
      );
      assert(!badText.includes("root:"), `Leaked /etc/passwd on ${badPath}`);
    }

    const httpOut = join(tmp, "http-out");
    runBin([
      "explore",
      `${baseUrl}/api/states`,
      "--platform",
      "http",
      "--source",
      ".",
      "-o",
      httpOut,
      "--max-depth",
      "1",
      "--max-steps",
      "8",
    ]);
    const qaHttp = readQa(httpOut);
    assert(qaHttp.discovered.length >= 2, "HTTP surface exploration");

    const wsOut = join(tmp, "ws-out");
    runBin([
      "explore",
      wsUrl,
      "--platform",
      "ws",
      "-o",
      wsOut,
      "--max-depth",
      "2",
      "--max-steps",
      "28",
    ]);
    const qaWs = readQa(wsOut);
    assert(
      qaWs.discovered.length >= 10 && qaWs.errors.length === 0,
      `WebSocket surface exploration (got ${qaWs.discovered.length} states, ${qaWs.errors.length} errors)`,
    );
    assert(
      qaWs.transitions.some((t) => t.action.name.startsWith("path(")),
      "WebSocket driver failed to dynamically synthesize parameterized path(id) probe from states frame",
    );

    // 5b. MCP Surface Discovery (verify catalog + code tool + prompts discovered with 0 errors)
    const mcpExploreOut = join(tmp, "mcp-explore-out");
    runBin([
      "explore",
      `${bin} mcp`,
      "--platform",
      "mcp",
      "-o",
      mcpExploreOut,
      "--max-depth",
      "1",
      "--max-steps",
      "30",
    ]);
    const qaMcp = readQa(mcpExploreOut);
    assert(
      qaMcp.errors.length === 0,
      `MCP surface exploration had errors: ${JSON.stringify(qaMcp.errors)}`,
    );
    assert(
      qaMcp.discovered.length >= 6,
      `MCP surface exploration expected >= 6 states (catalog + code tool + 4 prompts), got ${qaMcp.discovered.length}`,
    );
    assert(
      qaMcp.discovered.some((s) => s.location === "mcp:/tool/code"),
      "MCP driver failed to discover Code Mode tool mcp:/tool/code",
    );
    assert(
      qaMcp.discovered.some((s) => s.location.startsWith("mcp:/prompt/")),
      "MCP driver failed to discover prompts via prompts/list + prompts/get",
    );

    // Streamable HTTP MCP endpoint (`POST /mcp`) + CSRF/Origin/read-only/path-pinning security guards
    const httpToolsResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ jsonrpc: "2.0", id: 10, method: "tools/list", params: {} }),
    });

    assert(
      httpToolsResp.status === 200,
      `Expected 200 on POST /mcp tools/list, got ${httpToolsResp.status}`,
    );
    const httpToolsList = McpToolsList.parse(await httpToolsResp.json());
    assert(
      httpToolsList.result.tools.length === 1 && httpToolsList.result.tools[0]?.name === "code",
      `Expected exactly 1 HTTP /mcp tool named "code", got ${JSON.stringify(httpToolsList.result.tools.map((t) => t.name))}`,
    );
    const httpDesc = httpToolsList.result.tools[0]?.description ?? "";
    assert(
      httpDesc.includes("find_path") && httpDesc.includes("discover_code_flows"),
      "HTTP /mcp code tool description missing expected read-only operations",
    );
    assert(
      !httpDesc.includes("explore_app") &&
        !httpDesc.includes("record_flow") &&
        !httpDesc.includes("open_workspace"),
      "HTTP /mcp code tool description leaked local-only operations",
    );

    const httpMcpResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "tools/call",
        params: {
          name: "code",
          arguments: {
            code: `async () => await codemode.find_path({ to: ${JSON.stringify(goalId)} })`,
          },
        },
      }),
    });

    assert(httpMcpResp.status === 200, `Expected 200 on POST /mcp, got ${httpMcpResp.status}`);
    const httpMcpCall = McpToolCall.parse(await httpMcpResp.json());
    assert(!httpMcpCall.result.isError, "HTTP POST /mcp Code Mode find_path isError");
    const httpPathText = httpMcpCall.result.content.find((c) => c.type === "text")?.text ?? "{}";
    const httpMcpPath = PathResponse.parse(JSON.parse(httpPathText));
    assert(
      httpMcpPath.found && httpMcpPath.length >= 1,
      "HTTP POST /mcp Code Mode find_path did not return a valid path",
    );

    // Block arbitrary workspace path overrides inside Code Mode on HTTP /mcp
    const overridePathResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 11,
        method: "tools/call",
        params: {
          name: "code",
          arguments: {
            code: "async () => await codemode.list_screens({ outputDir: '/tmp' })",
          },
        },
      }),
    });

    const overridePathCall = McpToolCall.parse(await overridePathResp.json());

    const overridePathText =
      overridePathCall.result.content.find((c) => c.type === "text")?.text ?? "";

    assert(
      overridePathCall.result.isError &&
        overridePathText.includes("path override") &&
        overridePathText.includes("disabled on HTTP"),
      `Expected path override error over HTTP /mcp Code Mode, got: ${JSON.stringify(overridePathCall.result)}`,
    );

    // Block forbidden local-only ops inside Code Mode on HTTP /mcp
    const blockedCodeExploreResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 12,
        method: "tools/call",
        params: {
          name: "code",
          arguments: {
            code: `async () => await codemode.explore_app({ target: ${JSON.stringify(bin)}, platform: "cli" })`,
          },
        },
      }),
    });

    const blockedCodeExploreCall = McpToolCall.parse(await blockedCodeExploreResp.json());

    const blockedCodeExploreText =
      blockedCodeExploreCall.result.content.find((c) => c.type === "text")?.text ?? "";

    assert(
      blockedCodeExploreCall.result.isError && blockedCodeExploreText.includes("disabled on HTTP"),
      `Expected explore_app disabled on HTTP error, got: ${JSON.stringify(blockedCodeExploreCall.result)}`,
    );

    const blockedCodeRecResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 13,
        method: "tools/call",
        params: {
          name: "code",
          arguments: {
            code: `async () => await codemode.record_flow({ target: ${JSON.stringify(baseUrl)} })`,
          },
        },
      }),
    });

    const blockedCodeRecCall = McpToolCall.parse(await blockedCodeRecResp.json());

    const blockedCodeRecText =
      blockedCodeRecCall.result.content.find((c) => c.type === "text")?.text ?? "";

    assert(
      blockedCodeRecCall.result.isError && blockedCodeRecText.includes("disabled on HTTP"),
      `Expected record_flow disabled on HTTP error, got: ${JSON.stringify(blockedCodeRecCall.result)}`,
    );

    // Block cross-origin WebSocket hijacking (CSWSH) on `/ws`
    const wsStatus = await new Promise<number>((done, fail) => {
      const req = httpRequest(`${baseUrl}/ws`, {
        headers: {
          upgrade: "websocket",
          connection: "Upgrade",
          "sec-websocket-key": "dGhlIHNhbXBsZSBub25jZQ==",
          "sec-websocket-version": "13",
          origin: "https://evil.example",
        },
      });

      req.on("response", (res) => {
        res.resume();
        done(res.statusCode ?? 0);
      });

      req.on("upgrade", (_res, sock) => {
        sock.destroy();
        done(101);
      });

      req.on("error", fail);
      req.end();
    });

    assert(wsStatus === 403, `Expected 403 on cross-origin /ws, got ${wsStatus}`);

    // Block zero-preflight text/plain CSRF on POST /mcp
    const badCtypeResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "text/plain" },
      body: JSON.stringify({ jsonrpc: "2.0", id: 2, method: "ping" }),
    });

    assert(
      badCtypeResp.status === 415,
      `Expected 415 on text/plain /mcp, got ${badCtypeResp.status}`,
    );

    // Block cross-origin browser requests on POST /mcp
    const badOriginResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json", origin: "https://evil.example" },
      body: JSON.stringify({ jsonrpc: "2.0", id: 3, method: "ping" }),
    });

    assert(
      badOriginResp.status === 403,
      `Expected 403 on cross-origin /mcp, got ${badOriginResp.status}`,
    );

    // Block command-spawning explore_app over HTTP /mcp (read-only over HTTP)
    const blockedExecResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 4,
        method: "tools/call",
        params: { name: "explore_app", arguments: { target: bin, platform: "cli" } },
      }),
    });

    const blockedExecJson = z
      .object({ error: z.object({ code: z.number() }) })
      .parse(await blockedExecResp.json());

    assert(blockedExecJson.error.code === -32601, "Expected -32601 for explore_app over HTTP /mcp");

    // Passive trace endpoint served by `flowshot view`
    const traceResp = await fetch(`${baseUrl}/api/trace`);
    assert(traceResp.status === 200, `Expected 200 on /api/trace, got ${traceResp.status}`);

    const traceJson = z
      .object({ stepCount: z.number(), platform: z.string() })
      .parse(await traceResp.json());

    assert(traceJson.platform === "cli", "Passive trace platform mismatch");

    // Block record_flow over read-only HTTP /mcp
    const blockedRecResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 5,
        method: "tools/call",
        params: { name: "record_flow", arguments: { target: baseUrl } },
      }),
    });

    const blockedRecJson = z
      .object({ error: z.object({ code: z.number() }) })
      .parse(await blockedRecResp.json());

    assert(blockedRecJson.error.code === -32601, "Expected -32601 for record_flow over HTTP /mcp");
  } finally {
    srv.kill("SIGTERM");
  }

  // 5. MCP Path-Finding + stdio Code Mode MCP server (1 code tool, 27 ops, prompts, inline PNG image block, sandbox limits, stdio purity)
  const mcpOut = join(tmp, "mcp-out");
  runBin([
    "explore",
    `${bin} mcp`,
    "--platform",
    "mcp",
    "-o",
    mcpOut,
    "--max-depth",
    "1",
    "--max-steps",
    "6",
  ]);
  const qaMcp = readQa(mcpOut);
  assert(qaMcp.discovered.length >= 2, "MCP surface exploration");

  const mcpExploreOut = join(tmp, "mcp-explore-via-stdio");

  const codeCall = (id: number, code: string): string =>
    JSON.stringify({
      jsonrpc: "2.0",
      id,
      method: "tools/call",
      params: { name: "code", arguments: { code } },
    });

  const codeModeOps = [
    "open_workspace",
    "explore_app",
    "crawl_site",
    "find_path",
    "find_all_paths",
    "find_constrained_path",
    "analyze_topology",
    "list_screens",
    "get_screen",
    "get_qa_checklist",
    "audit_coverage",
    "get_inventory",
    "analyze_code",
    "discover_code_flows",
    "link_code",
    "get_screen_code",
    "get_code_impact",
    "record_flow",
    "record_start",
    "record_mark",
    "record_stop",
    "inspect_trace",
    "extract_frames",
    "compare_motion",
    "assert_trace",
    "explore_personas",
    "diff_personas",
  ] as const;

  const mcpInput =
    [
      JSON.stringify({ jsonrpc: "2.0", id: 1, method: "initialize", params: {} }),
      JSON.stringify({ jsonrpc: "2.0", method: "notifications/initialized", params: {} }),
      JSON.stringify({ jsonrpc: "2.0", id: 2, method: "tools/list", params: {} }),
      codeCall(
        3,
        `async () => {
          await codemode.open_workspace({ outputDir: ${JSON.stringify(cliOut)}, sourceDir: "." });
          const path = await codemode.find_path({ to: ${JSON.stringify(goalId)} });
          const traceOps = await codemode.search("trace");
          const findPathDoc = await codemode.describe("find_path");
          return { path, traceOps, findPathDoc };
        }`,
      ),
      codeCall(4, `async () => await codemode.get_screen({ stateId: ${JSON.stringify(goalId)} })`),
      codeCall(
        5,
        `async () => {
          const screen = await codemode.get_screen({ stateId: ${JSON.stringify(goalId)} });
          const emitted = codemode.emitImage(screen.image);
          return { emitted };
        }`,
      ),
      codeCall(
        6,
        `async () => await codemode.explore_app({
          target: ${JSON.stringify(bin)},
          platform: "cli",
          outputDir: ${JSON.stringify(mcpExploreOut)},
          maxDepth: 1,
          maxSteps: 4,
        })`,
      ),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 7,
        method: "tools/call",
        params: { name: "find_path", arguments: { to: goalId } },
      }),
      codeCall(8, 'fetch("http://127.0.0.1")'),
      codeCall(9, "while (true) {}"),
      codeCall(10, '"x".repeat(30000)'),
      JSON.stringify({ jsonrpc: "2.0", id: 11, method: "prompts/list", params: {} }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 12,
        method: "prompts/get",
        params: {
          name: "qa_audit_app",
          arguments: { target: bin, sourceDir: ".", platform: "cli" },
        },
      }),
    ].join("\n") + "\n";

  const mcpLines = runBin(["mcp"], mcpInput).trim().split("\n");
  assert(
    mcpLines.length === 12,
    `Expected 12 pure JSON-RPC lines (excluding notification), got ${mcpLines.length}`,
  );
  const toolsList = McpToolsList.parse(JSON.parse(mcpLines[1] ?? "{}"));
  assert(
    toolsList.result.tools.length === 1 && toolsList.result.tools[0]?.name === "code",
    `Expected exactly 1 stdio MCP tool named "code", got ${JSON.stringify(toolsList.result.tools.map((t) => t.name))}`,
  );
  const codeToolDesc = toolsList.result.tools[0]?.description ?? "";
  assert(
    codeToolDesc.includes("declare const codemode:"),
    "Code Mode tool description missing `declare const codemode:`",
  );
  assert(
    codeToolDesc.length < 8000,
    `Expected compact Code Mode tool description (< 8000 chars), got ${codeToolDesc.length}`,
  );

  for (const required of codeModeOps) {
    assert(codeToolDesc.includes(required), `Code Mode declaration missing op ${required}`);
  }

  // Multi-step Cloudflare-style composition using active session workspace + search + describe
  const composedCall = McpToolCall.parse(JSON.parse(mcpLines[2] ?? "{}"));
  assert(!composedCall.result.isError, "MCP Code Mode multi-step composition isError");
  const composedText = composedCall.result.content.find((c) => c.type === "text")?.text ?? "{}";

  const composedJson = z
    .object({
      path: PathResponse,
      traceOps: z.array(z.object({ name: z.string() })),
      findPathDoc: z.object({ name: z.string(), params: z.array(z.unknown()) }),
    })
    .parse(JSON.parse(composedText));

  assert(
    composedJson.path.found && composedJson.path.length >= 1,
    "MCP Code Mode composed find_path result",
  );
  assert(
    composedJson.traceOps.some((o) => o.name === "inspect_trace"),
    "MCP Code Mode search('trace') missing inspect_trace",
  );
  assert(
    composedJson.findPathDoc.name === "find_path" && composedJson.findPathDoc.params.length >= 2,
    "MCP Code Mode describe('find_path') mismatch",
  );

  // Inline PNG auto-materialization (opaque handle in text, no base64, PNG image content block)
  const screenCall = McpToolCall.parse(JSON.parse(mcpLines[3] ?? "{}"));
  assert(!screenCall.result.isError, "MCP Code Mode get_screen isError");
  const screenText = screenCall.result.content.find((c) => c.type === "text")?.text ?? "{}";
  assert(!screenText.includes("iVBORw0"), "MCP Code Mode get_screen leaked base64 PNG into text");

  const screenMeta = z
    .object({ image: z.object({ handle: z.string(), mimeType: z.literal("image/png") }) })
    .parse(JSON.parse(screenText));

  assert(screenMeta.image.handle.length > 0, "MCP Code Mode get_screen missing image handle");
  const imgBlock = screenCall.result.content.find((c) => c.type === "image");
  assert(
    imgBlock !== undefined &&
      imgBlock.mimeType === "image/png" &&
      imgBlock.data.startsWith("iVBORw0"),
    "MCP Code Mode get_screen inline PNG base64 image block",
  );

  // Explicit codemode.emitImage(ref) returns compact metadata while attaching PNG image block
  const emitCall = McpToolCall.parse(JSON.parse(mcpLines[4] ?? "{}"));
  assert(!emitCall.result.isError, "MCP Code Mode emitImage isError");
  const emitText = emitCall.result.content.find((c) => c.type === "text")?.text ?? "{}";
  assert(!emitText.includes("iVBORw0"), "MCP Code Mode emitImage leaked base64 PNG into text");

  const emitMeta = z
    .object({ emitted: z.object({ emitted: z.string() }) })
    .parse(JSON.parse(emitText));

  assert(emitMeta.emitted.emitted.length > 0, "MCP Code Mode emitImage returned empty handle");
  assert(
    emitCall.result.content.some(
      (c) => c.type === "image" && c.mimeType === "image/png" && c.data.startsWith("iVBORw0"),
    ),
    "MCP Code Mode emitImage did not attach inline PNG image block",
  );

  // explore_app via Code Mode maintains stdout purity
  const exploreCall = McpToolCall.parse(JSON.parse(mcpLines[5] ?? "{}"));
  assert(!exploreCall.result.isError, "MCP Code Mode explore_app stdio purity");

  // Direct legacy tool call over stdio returns isError with Code Mode hint
  const legacyCall = McpToolCall.parse(JSON.parse(mcpLines[6] ?? "{}"));
  const legacyText = legacyCall.result.content.find((c) => c.type === "text")?.text ?? "";
  assert(
    legacyCall.result.isError &&
      legacyText.includes("Code Mode") &&
      legacyText.includes("codemode.find_path"),
    `Expected legacy stdio tool call error with Code Mode hint, got: ${JSON.stringify(legacyCall.result)}`,
  );

  // Sandbox security & resource limits
  const fetchSandboxCall = McpToolCall.parse(JSON.parse(mcpLines[7] ?? "{}"));
  assert(fetchSandboxCall.result.isError, "Sandbox fetch() should fail with isError");

  const loopSandboxCall = McpToolCall.parse(JSON.parse(mcpLines[8] ?? "{}"));
  const loopSandboxText = loopSandboxCall.result.content.find((c) => c.type === "text")?.text ?? "";
  assert(
    loopSandboxCall.result.isError && loopSandboxText.toLowerCase().includes("fuel"),
    `Sandbox infinite loop should terminate via fuel limit, got: ${JSON.stringify(loopSandboxCall.result)}`,
  );

  const truncCall = McpToolCall.parse(JSON.parse(mcpLines[9] ?? "{}"));
  assert(!truncCall.result.isError, "Sandbox truncation test should succeed");
  const truncText = truncCall.result.content.find((c) => c.type === "text")?.text ?? "";
  const truncSuffix = "\n--- TRUNCATED ---";
  assert(
    truncText.endsWith(truncSuffix) && truncText.length <= 24000 + truncSuffix.length,
    `Expected truncated output <= ${24000 + truncSuffix.length} chars ending with marker, got length=${truncText.length}`,
  );

  const promptsList = McpPromptsList.parse(JSON.parse(mcpLines[10] ?? "{}"));
  assert(promptsList.result.prompts.length >= 4, "MCP prompts/list");

  const promptGet = z
    .object({
      result: z.object({
        messages: z
          .array(
            z.object({
              role: z.string(),
              content: z.object({ type: z.literal("text"), text: z.string() }),
            }),
          )
          .min(1),
      }),
    })
    .parse(JSON.parse(mcpLines[11] ?? "{}"));

  const promptText = promptGet.result.messages[0]?.content.text ?? "";
  assert(
    promptGet.result.messages[0]?.role === "user" &&
      promptText.includes("codemode") &&
      promptText.includes("`code`"),
    "MCP prompts/get qa_audit_app should reference Code Mode `code` tool and `codemode`",
  );

  // Symlink containment test in `get_screen`: symlink escaping outDir/screens must NOT be read
  const symlinkStateId = qaCli.discovered[0]?.id ?? "";
  const escapedPng = join(cliOut, "screens", `${symlinkStateId}.png`);
  rmSync(escapedPng, { force: true });
  symlinkSync("/etc/hosts", escapedPng);

  const symReq =
    codeCall(
      8,
      `async () => await codemode.get_screen({ outputDir: ${JSON.stringify(cliOut)}, stateId: ${JSON.stringify(symlinkStateId)} })`,
    ) + "\n";

  const symResp = McpToolCall.parse(JSON.parse(runBin(["mcp"], symReq).trim()));
  assert(
    symResp.result.content.every((c) => c.type !== "image"),
    "get_screen leaked symlink escaping outDir/screens",
  );

  // 6. Live Causal Flight Recorder (video + slowMo + filmstrip + network/HAR + console + motion + bug bundle + diff + regression)
  //    AND Multi-Persona Auth Graph & RBAC Leak Audit against a real local fixture HTTP server
  const secretTok = "flowshot-super-secret-bearer-999";

  const fixtureSrv = createServer((req, res) => {
    const u = req.url ?? "/";

    if (u === "/api/fail") {
      res.writeHead(500, { "content-type": "application/json" });
      res.end(JSON.stringify({ error: "boom" }));

      return;
    }

    if (u === "/api/ok") {
      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ ok: true }));

      return;
    }

    if (u === "/api/rbac") {
      const auth = req.headers.authorization ?? "";
      const isAdmin = auth === `Bearer ${secretTok}`;

      const links = isAdmin
        ? ["/api/rbac/public", "/api/rbac/admin", "/api/rbac/leak"]
        : ["/api/rbac/public", "/api/rbac/leak"];

      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ role: isAdmin ? "admin" : "anon", links }));

      return;
    }

    if (u === "/api/rbac/public" || u === "/api/rbac/leak") {
      res.writeHead(200, { "content-type": "application/json" });
      res.end(JSON.stringify({ page: u }));

      return;
    }

    if (u === "/api/rbac/admin") {
      const auth = req.headers.authorization ?? "";

      if (auth === `Bearer ${secretTok}`) {
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify({ secretPanel: true }));
      } else {
        res.writeHead(403, { "content-type": "application/json" });
        res.end(JSON.stringify({ error: "forbidden" }));
      }

      return;
    }

    res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
    res.end(`<!doctype html><html><head><title>Motion Fixture</title><style>
      #box { position: relative; left: 0px; width: 120px; height: 60px; background: #3b82f6; transition: left 180ms linear; }
      #box.moved { left: 160px; }
    </style></head><body>
      <h1>Motion Fixture</h1>
      <div id="box">Box</div>
      <button id="btn-bug" type="button">Trigger Bug</button>
      <button id="btn-clean" type="button">Clean Action</button>
      <script>
        document.getElementById('btn-bug').addEventListener('click', async () => {
          document.getElementById('box').classList.add('moved');
          console.error('BOOM_TEST_ERROR');
          await fetch('/api/fail', { headers: { Authorization: 'Bearer ${secretTok}' } });
        });
        document.getElementById('btn-clean').addEventListener('click', async () => {
          await fetch('/api/ok');
        });
      </script>
    </body></html>`);
  });

  await new Promise<void>((done) => fixtureSrv.listen(0, "127.0.0.1", () => done()));
  const { port } = z.object({ port: z.number() }).parse(fixtureSrv.address());
  const fixUrl = `http://127.0.0.1:${port}`;

  try {
    const cleanTraceDir = join(tmp, "trace-clean");
    const bugTraceDir = join(tmp, "trace-bug");
    const diffDir = join(tmp, "trace-diff");
    const personaDir = join(tmp, "personas-out");

    const recMcpScript =
      [
        codeCall(
          10,
          `async () => await codemode.record_flow(${JSON.stringify({
            target: fixUrl,
            outputDir: cleanTraceDir,
            fps: 15,
            filmstrip: true,
            steps: [
              {
                kind: "click",
                role: "button",
                name: "Clean Action",
                target: "button:Clean Action",
              },
            ],
            settleMs: 250,
          })})`,
        ),
        codeCall(
          11,
          `async () => await codemode.record_flow(${JSON.stringify({
            target: fixUrl,
            outputDir: bugTraceDir,
            fps: 15,
            slowMo: "0.5",
            filmstrip: true,
            har: true,
            motionTelemetry: true,
            baselineTraceDir: cleanTraceDir,
            steps: [
              {
                kind: "click",
                role: "button",
                name: "Trigger Bug",
                target: "button:Trigger Bug",
              },
            ],
            settleMs: 300,
          })})`,
        ),
        codeCall(
          12,
          `async () => await codemode.inspect_trace(${JSON.stringify({
            traceDir: bugTraceDir,
            section: "bugs",
          })})`,
        ),
        codeCall(
          13,
          `async () => await codemode.extract_frames(${JSON.stringify({
            traceDir: bugTraceDir,
            atMs: 100,
          })})`,
        ),
        codeCall(
          14,
          `async () => await codemode.compare_motion(${JSON.stringify({
            beforeTraceDir: cleanTraceDir,
            afterTraceDir: bugTraceDir,
            outputDir: diffDir,
            stepIndex: 0,
          })})`,
        ),
        codeCall(
          15,
          `async () => await codemode.assert_trace(${JSON.stringify({
            baselineTraceDir: cleanTraceDir,
            currentTraceDir: bugTraceDir,
          })})`,
        ),
        codeCall(
          16,
          `async () => await codemode.explore_personas(${JSON.stringify({
            target: `${fixUrl}/api/rbac`,
            outputDir: personaDir,
            platform: "http",
            personas: [
              {
                id: "anon",
                role: "anonymous",
                authKind: "anonymous",
                allowedPatterns: ["GET /api/rbac/public"],
                forbiddenPatterns: ["GET /api/rbac/leak", "GET /api/rbac/admin"],
              },
              {
                id: "admin",
                role: "admin",
                authKind: "headers",
                headers: [{ name: "Authorization", value: "Bearer $FLOWSHOT_TEST_TOKEN" }],
                allowedPatterns: ["GET /api/rbac/admin"],
              },
            ],
          })})`,
        ),
      ].join("\n") + "\n";

    const recOut = (await runBinAsync(["mcp"], recMcpScript, { FLOWSHOT_TEST_TOKEN: secretTok }))
      .trim()
      .split("\n");

    assert(
      recOut.length === 7,
      `Expected 7 MCP responses for trace+persona suite, got ${recOut.length}`,
    );

    const bugRecResp = McpToolCall.parse(JSON.parse(recOut[1] ?? "{}"));
    assert(!bugRecResp.result.isError, `record_flow failed: ${JSON.stringify(bugRecResp.result)}`);
    assert(existsSync(join(bugTraceDir, "media/recording.mp4")), "recording.mp4 missing");
    assert(existsSync(join(bugTraceDir, "media/slowmo.mp4")), "slowmo.mp4 missing");
    assert(existsSync(join(bugTraceDir, "media/filmstrip.png")), "filmstrip.png missing");
    assert(existsSync(join(bugTraceDir, "network.har")), "network.har missing");
    assert(
      bugRecResp.result.content.some((c) => c.type === "image" && c.data.startsWith("iVBORw0")),
      "record_flow did not return inline filmstrip PNG",
    );

    const traceRaw = readFileSync(join(bugTraceDir, "trace.json"), "utf8");
    const harRaw = readFileSync(join(bugTraceDir, "network.har"), "utf8");
    assert(traceRaw.includes("BOOM_TEST_ERROR"), "console.error missing from trace.json");
    assert(traceRaw.includes("/api/fail"), "HTTP 500 request missing from trace.json");
    assert(!traceRaw.includes(secretTok), "Secret Authorization token leaked into trace.json!");
    assert(!harRaw.includes(secretTok), "Secret Authorization token leaked into network.har!");

    const bugsCall = McpToolCall.parse(JSON.parse(recOut[2] ?? "{}"));
    const bugsText = bugsCall.result.content.find((c) => c.type === "text")?.text ?? "{}";
    const bugsJson = z.object({ count: z.number() }).parse(JSON.parse(bugsText));
    assert(bugsJson.count >= 1, "Expected >=1 causal bug bundle from failing flow");

    const frameCall = McpToolCall.parse(JSON.parse(recOut[3] ?? "{}"));
    assert(
      frameCall.result.content.some((c) => c.type === "image" && c.data.startsWith("iVBORw0")),
      "extract_frames did not return inline PNG",
    );

    const diffCall = McpToolCall.parse(JSON.parse(recOut[4] ?? "{}"));
    assert(!diffCall.result.isError, "compare_motion returned isError");
    assert(existsSync(join(diffDir, "before-after-diff.mp4")), "before-after-diff.mp4 missing");

    const assertCall = McpToolCall.parse(JSON.parse(recOut[5] ?? "{}"));
    const assertText = assertCall.result.content.find((c) => c.type === "text")?.text ?? "{}";
    const assertJson = z.object({ passed: z.boolean() }).parse(JSON.parse(assertText));
    assert(!assertJson.passed, "assert_trace should FAIL when new console.error + HTTP 500 appear");

    const personaCall = McpToolCall.parse(JSON.parse(recOut[6] ?? "{}"));
    assert(!personaCall.result.isError, "explore_personas failed");
    const personaText = personaCall.result.content.find((c) => c.type === "text")?.text ?? "{}";

    const personaJson = z
      .object({
        passed: z.boolean(),
        findings: z.array(z.object({ kind: z.string(), personaId: z.string() })),
      })
      .parse(JSON.parse(personaText));

    assert(
      !personaJson.passed &&
        personaJson.findings.some((f) => f.kind === "forbidden_leak" && f.personaId === "anon"),
      "explore_personas failed to flag anon forbidden_leak on /rbac/leak",
    );

    const personaFilesRaw =
      readFileSync(join(personaDir, "personas.json"), "utf8") +
      readFileSync(join(personaDir, "persona-matrix.json"), "utf8");

    assert(!personaFilesRaw.includes(secretTok), "Secret persona token leaked to disk!");
  } finally {
    fixtureSrv.close();
  }

  // 7. Exhaustive Interactive UI Discovery E2E (hermetic port-0 fixture testing:
  //    dropdown menu, sidebar collapse, details+ARIA accordion, scroll-reveal opacity:0 below fold,
  //    bulk sibling template grid prioritization, unnamed parent-labeled switch, toggle-verb label,
  //    hermetic localStorage reset, and required email form crossing)
  const uiFixtureSrv = createServer((req, res) => {
    const u = new URL(req.url ?? "/", "http://127.0.0.1");

    if (u.pathname === "/portal") {
      res.writeHead(200, { "content-type": "text/html" });
      res.end(
        "<!doctype html><html><head><title>Portal</title></head><body><h1>Member Portal</h1></body></html>",
      );

      return;
    }

    if (u.pathname === "/hidden-footer") {
      res.writeHead(200, { "content-type": "text/html" });
      res.end(
        "<!doctype html><html><head><title>Footer Page</title></head><body><h1>Footer Route</h1></body></html>",
      );

      return;
    }

    if (u.pathname === "/menu-dest") {
      res.writeHead(200, { "content-type": "text/html" });
      res.end(
        "<!doctype html><html><head><title>Menu Destination</title></head><body><h1>Menu Target</h1></body></html>",
      );

      return;
    }

    res.writeHead(200, { "content-type": "text/html" });
    res.end(`<!doctype html>
<html>
<head><title>UI Discovery Fixture</title>
<style>
  .bulk-grid { display: flex; flex-wrap: wrap; gap: 4px; }
  .below-fold { margin-top: 1800px; opacity: 0; }
  [hidden] { display: none !important; }
</style>
</head>
<body>
  <div id="root">
    <header>
      <button id="sidebar-btn" aria-expanded="true" onclick="this.setAttribute('aria-expanded', this.getAttribute('aria-expanded')==='true'?'false':'true'); document.getElementById('sb').hidden = this.getAttribute('aria-expanded')==='false';">Sidebar</button>
      <button id="menu-btn" aria-haspopup="menu" aria-expanded="false" onclick="const m=document.getElementById('dd-menu'); const open=m.hidden; m.hidden=!open; this.setAttribute('aria-expanded', String(open));">More</button>
      <div id="dd-menu" role="menu" aria-label="More actions" hidden>
        <a role="menuitem" href="/menu-dest">Menu Destination</a>
      </div>
      <button id="pause-btn" onclick="this.textContent = this.textContent.trim()==='Pause demo' ? 'Play demo' : 'Pause demo';">Pause demo</button>
      <div class="sw-row"><span>Sound FX</span><button role="switch" aria-checked="false" onclick="this.setAttribute('aria-checked', this.getAttribute('aria-checked')==='true'?'false':'true');"></button></div>
    </header>
    <aside id="sb"><p>Sidebar Panel</p></aside>
    <main>
      <section class="bulk-grid" aria-label="Templates">
        <button onclick="localStorage.setItem('picked','1'); document.getElementById('root').innerHTML='<h1>Picked T1</h1><button>Only In T1</button>';">A Template 1</button>
        <button onclick="localStorage.setItem('picked','2');">A Template 2</button>
        <button onclick="localStorage.setItem('picked','3');">A Template 3</button>
        <button onclick="localStorage.setItem('picked','4');">A Template 4</button>
        <button onclick="localStorage.setItem('picked','5');">A Template 5</button>
        <button onclick="localStorage.setItem('picked','6');">A Template 6</button>
      </section>
      <details><summary>FAQ Accordion</summary><p>Expanded FAQ content</p></details>
      <form onsubmit="event.preventDefault(); if(this.email.value.includes('@')) location.href='/portal';">
        <input name="email" type="email" required placeholder="Email" />
        <button type="submit">Enter Portal</button>
      </form>
      <section class="below-fold">
        <a href="/hidden-footer">Hidden Footer Link</a>
      </section>
    </main>
  </div>
  <script>
    if (localStorage.getItem('picked')) {
      document.getElementById('root').innerHTML = '<h1>Contaminated Storage</h1>';
    }
  </script>
</body>
</html>`);
  });

  await new Promise<void>((resolve) => uiFixtureSrv.listen(0, "127.0.0.1", resolve));
  const uiAddr = z.object({ port: z.number() }).parse(uiFixtureSrv.address());
  const uiUrl = `http://127.0.0.1:${uiAddr.port}/`;

  try {
    const uiOut = join(tmp, "ui-discovery-out");
    await runBinAsync(
      [
        "explore",
        uiUrl,
        "--platform",
        "web",
        "--session",
        `flowshot-ui-disc-${process.pid}`,
        "-o",
        uiOut,
        "--max-depth",
        "2",
        "--max-states",
        "30",
        "--max-steps",
        "35",
      ],
      undefined,
      // Persistent Chromium profile dirs land inside tmp so they are cleaned up with it
      { FLOWSHOT_SESSIONS_DIR: join(tmp, "sessions") },
    );
    const qaUi = readQa(uiOut);
    const locs = new Set(qaUi.discovered.map((s) => s.location));
    assert(qaUi.errors.length === 0, `UI discovery had errors: ${qaUi.errors.join("; ")}`);
    assert(
      locs.has("/hidden-footer"),
      "Missed below-fold opacity:0 scroll-reveal link /hidden-footer",
    );
    assert(locs.has("/portal"), "Missed required-email submit_form transition to /portal");
    assert(locs.has("/menu-dest"), "Missed dropdown menu -> /menu-dest transition");
    assert(
      qaUi.transitions.some(
        (t) =>
          t.action.name === "More" && t.action.kind === "disclose" && t.fromState !== t.toState,
      ),
      "Dropdown menu 'More' must be ranked disclose and transition to a distinct state",
    );
    assert(
      qaUi.transitions.some(
        (t) =>
          t.action.name === "Sidebar" && t.action.kind === "disclose" && t.fromState !== t.toState,
      ),
      "Sidebar toggle 'Sidebar' must be ranked disclose and transition to a distinct state",
    );
    assert(
      qaUi.transitions.some(
        (t) =>
          t.action.name === "FAQ Accordion" &&
          t.action.kind === "disclose" &&
          t.fromState !== t.toState,
      ),
      "<details><summary> 'FAQ Accordion' must be ranked disclose and transition to a distinct state",
    );
    assert(
      qaUi.transitions.some(
        (t) =>
          t.action.name === "Sound FX" && t.action.kind === "disclose" && t.fromState !== t.toState,
      ),
      "Parent-labeled unnamed switch 'Sound FX' must be ranked disclose and transition to a distinct state",
    );
    assert(
      qaUi.transitions.some((t) => t.action.name === "Pause demo" && t.fromState !== t.toState),
      "Toggle-verb 'Pause demo' collapsed onto same StateId",
    );
    assert(
      qaUi.transitions.some(
        (t) => t.action.name === "A Template 3" && t.action.kind === "bulk_click",
      ),
      "Bulk template grid sibling #3 must be deprioritized to bulk_click",
    );
  } finally {
    uiFixtureSrv.close();
  }

  // 8. Static Codeflow Automatic Algorithm & State-Machine Discovery E2E (TS + Go + Pathfind + Topology + HTTP + MCP)
  const cfFixtureDir = join(tmp, "codeflow-fixture");
  mkdirSync(join(cfFixtureDir, "src"), { recursive: true });
  mkdirSync(join(cfFixtureDir, "cmd"), { recursive: true });
  writeFileSync(
    join(cfFixtureDir, "src", "order.ts"),
    [
      'import { validateOrder } from "./validator";',
      "export function runOrderFlow(order: unknown, phase: string) {",
      '  let status = "idle";',
      '  status = "validating";',
      "  try {",
      "    if (!validateOrder(order)) {",
      '      status = "rejected";',
      '      throw new Error("Invalid order");',
      "      const deadAfterThrow = 42;",
      "    }",
      "  } catch (err) {",
      '    status = "failed";',
      "    throw err;",
      "  } finally {",
      '    const cleaned = "done";',
      "  }",
      "  switch (phase) {",
      '    case "draft":',
      '      status = "submitted";',
      "      break;",
      '    case "submitted":',
      '      status = "approved";',
      "      break;",
      "    default:",
      '      status = "archived";',
      "  }",
      "  for (let i = 0; i < 3; i++) {",
      "    if (i === 2) { return status; }",
      "  }",
      "  return status;",
      "}",
    ].join("\n"),
  );
  writeFileSync(
    join(cfFixtureDir, "src", "validator.ts"),
    [
      "export function validateOrder(order: unknown): boolean {",
      "  if (!order) { return false; }",
      "  return true;",
      "}",
    ].join("\n"),
  );
  writeFileSync(
    join(cfFixtureDir, "cmd", "worker.go"),
    [
      "package main",
      "type Res struct { Ok bool }",
      "func runWorker(mode string) (*Res, error) {",
      "  switch mode {",
      '  case "fast":',
      "    return &Res{Ok: true}, nil",
      '  case "safe":',
      "    return &Res{Ok: false}, nil",
      "  }",
      "  return &Res{Ok: true}, nil",
      "}",
    ].join("\n"),
  );

  const codeOut = join(tmp, "codeflow-out");
  runBin(["explore", cfFixtureDir, "--platform", "code", "-o", codeOut]);
  const qaCode = readQa(codeOut);
  assert(
    qaCode.discovered.length >= 15 && qaCode.transitions.length >= 15,
    `Codeflow explore produced too few states/transitions (${qaCode.discovered.length}/${qaCode.transitions.length})`,
  );

  const AlgReport = z.object({
    totalCallsStitched: z.number(),
    graph: z.object({
      nodes: z.array(z.object({ id: z.string(), qualifiedName: z.string(), kind: z.string() })),
      edges: z.array(z.object({ fromId: z.string(), toId: z.string(), kind: z.string() })),
    }),
    stateMachines: z.array(
      z.object({ kind: z.string(), name: z.string(), states: z.array(z.string()) }),
    ),
    executionPaths: z.array(z.object({ id: z.string(), length: z.number() })),
    errorPaths: z.array(z.object({ id: z.string(), hasError: z.boolean() })),
    deadBlocks: z.array(z.object({ nodeId: z.string(), label: z.string(), file: z.string() })),
  });

  const algRep = AlgReport.parse(
    JSON.parse(readFileSync(join(codeOut, "algorithm-graph.json"), "utf8")),
  );

  assert(
    algRep.totalCallsStitched >= 1,
    "Expected inter-procedural call stitching into validateOrder",
  );
  assert(
    algRep.stateMachines.some(
      (m) =>
        m.kind === "switch_fsm" && m.states.includes("draft") && m.states.includes("submitted"),
    ),
    "Expected switch_fsm discovery for phase switch",
  );
  assert(
    algRep.stateMachines.some(
      (m) =>
        m.kind === "setter_fsm" && m.states.includes("idle") && m.states.includes("validating"),
    ),
    "Expected setter_fsm discovery for status transitions",
  );
  assert(
    algRep.deadBlocks.length === 1 &&
      (algRep.deadBlocks[0]?.label ?? "").includes("deadAfterThrow"),
    `Expected exactly 1 dead block (deadAfterThrow, 0 false dead blocks on finally or Go struct return), got: ${JSON.stringify(algRep.deadBlocks)}`,
  );
  assert(algRep.executionPaths.length >= 1, "Expected non-empty executionPaths");
  assert(algRep.errorPaths.length >= 1, "Expected non-empty errorPaths");

  const codeTopo = z
    .object({
      unreachableStates: z.array(z.string()),
      cycleWitnesses: z.array(z.unknown()),
    })
    .parse(JSON.parse(runBin(["topology", codeOut, "--json"])));

  assert(
    codeTopo.unreachableStates.length === 1 &&
      codeTopo.unreachableStates[0] === algRep.deadBlocks[0]?.nodeId,
    `Expected unreachableStates to match exactly the 1 deadAfterThrow block, got ${JSON.stringify(codeTopo.unreachableStates)}`,
  );
  assert(codeTopo.cycleWitnesses.length >= 1, "Expected loop cycle witness in algorithm topology");

  const validatorDecision = algRep.graph.nodes.find(
    (n) => n.qualifiedName === "validateOrder" && n.kind === "decision",
  );

  if (validatorDecision === undefined) {
    throw new Error("Missing validateOrder decision node in stitched graph");
  }

  const interprocPath = z
    .object({ found: z.boolean(), length: z.number() })
    .parse(JSON.parse(runBin(["path", codeOut, "--to", validatorDecision.id, "--json"])));

  assert(
    interprocPath.found && interprocPath.length >= 3,
    `Expected inter-procedural path from alg:root into validateOrder decision (found=${interprocPath.found}, len=${interprocPath.length})`,
  );

  const algMermaid = runBin(["code", cfFixtureDir, "--mode", "algorithm"]);
  assert(
    algMermaid.startsWith("flowchart TD") &&
      algMermaid.includes("subgraph") &&
      algMermaid.includes("validateOrder"),
    "flowshot code --mode algorithm did not emit expected Mermaid subgraphs",
  );

  // Filter inside Code Mode so the full `format: "both"` report + Mermaid stays within the 24k output cap.
  const mcpCfInput =
    [
      JSON.stringify({ jsonrpc: "2.0", id: 1, method: "initialize", params: {} }),
      codeCall(
        2,
        `async () => {
          const res = await codemode.discover_code_flows(${JSON.stringify({
            sourceDir: cfFixtureDir,
            focusSymbol: "runOrderFlow",
            format: "both",
          })});
          return {
            report: {
              totalCallsStitched: res.report.totalCallsStitched,
              nodeCount: res.report.graph.nodes.length,
              edgeCount: res.report.graph.edges.length,
              stateMachines: res.report.stateMachines,
              executionPathCount: res.report.executionPaths.length,
              errorPathCount: res.report.errorPaths.length,
              deadBlocks: res.report.deadBlocks,
            },
            mermaid: res.mermaid,
          };
        }`,
      ),
    ].join("\n") + "\n";

  const mcpCfLines = runBin(["mcp"], mcpCfInput).trim().split("\n");
  const mcpCfCall = McpToolCall.parse(JSON.parse(mcpCfLines[1] ?? "{}"));
  assert(!mcpCfCall.result.isError, "MCP discover_code_flows returned error");
  const firstCfBlock = mcpCfCall.result.content[0];

  if (firstCfBlock === undefined || firstCfBlock.type !== "text") {
    throw new Error("MCP discover_code_flows did not return a text block");
  }

  const mcpCfPayload = z
    .object({
      report: z.object({
        totalCallsStitched: z.number(),
        nodeCount: z.number(),
        edgeCount: z.number(),
        stateMachines: z.array(
          z.object({ kind: z.string(), name: z.string(), states: z.array(z.string()) }),
        ),
        executionPathCount: z.number(),
        errorPathCount: z.number(),
        deadBlocks: z.array(z.object({ nodeId: z.string(), label: z.string(), file: z.string() })),
      }),
      mermaid: z.string(),
    })
    .parse(JSON.parse(firstCfBlock.text));

  assert(
    mcpCfPayload.report.totalCallsStitched >= 1 &&
      mcpCfPayload.report.nodeCount >= 1 &&
      mcpCfPayload.report.edgeCount >= 1 &&
      mcpCfPayload.report.stateMachines.length >= 1 &&
      mcpCfPayload.report.executionPathCount >= 1 &&
      mcpCfPayload.report.errorPathCount >= 1 &&
      mcpCfPayload.report.deadBlocks.length === 1 &&
      mcpCfPayload.mermaid.startsWith("flowchart TD"),
    "MCP discover_code_flows missing stitched calls, FSM/path/dead-block summary, or Mermaid output",
  );

  process.stdout.write(
    `6-surface + Codeflow Algorithm/FSM + Flight Recorder + Multi-Persona + Exhaustive UI Discovery E2E PASS: CLI (${qaCli.discovered.length} states), TUI (${qaTui.discovered.length} states), HTTP, WebSocket, Code Mode MCP (${toolsList.result.tools.length} code tool covering ${codeModeOps.length} ops + ${promptsList.result.prompts.length} prompts), Codeflow (${qaCode.discovered.length} algorithm nodes, ${algRep.stateMachines.length} FSMs, ${algRep.totalCallsStitched} stitched calls).\n`,
  );
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
