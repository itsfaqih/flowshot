import { spawn, spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, symlinkSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { z } from "zod";

const root = resolve(import.meta.dirname, "..");
const bin = resolve(root, "lean/.lake/build/bin/flowshot");

const QaReport = z.object({
  discovered: z.array(z.object({ id: z.string(), location: z.string() })),
  transitions: z.array(z.object({ fromState: z.string(), toState: z.string() })),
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
    tools: z.array(z.object({ name: z.string() })),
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

const runBin = (args: readonly string[], input?: string): string => {
  const res =
    input === undefined
      ? spawnSync(bin, [...args], { cwd: root, encoding: "utf8" })
      : spawnSync(bin, [...args], { cwd: root, encoding: "utf8", input });

  if (res.error !== undefined) throw res.error;

  if (res.status !== 0) {
    throw new Error(
      `flowshot ${args.join(" ")} failed (exit ${res.status ?? "signal"}):\n${res.stdout}\n${res.stderr}`,
    );
  }

  return res.stdout;
};

const readQa = (dir: string) =>
  QaReport.parse(JSON.parse(readFileSync(join(dir, "qa-report.json"), "utf8")));

const assert = (cond: boolean, msg: string): void => {
  if (!cond) throw new Error(`Surface verification failed: ${msg}`);
};

const tmp = mkdtempSync(join(tmpdir(), "flowshot-surfaces-"));

try {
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
    "8",
  ]);
  const qaTui = readQa(tuiOut);
  assert(qaTui.discovered.length >= 3 && qaTui.errors.length === 0, "TUI exploration");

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
      "--ws-msg",
      '{"op":"ping"}',
      "--ws-msg",
      '{"op":"topology"}',
      "--ws-msg",
      JSON.stringify({ op: "path", to: goalId }),
      "-o",
      wsOut,
      "--max-depth",
      "1",
      "--max-steps",
      "6",
    ]);
    const qaWs = readQa(wsOut);
    assert(
      qaWs.discovered.length >= 3 && qaWs.errors.length === 0,
      "WebSocket surface exploration",
    );

    // Streamable HTTP MCP endpoint (`POST /mcp`) + CSRF/Origin/read-only security guards
    const httpMcpResp = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "tools/call",
        params: { name: "find_path", arguments: { outputDir: cliOut, to: goalId } },
      }),
    });

    assert(httpMcpResp.status === 200, `Expected 200 on POST /mcp, got ${httpMcpResp.status}`);
    const httpMcpCall = McpToolCall.parse(await httpMcpResp.json());
    assert(!httpMcpCall.result.isError, "HTTP POST /mcp find_path isError");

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
  } finally {
    srv.kill("SIGTERM");
  }

  // 5. MCP Path-Finding + stdio MCP server (15 tools, prompts, inline PNG image block, stdio purity)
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

  const mcpInput =
    [
      JSON.stringify({ jsonrpc: "2.0", id: 1, method: "initialize", params: {} }),
      JSON.stringify({ jsonrpc: "2.0", method: "notifications/initialized", params: {} }),
      JSON.stringify({ jsonrpc: "2.0", id: 2, method: "tools/list", params: {} }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 3,
        method: "tools/call",
        params: { name: "open_workspace", arguments: { outputDir: cliOut, sourceDir: "." } },
      }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 4,
        method: "tools/call",
        params: { name: "find_path", arguments: { to: goalId } },
      }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 5,
        method: "tools/call",
        params: { name: "get_screen", arguments: { stateId: goalId } },
      }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 6,
        method: "tools/call",
        params: {
          name: "explore_app",
          arguments: {
            target: bin,
            platform: "cli",
            outputDir: mcpExploreOut,
            maxDepth: 1,
            maxSteps: 4,
          },
        },
      }),
      JSON.stringify({ jsonrpc: "2.0", id: 7, method: "prompts/list", params: {} }),
      JSON.stringify({
        jsonrpc: "2.0",
        id: 8,
        method: "prompts/get",
        params: {
          name: "qa_audit_app",
          arguments: { target: bin, sourceDir: ".", platform: "cli" },
        },
      }),
    ].join("\n") + "\n";

  const mcpLines = runBin(["mcp"], mcpInput).trim().split("\n");
  assert(
    mcpLines.length === 8,
    `Expected 8 pure JSON-RPC lines (excluding notification), got ${mcpLines.length}`,
  );
  const toolsList = McpToolsList.parse(JSON.parse(mcpLines[1] ?? "{}"));
  const toolNames = new Set(toolsList.result.tools.map((t) => t.name));

  for (const required of [
    "open_workspace",
    "explore_app",
    "crawl_site",
    "find_path",
    "find_all_paths",
    "find_constrained_path",
    "analyze_topology",
    "list_screens",
    "get_screen",
    "audit_coverage",
    "link_code",
  ]) {
    assert(toolNames.has(required), `MCP missing tool ${required}`);
  }

  const wsOpenCall = McpToolCall.parse(JSON.parse(mcpLines[2] ?? "{}"));
  assert(!wsOpenCall.result.isError, "MCP open_workspace isError");

  // find_path & get_screen omit outputDir and inherit the active session workspace
  const mcpPathCall = McpToolCall.parse(JSON.parse(mcpLines[3] ?? "{}"));
  assert(!mcpPathCall.result.isError, "MCP find_path (session workspace) isError");
  const firstText = mcpPathCall.result.content.find((c) => c.type === "text");
  const mcpPath = PathResponse.parse(JSON.parse(firstText?.text ?? "{}"));
  assert(mcpPath.found && mcpPath.length >= 1, "MCP find_path result");

  const screenCall = McpToolCall.parse(JSON.parse(mcpLines[4] ?? "{}"));
  assert(!screenCall.result.isError, "MCP get_screen isError");
  const imgBlock = screenCall.result.content.find((c) => c.type === "image");
  assert(
    imgBlock !== undefined &&
      imgBlock.mimeType === "image/png" &&
      imgBlock.data.startsWith("iVBORw0"),
    "MCP get_screen inline PNG base64 image block",
  );

  const exploreCall = McpToolCall.parse(JSON.parse(mcpLines[5] ?? "{}"));
  assert(!exploreCall.result.isError, "MCP explore_app stdio purity");

  const promptsList = McpPromptsList.parse(JSON.parse(mcpLines[6] ?? "{}"));
  assert(promptsList.result.prompts.length >= 2, "MCP prompts/list");

  const promptGet = z
    .object({ result: z.object({ messages: z.array(z.object({ role: z.string() })).min(1) }) })
    .parse(JSON.parse(mcpLines[7] ?? "{}"));

  assert(promptGet.result.messages[0]?.role === "user", "MCP prompts/get qa_audit_app");

  // Symlink containment test in `get_screen`: symlink escaping outDir/screens must NOT be read
  const symlinkStateId = qaCli.discovered[0]?.id ?? "";
  const escapedPng = join(cliOut, "screens", `${symlinkStateId}.png`);
  rmSync(escapedPng, { force: true });
  symlinkSync("/etc/hosts", escapedPng);

  const symReq =
    JSON.stringify({
      jsonrpc: "2.0",
      id: 8,
      method: "tools/call",
      params: { name: "get_screen", arguments: { outputDir: cliOut, stateId: symlinkStateId } },
    }) + "\n";

  const symResp = McpToolCall.parse(JSON.parse(runBin(["mcp"], symReq).trim()));
  assert(
    symResp.result.content.every((c) => c.type !== "image"),
    "get_screen leaked symlink escaping outDir/screens",
  );

  process.stdout.write(
    `5-surface live E2E PASS: CLI (${qaCli.discovered.length} states), TUI (${qaTui.discovered.length} states), HTTP, WebSocket, MCP (${toolsList.result.tools.length} tools + ${promptsList.result.prompts.length} prompts + HTTP /mcp).\n`,
  );
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
