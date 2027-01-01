import { spawn, spawnSync, type SpawnSyncReturns } from "node:child_process";
import { createHash } from "node:crypto";
import {
  chmodSync,
  cpSync,
  existsSync,
  lstatSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  readlinkSync,
  realpathSync,
  rmSync,
  statSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { isAbsolute, join, resolve } from "node:path";
import { z } from "zod";

const root = resolve(import.meta.dirname, "..");
const bin = resolve(root, "lean/.lake/build/bin/flowshot");
const installScriptPath = resolve(root, "install.sh");

const McpToolsList = z.object({
  result: z.object({
    tools: z.array(z.object({ name: z.string(), description: z.string() })),
  }),
});

const McpServerEntry = z.object({
  command: z.string(),
  args: z.array(z.string()),
});

const McpJsonWithExisting = z.object({
  theme: z.string(),
  mcpServers: z.object({
    flowshot: McpServerEntry,
    existing: McpServerEntry,
  }),
});

const McpJsonFlowshotOnly = z.object({
  mcpServers: z.object({
    flowshot: McpServerEntry,
  }),
});

const assert = (cond: boolean, msg: string): void => {
  if (!cond) throw new Error(`Install verification failed: ${msg}`);
};

const detectPlatform = (): string => {
  if (process.platform === "darwin") return "darwin";

  if (process.platform === "linux") return "linux";

  throw new Error(`Unsupported test platform: ${process.platform}`);
};

const detectArchitecture = (): string => {
  if (process.arch === "arm64") return "arm64";

  if (process.arch === "x64") return "x86_64";

  throw new Error(`Unsupported test architecture: ${process.arch}`);
};

const claudeDesktopDir = (home: string): string =>
  process.platform === "darwin"
    ? join(home, "Library", "Application Support", "Claude")
    : join(home, ".config", "Claude");

const claudeDesktopConfigPath = (home: string): string =>
  join(claudeDesktopDir(home), "claude_desktop_config.json");

const cursorConfigPath = (home: string): string => join(home, ".cursor", "mcp.json");

const windsurfConfigPath = (home: string): string =>
  join(home, ".codeium", "windsurf", "mcp_config.json");

const sanitizedPath = (() => {
  const dirs = (process.env["PATH"] ?? "/usr/bin:/bin:/usr/sbin:/sbin")
    .split(":")
    .filter((dir) => dir.length > 0 && !existsSync(join(dir, "claude")));

  return dirs.length > 0 ? dirs.join(":") : "/usr/bin:/bin:/usr/sbin:/sbin";
})();

const installEnv = (home: string, baseUrl: string, extraEnv: Record<string, string> = {}) => ({
  PATH: sanitizedPath,
  HOME: home,
  XDG_CONFIG_HOME: join(home, ".config"),
  CLAUDE_CONFIG_DIR: join(home, ".claude"),
  TMPDIR: tmpdir(),
  FLOWSHOT_VERSION: "latest",
  FLOWSHOT_RELEASE_BASE_URL: baseUrl,
  ...extraEnv,
});

const runProcess = (
  command: string,
  args: readonly string[],
  extraEnv: Record<string, string>,
): SpawnSyncReturns<string> =>
  spawnSync(command, [...args], {
    cwd: root,
    encoding: "utf8",
    env: extraEnv,
  });

type RunResult = {
  status: number | null;
  stdout: string;
  stderr: string;
};

const runCurlInstall = (
  scriptBaseUrl: string,
  releaseBaseUrl: string,
  home: string,
  args: readonly string[],
  cwd: string = root,
  extraEnv: Record<string, string> = {},
): Promise<RunResult> =>
  new Promise((done, fail) => {
    const child = spawn(
      "sh",
      ["-c", 'curl -fsSL "$FLOWSHOT_TEST_INSTALL_URL" | sh -s -- "$@"', "sh", ...args],
      {
        cwd,
        env: {
          ...installEnv(home, releaseBaseUrl, extraEnv),
          FLOWSHOT_TEST_INSTALL_URL: `${scriptBaseUrl}/install.sh`,
        },
        stdio: ["ignore", "pipe", "pipe"],
      },
    );

    let stdout = "";
    let stderr = "";

    child.stdout.on("data", (chunk: Buffer) => {
      stdout += chunk.toString();
    });

    child.stderr.on("data", (chunk: Buffer) => {
      stderr += chunk.toString();
    });

    child.on("error", fail);

    child.on("close", (code) => {
      done({ status: code, stdout, stderr });
    });
  });

const runInstalled = (
  binPath: string,
  args: readonly string[],
  input?: string,
): SpawnSyncReturns<string> =>
  input === undefined
    ? spawnSync(binPath, [...args], { cwd: root, encoding: "utf8" })
    : spawnSync(binPath, [...args], { cwd: root, encoding: "utf8", input });

const runBin = (args: readonly string[]): string => {
  const res = spawnSync(bin, [...args], { cwd: root, encoding: "utf8" });

  if (res.error !== undefined) throw res.error;

  if (res.status !== 0) {
    throw new Error(`flowshot ${args.join(" ")} failed: ${res.stderr}`);
  }

  return res.stdout;
};

const assertMcpJsonWithExisting = (
  label: string,
  configPath: string,
  expectedCommand: string,
): void => {
  const parsed = McpJsonWithExisting.parse(JSON.parse(readFileSync(configPath, "utf8")));
  assert(
    parsed.mcpServers.flowshot.command === expectedCommand,
    `${label} flowshot command mismatch: ${parsed.mcpServers.flowshot.command}`,
  );
  assert(
    JSON.stringify(parsed.mcpServers.flowshot.args) === '["mcp"]',
    `${label} flowshot args mismatch: ${JSON.stringify(parsed.mcpServers.flowshot.args)}`,
  );
  assert(
    parsed.mcpServers.existing.command === "/usr/bin/existing",
    `${label} lost existing server command`,
  );
  assert(
    JSON.stringify(parsed.mcpServers.existing.args) === '["serve"]',
    `${label} lost existing server args`,
  );
  assert(parsed.theme === "dark", `${label} lost top-level theme key`);
};

const seedJson = `{
  "theme": "dark",
  "mcpServers": {
    "existing": {
      "command": "/usr/bin/existing",
      "args": ["serve"]
    }
  }
}
`;

const seedCodexToml = [
  "# user config",
  'model = "gpt-5"',
  "",
  "[mcp_servers.other]",
  'command = "/usr/bin/other"',
  'args = ["serve"]',
  "",
].join("\n");

const osName = detectPlatform();
const archName = detectArchitecture();
const assetName = `flowshot-${osName}-${archName}.tar.gz`;
const expectedVersion = runBin(["version"]).trim();

let tmp = "";
let serverStage = "";
let server: ReturnType<typeof createServer> | undefined;

try {
  tmp = mkdtempSync(join(tmpdir(), "flowshot-install-"));
  serverStage = mkdtempSync(join(tmpdir(), "flowshot-install-assets-"));
  const payloadDir = join(serverStage, "payload");

  mkdirSync(payloadDir, { recursive: true });

  cpSync(bin, join(payloadDir, "flowshot"));

  chmodSync(join(payloadDir, "flowshot"), 0o755);

  cpSync(resolve(root, "LICENSE"), join(payloadDir, "LICENSE"));

  cpSync(resolve(root, "README.md"), join(payloadDir, "README.md"));

  const tarballPath = join(serverStage, assetName);

  const tarRes = spawnSync(
    "tar",
    ["-czf", tarballPath, "-C", payloadDir, "flowshot", "LICENSE", "README.md"],
    { encoding: "utf8" },
  );

  if (tarRes.error !== undefined) throw tarRes.error;

  if (tarRes.status !== 0) {
    throw new Error(`tar failed (exit ${tarRes.status ?? "signal"}): ${tarRes.stderr}`);
  }

  const tarball = readFileSync(tarballPath);
  const sha256 = createHash("sha256").update(tarball).digest("hex");
  const checksums = `${sha256}  ${assetName}\n`;
  const tamperedTarball = Buffer.from("tampered tarball payload\n");
  const installScript = readFileSync(installScriptPath);

  const srv = createServer((req, res) => {
    const pathname = new URL(req.url ?? "/", "http://127.0.0.1").pathname;

    if (pathname === "/install.sh") {
      res.writeHead(200, { "content-type": "text/x-shellscript" });
      res.end(installScript);

      return;
    }

    if (pathname === `/${assetName}`) {
      res.writeHead(200, { "content-type": "application/gzip" });
      res.end(tarball);

      return;
    }

    if (pathname === "/SHA256SUMS.txt") {
      res.writeHead(200, { "content-type": "text/plain" });
      res.end(checksums);

      return;
    }

    if (pathname === `/tampered/${assetName}`) {
      res.writeHead(200, { "content-type": "application/gzip" });
      res.end(tamperedTarball);

      return;
    }

    if (pathname === "/tampered/SHA256SUMS.txt") {
      res.writeHead(200, { "content-type": "text/plain" });
      res.end(checksums);

      return;
    }

    res.writeHead(404, { "content-type": "text/plain" });
    res.end("not found");
  });

  server = srv;

  await new Promise<void>((done) => srv.listen(0, "127.0.0.1", () => done()));

  const address = z.object({ port: z.number() }).parse(srv.address());
  const baseUrl = `http://127.0.0.1:${address.port}`;

  // 1. Full curl install with explicit MCP targets into a pre-populated HOME.
  const home1 = join(tmp, "home-1");
  const bin1 = join(tmp, "bin-1");
  const bin1Path = join(bin1, "flowshot");

  mkdirSync(join(home1, ".codex"), { recursive: true });
  mkdirSync(join(home1, ".cursor"), { recursive: true });
  mkdirSync(claudeDesktopDir(home1), { recursive: true });
  mkdirSync(join(home1, ".codeium", "windsurf"), { recursive: true });
  writeFileSync(join(home1, ".codex", "config.toml"), seedCodexToml);
  writeFileSync(cursorConfigPath(home1), seedJson);
  writeFileSync(claudeDesktopConfigPath(home1), seedJson);
  writeFileSync(windsurfConfigPath(home1), seedJson);

  const mcpArgs = ["codex", "cursor", "claude-desktop", "windsurf"];

  const install1 = await runCurlInstall(baseUrl, baseUrl, home1, [
    "--dir",
    bin1,
    "--mcp",
    mcpArgs.join(","),
  ]);

  assert(
    install1.status === 0,
    `first install failed (exit ${install1.status ?? "signal"}):\n${install1.stdout}\n${install1.stderr}`,
  );
  assert(
    install1.stdout.includes("chromium-browser"),
    `install output missing chromium-browser readiness line:\n${install1.stdout}`,
  );
  assert(
    install1.stdout.includes("ffmpeg"),
    `install output missing ffmpeg readiness line:\n${install1.stdout}`,
  );

  const versionRes = runInstalled(bin1Path, ["version"]);
  assert(versionRes.status === 0, `installed flowshot version failed: ${versionRes.stderr}`);
  assert(
    versionRes.stdout.includes(expectedVersion),
    `installed flowshot version did not report ${expectedVersion}: ${versionRes.stdout}`,
  );

  const selfTestRes = runInstalled(bin1Path, ["self-test"]);
  assert(selfTestRes.status === 0, `installed flowshot self-test failed: ${selfTestRes.stderr}`);
  assert(
    selfTestRes.stdout.includes("PASS"),
    `installed flowshot self-test did not print PASS: ${selfTestRes.stdout}`,
  );

  const mcpInput =
    [
      JSON.stringify({ jsonrpc: "2.0", id: 1, method: "initialize", params: {} }),
      JSON.stringify({ jsonrpc: "2.0", id: 2, method: "tools/list", params: {} }),
    ].join("\n") + "\n";

  const mcpRes = runInstalled(bin1Path, ["mcp"], mcpInput);
  assert(mcpRes.status === 0, `installed flowshot mcp failed: ${mcpRes.stderr}`);
  const mcpLines = mcpRes.stdout.trim().split("\n");
  assert(mcpLines.length >= 2, `expected 2 MCP responses, got ${mcpLines.length}`);
  const toolsList = McpToolsList.parse(JSON.parse(mcpLines[1] ?? "{}"));
  assert(
    toolsList.result.tools.length === 1,
    `expected 1 Code Mode MCP tool, got ${toolsList.result.tools.length}`,
  );
  assert(
    toolsList.result.tools[0]?.name === "code",
    `expected MCP tool named "code", got ${toolsList.result.tools[0]?.name}`,
  );
  const codeDesc = toolsList.result.tools[0]?.description ?? "";
  assert(
    codeDesc.includes("declare const codemode:") &&
      codeDesc.includes("open_workspace") &&
      codeDesc.includes("discover_code_flows"),
    "installed Code Mode MCP tool description missing expected TypeScript declarations",
  );

  const codexConfigPath = join(home1, ".codex", "config.toml");
  const codexFirst = readFileSync(codexConfigPath, "utf8");
  assert(codexFirst.includes("[mcp_servers.flowshot]"), "codex config missing flowshot table");
  assert(
    codexFirst.includes(`command = "${bin1Path}"`),
    `codex config flowshot command mismatch:\n${codexFirst}`,
  );
  assert(codexFirst.includes('args = ["mcp"]'), "codex config flowshot args mismatch");
  assert(codexFirst.includes("[mcp_servers.other]"), "codex config lost [mcp_servers.other]");
  assert(codexFirst.includes('command = "/usr/bin/other"'), "codex config lost other command");
  assert(codexFirst.includes("# user config"), "codex config lost user comment");

  assertMcpJsonWithExisting("cursor", cursorConfigPath(home1), bin1Path);
  assertMcpJsonWithExisting("claude-desktop", claudeDesktopConfigPath(home1), bin1Path);
  assertMcpJsonWithExisting("windsurf", windsurfConfigPath(home1), bin1Path);

  const cursorFirst = readFileSync(cursorConfigPath(home1), "utf8");
  const claudeDesktopFirst = readFileSync(claudeDesktopConfigPath(home1), "utf8");
  const windsurfFirst = readFileSync(windsurfConfigPath(home1), "utf8");

  // 2. Idempotency: a second run must not duplicate entries or alter other config.
  const install2 = await runCurlInstall(baseUrl, baseUrl, home1, [
    "--dir",
    bin1,
    "--mcp",
    mcpArgs.join(","),
  ]);

  assert(
    install2.status === 0,
    `second install failed (exit ${install2.status ?? "signal"}):\n${install2.stdout}\n${install2.stderr}`,
  );

  const codexSecond = readFileSync(codexConfigPath, "utf8");
  assert(
    codexSecond.split("[mcp_servers.flowshot]").length - 1 === 1,
    `expected exactly one flowshot table in codex config:\n${codexSecond}`,
  );
  assert(codexSecond === codexFirst, `codex config changed on second install:\n${codexSecond}`);
  assert(
    readFileSync(cursorConfigPath(home1), "utf8") === cursorFirst,
    "cursor config changed on second install",
  );
  assert(
    readFileSync(claudeDesktopConfigPath(home1), "utf8") === claudeDesktopFirst,
    "claude-desktop config changed on second install",
  );
  assert(
    readFileSync(windsurfConfigPath(home1), "utf8") === windsurfFirst,
    "windsurf config changed on second install",
  );
  assertMcpJsonWithExisting("cursor", cursorConfigPath(home1), bin1Path);
  assertMcpJsonWithExisting("claude-desktop", claudeDesktopConfigPath(home1), bin1Path);
  assertMcpJsonWithExisting("windsurf", windsurfConfigPath(home1), bin1Path);

  // 3. Auto mode: only clients with existing config directories are touched.
  const home3 = join(tmp, "home-3");
  const bin3 = join(tmp, "bin-3");
  const bin3Path = join(bin3, "flowshot");

  mkdirSync(join(home3, ".cursor"), { recursive: true });

  const install3 = await runCurlInstall(baseUrl, baseUrl, home3, ["--dir", bin3, "--mcp", "auto"]);
  assert(
    install3.status === 0,
    `auto install failed (exit ${install3.status ?? "signal"}):\n${install3.stdout}\n${install3.stderr}`,
  );
  assert(existsSync(cursorConfigPath(home3)), "auto mode did not create ~/.cursor/mcp.json");

  const cursorAuto = McpJsonFlowshotOnly.parse(
    JSON.parse(readFileSync(cursorConfigPath(home3), "utf8")),
  );

  assert(
    cursorAuto.mcpServers.flowshot.command === bin3Path,
    `auto cursor command mismatch: ${cursorAuto.mcpServers.flowshot.command}`,
  );
  assert(
    JSON.stringify(cursorAuto.mcpServers.flowshot.args) === '["mcp"]',
    "auto cursor args mismatch",
  );
  assert(
    !existsSync(join(home3, ".codex", "config.toml")),
    "auto mode created a codex config file without its directory",
  );
  assert(
    !existsSync(claudeDesktopConfigPath(home3)),
    "auto mode created Claude Desktop config without its directory",
  );
  assert(
    !existsSync(windsurfConfigPath(home3)),
    "auto mode created Windsurf config without ~/.codeium/windsurf",
  );

  // 4. Red check: a tampered tarball must fail SHA256 verification and install nothing.
  const home4 = join(tmp, "home-4");
  const bin4 = join(tmp, "bin-4");

  mkdirSync(home4, { recursive: true });

  const install4 = await runCurlInstall(baseUrl, `${baseUrl}/tampered`, home4, ["--dir", bin4]);
  assert(install4.status !== 0, "tampered tarball unexpectedly exited 0");
  assert(
    install4.stderr.includes("checksum mismatch"),
    `expected checksum mismatch in stderr, got: ${install4.stderr}`,
  );
  assert(
    !existsSync(join(bin4, "flowshot")),
    "tampered tarball installed a flowshot binary despite checksum mismatch",
  );

  // 5. Red check: an unknown flag must be rejected.
  const home5 = join(tmp, "home-5");

  mkdirSync(home5, { recursive: true });

  const unknownFlag = runProcess(
    "sh",
    [installScriptPath, "--unknown-flag"],
    installEnv(home5, baseUrl),
  );

  assert(unknownFlag.status !== 0, "unknown flag unexpectedly exited 0");
  assert(
    unknownFlag.stderr.includes("unknown option"),
    `expected unknown option in stderr, got: ${unknownFlag.stderr}`,
  );

  // 6. Relative --dir resolves to an absolute command path in MCP configs.
  const home6 = join(tmp, "home-6");
  const relCwd = join(tmp, "rel-cwd");

  mkdirSync(join(home6, ".cursor"), { recursive: true });
  mkdirSync(relCwd, { recursive: true });

  const install6 = await runCurlInstall(
    baseUrl,
    baseUrl,
    home6,
    ["--dir", "./bin", "--mcp", "cursor"],
    relCwd,
  );

  assert(
    install6.status === 0,
    `relative dir install failed (exit ${install6.status ?? "signal"}):\n${install6.stdout}\n${install6.stderr}`,
  );

  const relCursor = McpJsonFlowshotOnly.parse(
    JSON.parse(readFileSync(cursorConfigPath(home6), "utf8")),
  );

  const relCommand = relCursor.mcpServers.flowshot.command;
  assert(
    isAbsolute(relCommand),
    `relative --dir did not produce an absolute MCP command: ${relCommand}`,
  );
  assert(
    realpathSync(relCommand) === realpathSync(join(relCwd, "bin", "flowshot")),
    `relative --dir resolved to wrong command: ${relCommand}`,
  );

  // 7. Commented flowshot header in config.toml is replaced in place.
  const home7 = join(tmp, "home-7");
  const bin7 = join(tmp, "bin-7");
  const bin7Path = join(bin7, "flowshot");
  const codex7Dir = join(home7, ".codex");
  const codex7Path = join(codex7Dir, "config.toml");

  mkdirSync(codex7Dir, { recursive: true });
  writeFileSync(
    codex7Path,
    [
      "# user config",
      'model = "gpt-5"',
      "",
      "[mcp_servers.flowshot] # custom",
      'command = "/old/flowshot"',
      'args = ["mcp"]',
      "",
      "[mcp_servers.other]",
      'command = "/usr/bin/other"',
      'args = ["serve"]',
      "",
    ].join("\n"),
  );

  const install7 = await runCurlInstall(baseUrl, baseUrl, home7, ["--dir", bin7, "--mcp", "codex"]);
  assert(
    install7.status === 0,
    `commented header install failed (exit ${install7.status ?? "signal"}):\n${install7.stdout}\n${install7.stderr}`,
  );

  const codex7 = readFileSync(codex7Path, "utf8");

  const flowshotHeaders = codex7
    .split("\n")
    .filter((line) => line.includes("[mcp_servers.flowshot]"));

  assert(
    flowshotHeaders.length === 1,
    `expected exactly one flowshot header after replacing commented header:\n${codex7}`,
  );
  assert(
    flowshotHeaders[0] === "[mcp_servers.flowshot]",
    `commented flowshot header was not canonicalized: ${flowshotHeaders[0] ?? ""}`,
  );
  assert(!codex7.includes("/old/flowshot"), `codex config kept old flowshot command:\n${codex7}`);
  assert(
    codex7.includes(`command = "${bin7Path}"`),
    `codex config flowshot command mismatch:\n${codex7}`,
  );
  assert(codex7.includes("[mcp_servers.other]"), "commented header update lost other table");
  assert(codex7.includes("# user config"), "commented header update lost user comment");

  // 8. Symlinked MCP config stays a symlink and preserves permissions.
  const home8 = join(tmp, "home-8");
  const bin8 = join(tmp, "bin-8");
  const cursor8Dir = join(home8, ".cursor");
  const cursor8Path = join(cursor8Dir, "mcp.json");
  const cursor8Target = join(cursor8Dir, "real-mcp.json");

  mkdirSync(cursor8Dir, { recursive: true });
  writeFileSync(cursor8Target, seedJson);
  chmodSync(cursor8Target, 0o600);
  symlinkSync("real-mcp.json", cursor8Path);

  const install8 = await runCurlInstall(baseUrl, baseUrl, home8, [
    "--dir",
    bin8,
    "--mcp",
    "cursor",
  ]);

  assert(
    install8.status === 0,
    `symlink install failed (exit ${install8.status ?? "signal"}):\n${install8.stdout}\n${install8.stderr}`,
  );
  assert(lstatSync(cursor8Path).isSymbolicLink(), "cursor mcp.json symlink was replaced");
  assert(
    readlinkSync(cursor8Path) === "real-mcp.json",
    `cursor mcp.json symlink target changed: ${readlinkSync(cursor8Path)}`,
  );
  assertMcpJsonWithExisting("cursor symlink", cursor8Target, join(bin8, "flowshot"));
  assert(
    (statSync(cursor8Target).mode & 0o777) === 0o600,
    `cursor mcp.json permissions changed: ${(statSync(cursor8Target).mode & 0o777).toString(8)}`,
  );

  // 9. `--mcp -h` treats -h as an option and prints usage.
  const home9 = join(tmp, "home-9");

  mkdirSync(home9, { recursive: true });

  const mcpHelp = runProcess("sh", [installScriptPath, "--mcp", "-h"], installEnv(home9, baseUrl));

  assert(
    mcpHelp.status === 0,
    `--mcp -h failed (exit ${mcpHelp.status ?? "signal"}):\n${mcpHelp.stdout}\n${mcpHelp.stderr}`,
  );
  assert(mcpHelp.stdout.includes("Usage:"), `--mcp -h did not print usage: ${mcpHelp.stdout}`);

  // 10. `auto` inside a comma-separated --mcp list is accepted.
  const home10 = join(tmp, "home-10");
  const bin10 = join(tmp, "bin-10");

  mkdirSync(join(home10, ".cursor"), { recursive: true });

  const install10 = await runCurlInstall(baseUrl, baseUrl, home10, [
    "--dir",
    bin10,
    "--mcp",
    "auto,cursor",
  ]);

  assert(
    install10.status === 0,
    `auto,cursor install failed (exit ${install10.status ?? "signal"}):\n${install10.stdout}\n${install10.stderr}`,
  );

  const cursor10 = McpJsonFlowshotOnly.parse(
    JSON.parse(readFileSync(cursorConfigPath(home10), "utf8")),
  );

  assert(
    cursor10.mcpServers.flowshot.command === join(bin10, "flowshot"),
    `auto,cursor command mismatch: ${cursor10.mcpServers.flowshot.command}`,
  );

  // 11. Red check: a newline in --dir is rejected before writing MCP configs.
  const home11 = join(tmp, "home-11");
  const bin11 = join(tmp, "bin-11");

  mkdirSync(join(home11, ".cursor"), { recursive: true });
  mkdirSync(bin11, { recursive: true });

  const newlineDir = await runCurlInstall(baseUrl, baseUrl, home11, [
    "--dir",
    join(bin11, "bad\npath"),
    "--mcp",
    "cursor",
  ]);

  assert(newlineDir.status !== 0, "newline in --dir unexpectedly exited 0");
  assert(
    newlineDir.stderr.includes("must not contain newlines"),
    `expected newline rejection in stderr, got: ${newlineDir.stderr}`,
  );
  assert(!existsSync(cursorConfigPath(home11)), "newline in --dir wrote an MCP config");

  // 12. Missing Chromium and ffmpeg are reported non-fatally (install still exits 0).
  const home12 = join(tmp, "home-12");
  const bin12 = join(tmp, "bin-12");
  const cleanToolsDir = join(tmp, "clean-tools");

  const cleanToolsPath = (() => {
    mkdirSync(cleanToolsDir, { recursive: true });

    const tools = [
      "sh",
      "curl",
      "awk",
      "tr",
      "sha256sum",
      "shasum",
      "tar",
      "gzip",
      "gunzip",
      "mktemp",
      "cp",
      "chmod",
      "mv",
      "rm",
      "dirname",
      "cat",
      "uname",
      "mkdir",
    ];

    const searchDirs = sanitizedPath.split(":");

    for (const tool of tools) {
      for (const searchDir of searchDirs) {
        const candidate = join(searchDir, tool);

        if (existsSync(candidate)) {
          symlinkSync(candidate, join(cleanToolsDir, tool));
          break;
        }
      }
    }

    return cleanToolsDir;
  })();

  mkdirSync(home12, { recursive: true });

  const install12 = await runCurlInstall(baseUrl, baseUrl, home12, ["--dir", bin12], root, {
    PATH: cleanToolsPath,
  });

  assert(
    install12.status === 0,
    `install with missing browser/ffmpeg failed (exit ${install12.status ?? "signal"}):\n${install12.stdout}\n${install12.stderr}`,
  );
  assert(
    install12.stdout.includes("chromium-browser"),
    `missing-deps install output missing chromium-browser line:\n${install12.stdout}`,
  );
  assert(
    install12.stdout.includes("ffmpeg"),
    `missing-deps install output missing ffmpeg line:\n${install12.stdout}`,
  );
  assert(
    !`${install12.stdout}\n${install12.stderr}`.includes("Unknown command: doctor"),
    `install output leaked unknown doctor command:\n${install12.stdout}\n${install12.stderr}`,
  );

  // 13. Explicit FLOWSHOT_CHROME_BIN is detected and reported with its path.
  const home13 = join(tmp, "home-13");
  const bin13 = join(tmp, "bin-13");
  const fakeChrome = join(tmp, "fake-chrome");

  writeFileSync(fakeChrome, "#!/bin/sh\nexit 0\n");
  chmodSync(fakeChrome, 0o755);
  mkdirSync(home13, { recursive: true });

  const install13 = await runCurlInstall(baseUrl, baseUrl, home13, ["--dir", bin13], root, {
    FLOWSHOT_CHROME_BIN: fakeChrome,
  });

  assert(
    install13.status === 0,
    `FLOWSHOT_CHROME_BIN install failed (exit ${install13.status ?? "signal"}):\n${install13.stdout}\n${install13.stderr}`,
  );
  assert(
    install13.stdout.includes(`[OK] chromium-browser (${fakeChrome})`),
    `install output did not report FLOWSHOT_CHROME_BIN as OK:\n${install13.stdout}`,
  );

  process.stdout.write(
    `Install verification PASS: curl install, SHA256 checksum rejection, idempotent codex/cursor/claude-desktop/windsurf MCP setup, auto detection, absolute paths, symlink/permission preservation, dependency readiness, Code Mode MCP (${toolsList.result.tools.length} code tool).\n`,
  );
} finally {
  server?.close();

  if (tmp !== "") rmSync(tmp, { recursive: true, force: true });

  if (serverStage !== "") rmSync(serverStage, { recursive: true, force: true });
}
