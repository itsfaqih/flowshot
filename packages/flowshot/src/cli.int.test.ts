import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { describe, expect, test } from "vite-plus/test";
import pkg from "../package.json" with { type: "json" };

const cli = fileURLToPath(new URL("./cli.ts", import.meta.url));

const run = (...args: readonly string[]) =>
  spawnSync(process.execPath, [cli, ...args], { encoding: "utf8" });

describe("cli", () => {
  test("prints the package version for --version", () => {
    expect(run("--version").stdout).toBe(`${pkg.version}\n`);
  });

  test("prints usage when no command is given", () => {
    const result = run();

    expect(result.status).toBe(0);
    expect(result.stdout).toContain("Usage:");
  });

  test("rejects an unknown command with exit code 2", () => {
    const result = run("snapshot");

    expect(result.status).toBe(2);
    expect(result.stderr).toContain("Unknown command: snapshot");
  });
});
