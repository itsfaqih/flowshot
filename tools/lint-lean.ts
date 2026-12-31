import { spawnSync } from "node:child_process";
import { resolve } from "node:path";

const leanDir = resolve("lean");

const run = (command: string, args: readonly string[], cwd: string): string => {
  const result = spawnSync(command, [...args], { cwd, encoding: "utf8" });

  if (result.error !== undefined) throw result.error;

  if (result.status !== 0) {
    process.stderr.write(result.stdout);
    process.stderr.write(result.stderr);
    process.exit(result.status ?? 1);
  }

  return `${result.stdout}${result.stderr}`;
};

// 1. Build the Lean 4 library and native Zero-Node `flowshot` binary.
run("lake", ["build"], leanDir);

// 2. Verify all 101 Lean 4 theorems compile without `sorryAx`.
const axioms = run("lake", ["env", "lean", "Flowshot/Verify.lean"], leanDir);

if (axioms.includes("sorryAx")) {
  process.stderr.write(`Lean axiom audit failed: found sorryAx:\n${axioms}\n`);
  process.exit(1);
}

// 3. Run the compiled binary's built-in pure Lean 4 self-test suite.
run("./.lake/build/bin/flowshot", ["self-test"], leanDir);
