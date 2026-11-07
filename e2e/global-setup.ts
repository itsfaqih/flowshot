import { spawn, type ChildProcess } from "node:child_process";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { startFixtureSite } from "../packages/flowshot/src/testing/fixture-site.ts";

const cli = resolve(import.meta.dirname, "../packages/flowshot/dist/cli.mjs");

const runCli = (args: readonly string[]): ChildProcess =>
  spawn(process.execPath, [cli, ...args], { stdio: ["ignore", "pipe", "inherit"] });

const finished = (child: ChildProcess): Promise<void> =>
  new Promise((done, fail) =>
    child.once("exit", (code) =>
      code === 0 ? done() : fail(new Error(`flowshot exited with ${code ?? "a signal"}`)),
    ),
  );

/** Starts `flowshot view` and resolves with the URL it prints, failing after 60 seconds. */
const view = (dir: string): Promise<{ url: string; child: ChildProcess }> => {
  const child = runCli(["view", dir]);

  return new Promise((done, fail) => {
    const timer = setTimeout(
      () => fail(new Error(`flowshot view ${dir} printed no URL within 60s`)),
      60_000,
    );

    let output = "";
    child.stdout?.on("data", (chunk: Buffer) => {
      output += chunk.toString();
      const url = /Viewer: (\S+)/.exec(output)?.[1];

      if (url === undefined) return;
      clearTimeout(timer);
      done({ url, child });
    });
    child.once("exit", (code) =>
      fail(new Error(`flowshot view exited with ${code ?? "a signal"} before serving`)),
    );
  });
};

export default async function globalSetup(): Promise<() => Promise<void>> {
  const site = await startFixtureSite();
  const work = await mkdtemp(join(tmpdir(), "flowshot-e2e-"));
  const crawlDir = join(work, "crawl");
  const crawl = runCli(["crawl", site.url, "-o", crawlDir]);
  crawl.stdout?.resume();
  const [empty] = await Promise.all([view(join(work, "empty")), finished(crawl)]);
  const full = await view(crawlDir);
  process.env["FLOWSHOT_E2E_URL"] = full.url;
  process.env["FLOWSHOT_E2E_EMPTY_URL"] = empty.url;
  process.env["FLOWSHOT_E2E_SITE_URL"] = site.url;

  return async () => {
    full.child.kill("SIGTERM");
    empty.child.kill("SIGTERM");
    await site.close();
    await rm(work, { recursive: true, force: true });
  };
}
