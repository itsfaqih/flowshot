import { execFile } from "node:child_process";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import { afterAll, beforeAll, describe, expect, test } from "vite-plus/test";
import { crawlSite } from "./index.ts";
import { startFixtureSite, type FixtureSite } from "./testing/fixture-site.ts";

const run = promisify(execFile);
const binary = join(import.meta.dirname, "..", "node_modules", ".bin", "agent-browser");
const session = `flowshot-test-${process.pid}`;

let site: FixtureSite;
let outDir: string;

const agentBrowser = async (...args: readonly string[]): Promise<string> =>
  (await run(binary, ["--session", session, ...args])).stdout.trim();

beforeAll(async () => {
  site = await startFixtureSite();
  outDir = await mkdtemp(join(tmpdir(), "flowshot-attach-"));
  await agentBrowser("open", `${site.url}about`);
});

afterAll(async () => {
  await agentBrowser("close").catch(() => "");
  await site.close();
  await rm(outDir, { recursive: true, force: true });
});

describe("agent-browser attach", () => {
  test("crawls in the session's browser and leaves the session running on its page", async () => {
    const manifest = await crawlSite(
      { startUrl: site.url, outDir, maxPages: 3, states: false },
      { kind: "agent-browser", session, binary },
    );

    expect(manifest.stats.pagesVisited).toBe(3);
    expect(await agentBrowser("get", "url")).toBe(`${site.url}about`);
  });
});
