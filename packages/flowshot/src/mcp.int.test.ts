import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Client, InMemoryTransport, type CallToolResult } from "@modelcontextprotocol/client";
import { afterAll, beforeAll, describe, expect, test } from "vite-plus/test";
import { createMcpServer } from "./mcp.ts";
import { startFixtureSite, type FixtureSite } from "./testing/fixture-site.ts";

let site: FixtureSite;
let cwd: string;
let client: Client;
let closeServer: () => Promise<void>;

const call = async (
  name: string,
  args: Readonly<Record<string, string | number | boolean>>,
): Promise<CallToolResult> =>
  // SAFETY: flowshot's tools return CallToolResult content, never the legacy toolResult shape
  (await client.callTool({ name, arguments: args })) as CallToolResult;

const textOf = (result: CallToolResult): string =>
  result.content.flatMap((block) => (block.type === "text" ? [block.text] : [])).join("\n");

beforeAll(async () => {
  site = await startFixtureSite();
  cwd = await mkdtemp(join(tmpdir(), "flowshot-mcp-"));
  const created = createMcpServer(cwd);
  closeServer = created.close;
  const [clientSide, serverSide] = InMemoryTransport.createLinkedPair();
  await created.server.connect(serverSide);
  client = new Client({ name: "test", version: "0.0.0" });
  await client.connect(clientSide);
});

afterAll(async () => {
  await client.close();
  await closeServer();
  await site.close();
  await rm(cwd, { recursive: true, force: true });
});

describe("MCP server", () => {
  test("lists its four tools", async () => {
    const { tools } = await client.listTools();
    expect(tools.map((tool) => tool.name).toSorted()).toEqual([
      "crawl_site",
      "get_screen",
      "list_screens",
      "open_viewer",
    ]);
  });

  test("list_screens before any crawl tells the agent to crawl first", async () => {
    const result = await call("list_screens", { dir: "empty" });
    expect(result.isError).toBe(true);
    expect(textOf(result)).toContain("Call crawl_site first");
  });

  test("crawls, lists, returns a screenshot, and serves the viewer", async () => {
    const crawled = await call("crawl_site", { url: site.url, maxPages: 6, states: false });
    expect(textOf(crawled)).toMatch(/^\d+ screens from /);

    const listed = textOf(await call("list_screens", {}));
    const id = /^- (\S+) \/ /m.exec(listed)?.[1];
    expect(id).toBeDefined();

    const screen = await call("get_screen", { id: id ?? "" });
    expect(screen.content).toContainEqual(
      expect.objectContaining({ type: "image", mimeType: "image/png" }),
    );
    expect(textOf(screen)).toContain(site.url);

    const missing = await call("get_screen", { id: "nope" });
    expect(missing.isError).toBe(true);

    const viewerUrl = textOf(await call("open_viewer", {}));
    const response = await fetch(new URL("api/manifest", viewerUrl));
    expect(response.status).toBe(200);
    expect(textOf(await call("open_viewer", {}))).toBe(viewerUrl);
  });

  test("rejects a non-http start URL", async () => {
    const result = await call("crawl_site", { url: "file:///etc/passwd" });
    expect(result.isError).toBe(true);
  });
});
