import { spawn } from "node:child_process";
import { resolve } from "node:path";
import { startViewer } from "../packages/flowshot/src/server.ts";

const root = resolve(import.meta.dirname, "..");
const dir = resolve(root, process.env["FLOWSHOT_DIR"] ?? "flowshot-output");
const api = await startViewer({ dir });

process.stdout.write(
  `flowshot API for ${dir} at ${api.url}\nCrawl into it with: vp node packages/flowshot/src/cli.ts crawl <url> -o ${dir}\n`,
);

const viewer = spawn("vp", ["exec", "portless", "run", "vp", "dev"], {
  cwd: resolve(root, "apps/viewer"),
  env: { ...process.env, FLOWSHOT_API: api.url.replace(/\/$/, "") },
  stdio: "inherit",
});

const stop = (): void => {
  viewer.kill("SIGTERM");
};

process.once("SIGINT", stop);

process.once("SIGTERM", stop);

viewer.once("exit", (code) => {
  void api.close().then(() => process.exit(code ?? 0));
});
