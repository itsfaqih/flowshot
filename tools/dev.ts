import { spawn } from "node:child_process";
import { resolve } from "node:path";
import { defaultOutDir } from "../packages/flowshot/src/manifest.ts";
import { startViewer } from "../packages/flowshot/src/server.ts";

const root = resolve(import.meta.dirname, "..");
const dir = resolve(root, process.env["FLOWSHOT_DIR"] ?? defaultOutDir);
const api = await startViewer({ dir });

process.stdout.write(
  `flowshot API for ${dir} at ${api.url}\nCrawl into it with: vp node packages/flowshot/src/cli.ts crawl <url> -o ${dir}\n`,
);

const viewer = spawn("vp", ["exec", "portless", "run", "vp", "dev"], {
  cwd: resolve(root, "apps/viewer"),
  env: { ...process.env, FLOWSHOT_API: api.url.replace(/\/$/, "") },
  stdio: "inherit",
  detached: true,
});

// The viewer runs in its own process group so stopping this script also stops portless and vp dev beneath it.
const stop = (): void => {
  if (viewer.pid !== undefined) process.kill(-viewer.pid, "SIGTERM");
};

process.once("SIGINT", stop);

process.once("SIGTERM", stop);

viewer.once("exit", (code) => {
  void api.close().then(() => process.exit(code ?? 0));
});
