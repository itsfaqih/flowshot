import { spawn } from "node:child_process";
import { resolve } from "node:path";

const root = resolve(import.meta.dirname, "..");
const bin = resolve(root, "lean/.lake/build/bin/flowshot");
const dir = resolve(root, process.env["FLOWSHOT_DIR"] ?? "flowshot-output");

const api = spawn(bin, ["view", dir, "--port", "0"], {
  cwd: root,
  stdio: ["ignore", "pipe", "inherit"],
});

const apiUrl = await new Promise<string>((done, fail) => {
  const timer = setTimeout(
    () => fail(new Error("flowshot view printed no URL within 30s")),
    30_000,
  );

  let buf = "";

  api.stdout.on("data", (chunk: Buffer) => {
    buf += chunk.toString();
    const match = /Viewer: (\S+)/.exec(buf);

    if (match?.[1] === undefined) return;
    clearTimeout(timer);
    done(match[1]);
  });

  api.once("exit", (code) =>
    fail(new Error(`flowshot view exited with ${code ?? "a signal"} before serving`)),
  );
});

process.stdout.write(
  `flowshot (Lean 4) API for ${dir} at ${apiUrl}\nCrawl into it with: ./lean/.lake/build/bin/flowshot crawl <url> -o ${dir}\n`,
);

const viewer = spawn("vp", ["exec", "portless", "run", "vp", "dev"], {
  cwd: resolve(root, "apps/viewer"),
  env: { ...process.env, FLOWSHOT_API: apiUrl.replace(/\/$/, "") },
  stdio: "inherit",
  detached: true,
});

const stop = (): void => {
  api.kill("SIGTERM");

  if (viewer.pid !== undefined) process.kill(-viewer.pid, "SIGTERM");
};

process.once("SIGINT", stop);

process.once("SIGTERM", stop);

viewer.once("exit", (code) => {
  api.kill("SIGTERM");
  process.exit(code ?? 0);
});
