import { createReadStream } from "node:fs";
import { stat } from "node:fs/promises";
import { createServer, type IncomingMessage, type ServerResponse } from "node:http";
import { extname, join, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { readCodeGraphBundle } from "./code-link.ts";
import { type CodeGraphBundle } from "./codeflow-browser.ts";
import { closeServer, listen } from "./listen.ts";
import { readManifest } from "./manifest-file.ts";
import { screensDirName, shotsRoute, type Manifest } from "./manifest.ts";

export type ViewerOptions = {
  readonly dir: string;
  readonly port?: number | undefined;
  readonly host?: string | undefined;
  readonly assetsDir?: string | undefined;
};

export type Viewer = {
  readonly url: string;
  readonly close: () => Promise<void>;
};

const bundledAssetsDir = fileURLToPath(new URL("./viewer/", import.meta.url));

const contentTypes = new Map([
  [".html", "text/html; charset=utf-8"],
  [".js", "text/javascript; charset=utf-8"],
  [".css", "text/css; charset=utf-8"],
  [".svg", "image/svg+xml"],
  [".png", "image/png"],
  [".json", "application/json; charset=utf-8"],
  [".woff2", "font/woff2"],
]);

const sendJson = (
  res: ServerResponse,
  status: number,
  body: Manifest | CodeGraphBundle | { readonly error: string },
): void => {
  res.writeHead(status, {
    "content-type": "application/json; charset=utf-8",
    "cache-control": "no-store",
  });
  res.end(JSON.stringify(body));
};

const decode = (text: string): string | null => {
  try {
    return decodeURIComponent(text);
  } catch {
    return null;
  }
};

const resolveEncodedWithin = (root: string, relative: string): string | null => {
  const decoded = decode(relative);

  if (decoded === null) return null;
  const base = resolve(root);
  const target = resolve(base, `.${sep}${decoded}`);

  return target === base || target.startsWith(base + sep) ? target : null;
};

const isFile = async (path: string): Promise<boolean> => {
  try {
    return (await stat(path)).isFile();
  } catch {
    return false;
  }
};

const sendFile = (res: ServerResponse, path: string): void => {
  res.writeHead(200, {
    "content-type": contentTypes.get(extname(path)) ?? "application/octet-stream",
  });
  createReadStream(path).pipe(res);
};

export const startViewer = async (options: ViewerOptions): Promise<Viewer> => {
  const assets = options.assetsDir ?? bundledAssetsDir;

  const handle = async (req: IncomingMessage, res: ServerResponse): Promise<void> => {
    const path = new URL(req.url ?? "/", "http://viewer").pathname;

    if (req.method !== "GET" && req.method !== "HEAD")
      return sendJson(res, 405, { error: "Method not allowed" });

    if (path === "/api/manifest") {
      const read = await readManifest(options.dir);

      switch (read.kind) {
        case "ok":
          return sendJson(res, 200, read.manifest);
        case "missing":
          return sendJson(res, 404, {
            error: `${read.message} Run \`flowshot crawl <url>\` first.`,
          });
        case "invalid":
          return sendJson(res, 500, { error: read.message });
      }
    }

    if (path === "/api/code-graph") {
      const read = await readCodeGraphBundle(options.dir);

      switch (read.kind) {
        case "ok":
          return sendJson(res, 200, read.bundle);
        case "missing":
          return sendJson(res, 404, { error: read.message });
        case "invalid":
          return sendJson(res, 500, { error: read.message });
      }
    }

    if (path.startsWith(shotsRoute)) {
      const file = resolveEncodedWithin(
        join(options.dir, screensDirName),
        path.slice(shotsRoute.length),
      );

      if (file === null || !(await isFile(file)))
        return sendJson(res, 404, { error: "Screenshot not found" });

      return sendFile(res, file);
    }

    const asset = resolveEncodedWithin(assets, path.slice(1));

    if (asset !== null && (await isFile(asset))) return sendFile(res, asset);
    const index = join(assets, "index.html");

    if (await isFile(index)) return sendFile(res, index);

    return sendJson(res, 500, {
      error: `Viewer assets missing at ${assets}. Build the viewer first.`,
    });
  };

  const server = createServer((req, res) => {
    handle(req, res).catch((error: Error) => sendJson(res, 500, { error: error.message }));
  });

  const url = await listen(server, options.port ?? 0, options.host ?? "127.0.0.1");

  return { url, close: () => closeServer(server) };
};
