import { createServer } from "node:http";
import { mkdir, mkdtemp, readFile, readdir, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { afterEach, describe, expect, test } from "vite-plus/test";
import { createExternalCliDriver } from "./driver.ts";
import { QaReport, exploreApp } from "./explore.ts";
import { exploreSite } from "./index.ts";
import { closeServer, listen } from "./listen.ts";
import { Manifest } from "./manifest.ts";

const tempDirs: string[] = [];

const makeTempDir = async (prefix: string): Promise<string> => {
  const dir = await mkdtemp(join(tmpdir(), prefix));
  tempDirs.push(dir);

  return dir;
};

afterEach(async () => {
  await Promise.all(tempDirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })));
});

const startNestedAppServer = async (): Promise<{
  readonly url: string;
  readonly close: () => Promise<void>;
}> => {
  const homeHtml = `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>Home</title></head>
<body>
  <nav aria-label="Main">
    <a href="/">Home</a>
    <a href="/about">About</a>
    <a href="/logout">Log out</a>
  </nav>
  <main>
    <h1>Welcome</h1>
    <button type="button" id="open-settings">Open settings</button>
    <button type="button" id="danger-btn">Delete account</button>
    <dialog id="settings" aria-label="Settings">
      <h2>Settings</h2>
      <div role="tablist">
        <button type="button" role="tab" id="tab-general" aria-selected="true">General</button>
        <button type="button" role="tab" id="tab-security" aria-selected="false">Security</button>
      </div>
      <section id="panel-general"><p>General options</p></section>
      <section id="panel-security" hidden>
        <h3>Security</h3>
        <form id="sec-form"><label>Email <input type="email" name="email"></label></form>
        <table><tr><th>Key</th></tr><tr><td>SSH</td></tr></table>
      </section>
      <button type="button" id="close-settings">Close</button>
    </dialog>
  </main>
  <script>
    const dlg = document.getElementById('settings');
    document.getElementById('open-settings').addEventListener('click', () => dlg.showModal());
    document.getElementById('close-settings').addEventListener('click', () => dlg.close());
    document.getElementById('tab-security').addEventListener('click', () => {
      document.getElementById('tab-general').setAttribute('aria-selected', 'false');
      document.getElementById('tab-security').setAttribute('aria-selected', 'true');
      document.getElementById('panel-general').hidden = true;
      document.getElementById('panel-security').hidden = false;
    });
    document.getElementById('tab-general').addEventListener('click', () => {
      document.getElementById('tab-general').setAttribute('aria-selected', 'true');
      document.getElementById('tab-security').setAttribute('aria-selected', 'false');
      document.getElementById('panel-general').hidden = false;
      document.getElementById('panel-security').hidden = true;
    });
  </script>
</body>
</html>`;

  const aboutHtml = `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>About</title></head>
<body>
  <nav aria-label="Main"><a href="/">Home</a><a href="/about">About</a></nav>
  <main><h1>About Us</h1><p>Deterministic QA testing.</p></main>
</body>
</html>`;

  const server = createServer((req, res) => {
    const pathname = new URL(req.url ?? "/", "http://local").pathname;

    if (pathname === "/") {
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
      res.end(homeHtml);

      return;
    }

    if (pathname === "/about") {
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
      res.end(aboutHtml);

      return;
    }

    res.writeHead(404, { "content-type": "text/html; charset=utf-8" });
    res.end("<h1>Not Found</h1>");
  });

  const url = await listen(server, 0, "127.0.0.1");

  return { url, close: () => closeServer(server) };
};

describe("exploreApp (Lean 4 verified engine)", () => {
  test("discovers nested depth-2 web states deterministically and diffs against static source routes", async () => {
    const server = await startNestedAppServer();
    const sourceDir = await makeTempDir("flowshot-src-");
    const outDir1 = await makeTempDir("flowshot-explore-1-");
    const outDir2 = await makeTempDir("flowshot-explore-2-");

    await mkdir(join(sourceDir, "app/about"), { recursive: true });
    await mkdir(join(sourceDir, "app/billing"), { recursive: true });
    await writeFile(join(sourceDir, "app/page.tsx"), "export default function Home() {}");
    await writeFile(join(sourceDir, "app/about/page.tsx"), "export default function About() {}");
    await writeFile(
      join(sourceDir, "app/billing/page.tsx"),
      "export default function Billing() {}",
    );

    try {
      const run1 = await exploreSite({
        startUrl: server.url,
        outDir: outDir1,
        sourceDir,
        maxDepth: 2,
        maxStates: 20,
        maxSteps: 40,
      });

      const run2 = await exploreSite({
        startUrl: server.url,
        outDir: outDir2,
        sourceDir,
        maxDepth: 2,
        maxStates: 20,
        maxSteps: 40,
      });

      // Strictly deterministic across runs
      expect(run1.report.discovered).toEqual(run2.report.discovered);
      expect(run1.report.transitions).toEqual(run2.report.transitions);
      expect(run1.report.coverage.checklist).toEqual(run2.report.coverage.checklist);

      // Reached depth-2 nested state: Home -> Open settings -> Security
      const replayPaths = run1.report.discovered.map((state) =>
        state.replayPath.map((action) => action.name),
      );

      expect(replayPaths).toContainEqual([]);
      expect(replayPaths).toContainEqual(["About"]);
      expect(replayPaths).toContainEqual(["Open settings"]);
      expect(replayPaths).toContainEqual(["Open settings", "Security"]);

      // Destructive action never explored
      const allActionNames = run1.report.transitions.map((tr) => tr.action.name);
      expect(allActionNames).not.toContain("Delete account");
      expect(allActionNames).not.toContain("Log out");

      // Static source coverage diff catches unlinked /billing route
      expect(run1.report.coverage.complete).toBe(false);
      expect(run1.report.coverage.coveredTargets.map((t) => t.pattern)).toEqual(["/", "/about"]);
      expect(run1.report.coverage.uncoveredTargets.map((t) => t.pattern)).toEqual(["/billing"]);

      // Both manifest.json (viewer-compatible) and qa-report.json validate at boundary
      const manifestOnDisk = Manifest.parse(
        JSON.parse(await readFile(join(outDir1, "manifest.json"), "utf8")),
      );

      const reportOnDisk = QaReport.parse(
        JSON.parse(await readFile(join(outDir1, "qa-report.json"), "utf8")),
      );

      expect(manifestOnDisk.screens).toHaveLength(run1.report.discovered.length);
      expect(reportOnDisk.coverage.checklist).toHaveLength(run1.report.discovered.length);

      const pngs = await readdir(join(outDir1, "screens"));
      expect(pngs).toHaveLength(run1.report.discovered.length);
    } finally {
      await server.close();
    }
  });

  test("drives a multi-platform external CLI driver (mobile/desktop) through the same Lean 4 engine", async () => {
    const dir = await makeTempDir("flowshot-ext-");
    const outDir = join(dir, "out");
    const driverScript = join(dir, "mock-mobile-driver.mjs");

    // 1x1 transparent PNG
    const tinyPngBase64 =
      "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII=";

    await writeFile(
      driverScript,
      `import { createInterface } from "node:readline";
let screen = "home";
const screens = {
  home: {
    location: "/home",
    title: "Home",
    tree: [{ role: "main", children: [{ role: "heading", level: 1 }] }],
    actions: [
      { kind: "click", role: "button", name: "Sign out", target: "btn:signout" },
      { kind: "click", role: "button", name: "Profile", target: "btn:profile" }
    ]
  },
  profile: {
    location: "/profile",
    title: "Profile",
    tree: [{ role: "main", children: [{ role: "heading", level: 1 }, { role: "button" }] }],
    actions: [
      { kind: "click", role: "button", name: "Edit bio", target: "btn:edit-bio" },
      { kind: "click", role: "button", name: "Back", target: "btn:back" }
    ]
  },
  editBio: {
    location: "/profile/edit",
    title: "Edit Bio",
    tree: [{ role: "dialog", children: [{ role: "textbox" }] }],
    actions: [
      { kind: "click", role: "button", name: "Close", target: "btn:close" }
    ]
  }
};
const rl = createInterface({ input: process.stdin });
rl.on("line", (line) => {
  const req = JSON.parse(line);
  if (req.op === "reset") {
    screen = "home";
    process.stdout.write(JSON.stringify({ ok: true }) + "\\n");
  } else if (req.op === "snapshot") {
    process.stdout.write(JSON.stringify({ ok: true, ...screens[screen] }) + "\\n");
  } else if (req.op === "perform") {
    if (screen === "home" && req.action.name === "Profile") screen = "profile";
    else if (screen === "profile" && req.action.name === "Edit bio") screen = "editBio";
    else if (req.action.name === "Back" || req.action.name === "Close") screen = "home";
    process.stdout.write(JSON.stringify({ ok: true }) + "\\n");
  } else if (req.op === "screenshot") {
    process.stdout.write(JSON.stringify({ ok: true, pngBase64: "${tinyPngBase64}" }) + "\\n");
  } else if (req.op === "quit") {
    process.exit(0);
  }
});
`,
    );

    const driver = createExternalCliDriver({
      platform: "mobile",
      startTarget: "com.example.demo",
      command: process.execPath,
      args: [driverScript],
    });

    try {
      const { report } = await exploreApp(driver, {
        outDir,
        maxDepth: 3,
        maxStates: 10,
        maxSteps: 20,
        targets: [
          { id: "screen:/home", kind: "screen", pattern: "/home", sourceFile: "HomeScreen.swift" },
          {
            id: "screen:/profile",
            kind: "screen",
            pattern: "/profile",
            sourceFile: "ProfileScreen.swift",
          },
          {
            id: "screen:/profile/edit",
            kind: "screen",
            pattern: "/profile/edit",
            sourceFile: "EditBioSheet.swift",
          },
        ],
      });

      expect(report.platform).toBe("mobile");
      expect(report.coverage.complete).toBe(true);
      expect(report.coverage.uncoveredTargets).toEqual([]);
      expect(report.discovered.map((s) => s.location)).toEqual([
        "/home",
        "/profile",
        "/profile/edit",
      ]);
      expect(report.discovered[2]?.replayPath.map((a) => a.name)).toEqual(["Profile", "Edit bio"]);
      expect(report.transitions.map((t) => t.action.name)).not.toContain("Sign out");
    } finally {
      await driver.close();
    }
  });

  test("rejects cleanly when an external CLI driver binary does not exist", async () => {
    const driver = createExternalCliDriver({
      platform: "desktop",
      startTarget: "com.example.missing",
      command: "/nonexistent/flowshot-driver-binary",
    });

    try {
      await expect(driver.reset()).rejects.toThrow(/spawn error|exited unexpectedly/i);
    } finally {
      await driver.close();
    }
  });
});
