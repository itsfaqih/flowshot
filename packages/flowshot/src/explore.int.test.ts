import { createServer } from "node:http";
import { mkdir, mkdtemp, readFile, readdir, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { afterEach, describe, expect, test } from "vite-plus/test";
import { createExternalCliDriver, createRuneDesktopDriver } from "./driver.ts";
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

  test("skips inert/aria-hidden controls, distinguishes duplicate buttons, labeled radios, select options, and live status regions", async () => {
    const html = `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>Interactive</title>
<style>
  .sr-radio { position: absolute; width: 1px; height: 1px; opacity: 0; }
</style>
</head>
<body>
  <div aria-hidden="true" inert>
    <button type="button" id="dead-btn">Merge to main</button>
  </div>
  <main>
    <div role="radiogroup" aria-label="Mode">
      <label><input class="sr-radio" type="radio" name="mode" value="code" checked><span>Code</span></label>
      <input class="sr-radio" id="mode-nocode" type="radio" name="mode" value="nocode">
      <label for="mode-nocode">No Code</label>
    </div>
    <section id="card-a"><button type="button" id="merge-a">Merge to main</button><div id="res-a"></div></section>
    <section id="card-b"><button type="button" id="merge-b">Merge to main</button><div id="res-b"></div></section>
    <label>Plan <select id="plan"><option value="free" selected>Free</option><option value="pro">Pro</option></select></label>
    <div id="plan-detail"></div>
    <button type="button" id="download">Download</button>
    <p id="status" role="status"></p>
  </main>
  <script>
    document.getElementById('merge-a').addEventListener('click', () => {
      document.getElementById('res-a').innerHTML = '<article><h3>Merged A</h3></article>';
    });
    document.getElementById('merge-b').addEventListener('click', () => {
      document.getElementById('res-b').innerHTML = '<aside><h4>Merged B</h4><table><tr><td>Done</td></tr></table></aside>';
    });
    document.getElementById('plan').addEventListener('change', (e) => {
      document.getElementById('plan-detail').innerHTML = e.target.value === 'pro' ? '<section><p>Pro tier</p></section>' : '';
    });
    document.getElementById('download').addEventListener('click', () => {
      document.getElementById('status').textContent = 'Download unavailable';
    });
  </script>
</body>
</html>`;

    const server = createServer((_req, res) => {
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
      res.end(html);
    });

    const url = await listen(server, 0, "127.0.0.1");
    const outDir = await makeTempDir("flowshot-rich-web-");

    try {
      const { report } = await exploreSite({
        startUrl: url,
        outDir,
        maxDepth: 1,
        maxStates: 20,
        maxSteps: 20,
      });

      expect(report.errors).toEqual([]);
      expect(report.stats.discoveredStates).toBe(6);

      const actionTargets = report.transitions.map((tr) => tr.action.target);
      expect(actionTargets).toContain("button:Merge to main");
      expect(actionTargets).toContain("button:Merge to main#1");
      expect(actionTargets).toContain("radio:No Code");
      expect(actionTargets).toContain("button:Download");
      expect(actionTargets).toContain("select:Plan:pro");
    } finally {
      await closeServer(server);
    }
  });

  test("drives an Anomaly Rune desktop binary via createRuneDesktopDriver and atomic --script replays", async () => {
    const dir = await makeTempDir("flowshot-rune-int-");
    const outDir = join(dir, "out");
    const fakeRuneBin = join(dir, "fake-rune.mjs");

    const tinyPngBase64 =
      "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII=";

    await writeFile(
      fakeRuneBin,
      `#!${process.execPath}
import fs from "node:fs";
const args = process.argv.slice(2);
const flag = (k) => { const i = args.indexOf(k); return i === -1 ? undefined : args[i + 1]; };
const treePath = flag("--tree");
const snapPath = flag("--snap");
const scriptPath = flag("--script");
const events = scriptPath ? JSON.parse(fs.readFileSync(scriptPath, "utf8")) : [];
let view = "board";
for (const ev of events) {
  if (ev.type === "tap" && ev.key === "btn-open-settings") view = "settings";
  if (ev.type === "tap" && ev.key === "tab-logs") view = "settings-logs";
}
const elements = [
  { path: "root", role: "group", key: "hq-root-ready", rect: [0, 0, 1280, 800], opacity: 1 },
  { path: "root/btn-settings", role: "button", key: "btn-open-settings", label: "Settings", rect: [1100, 10, 90, 30], opacity: 1, focusable: true },
  { path: "root/btn-offscreen", role: "button", key: "btn-offscreen", label: "Offscreen", rect: [40, 2400, 90, 30], opacity: 1, focusable: true },
];
if (view === "board") {
  elements.push({ path: "root/tab", role: "region", key: "hq-board-tab-All", rect: [0, 50, 1280, 750], opacity: 1 });
} else if (view === "settings") {
  elements.push({ path: "root/modal", role: "dialog", key: "hq-settings-modal", rect: [200, 100, 800, 600], opacity: 1 });
  elements.push({ path: "root/modal/tab-logs", role: "tab", key: "tab-logs", label: "Logs", rect: [220, 120, 80, 30], opacity: 1, focusable: true });
} else if (view === "settings-logs") {
  elements.push({ path: "root/modal", role: "dialog", key: "hq-settings-modal", rect: [200, 100, 800, 600], opacity: 1 });
  elements.push({ path: "root/modal/logs", role: "region", key: "logs-pane", rect: [220, 160, 760, 500], opacity: 1 });
}
if (treePath) fs.writeFileSync(treePath, JSON.stringify({ viewport: [1280, 800], elements }));
if (snapPath) fs.writeFileSync(snapPath, Buffer.from("${tinyPngBase64}", "base64"));
`,
      { mode: 0o755 },
    );

    const driver = await createRuneDesktopDriver({
      binary: fakeRuneBin,
      scene: "board",
      theme: "dark",
      size: "1280x800",
    });

    try {
      const { report } = await exploreApp(driver, {
        outDir,
        maxDepth: 2,
        maxStates: 10,
        maxSteps: 10,
        targets: [
          {
            id: "scene:board",
            kind: "scene",
            pattern: "board",
            sourceFile: "desktop/src/scenes.rs",
          },
        ],
      });

      expect(report.errors).toEqual([]);
      expect(report.coverage.complete).toBe(true);
      expect(report.discovered.map((s) => s.location)).toEqual([
        "board/hq-board-tab-All",
        "board/hq-settings-modal",
        "board/hq-settings-modal",
      ]);
      expect(report.discovered[2]?.replayPath.map((a) => a.target)).toEqual([
        "btn-open-settings",
        "tab-logs",
      ]);
      expect(report.transitions.map((t) => t.action.target)).not.toContain("btn-offscreen");
    } finally {
      await driver.close();
    }
  });

  test("waits past async loading spinner redirects, isolates localStorage across BFS branches, skips menu-occluded buttons, and targets only fillable controls for seeded inputs", async () => {
    const landingHtml = `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>Loading</title></head>
<body>
  <div role="status">Loading</div>
  <script>
    setTimeout(() => { window.location.replace('/sign-in?return_to=%2Fcourses'); }, 700);
  </script>
</body>
</html>`;

    const signInHtml = `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>Sign in</title>
<style>
  body { margin: 0; font-family: sans-serif; }
  .sidebar { position: fixed; left: 0; top: 0; width: 200px; padding: 16px; }
  .sidebar button { display: block; width: 160px; height: 40px; margin-bottom: 8px; }
  .menu-popup { position: fixed; left: 0; top: 0; width: 220px; height: 140px; background: white; z-index: 20; }
  main { margin-left: 240px; padding: 16px; }
</style>
</head>
<body>
  <aside class="sidebar">
    <button type="button" id="theme-btn">Switch to dark</button>
    <button type="button" id="shortcuts-btn">Shortcuts</button>
    <button type="button" id="account-btn">Account</button>
    <div id="account-menu" class="menu-popup" role="menu" hidden>
      <button type="button" role="menuitem" id="item-profile">Your account</button>
    </div>
  </aside>
  <main>
    <h1>Sign in</h1>
    <form id="login-form">
      <label for="pw">Password</label>
      <input id="pw" name="password" type="password">
      <button type="button" aria-label="Show password" id="toggle-pw">Show</button>
      <button type="submit" id="submit-btn">Continue</button>
    </form>
    <div id="result"></div>
  </main>
  <script>
    const themeBtn = document.getElementById('theme-btn');
    const syncTheme = () => {
      const dark = localStorage.getItem('dark') === '1';
      themeBtn.textContent = dark ? 'Switch to light' : 'Switch to dark';
      themeBtn.setAttribute('aria-pressed', String(dark));
    };
    syncTheme();
    themeBtn.addEventListener('click', () => {
      localStorage.setItem('dark', localStorage.getItem('dark') === '1' ? '0' : '1');
      syncTheme();
    });
    document.getElementById('shortcuts-btn').addEventListener('click', () => {
      document.getElementById('result').innerHTML = '<section><h2>Shortcuts</h2></section>';
    });
    document.getElementById('account-btn').addEventListener('click', () => {
      document.getElementById('account-menu').hidden = false;
    });
    document.getElementById('item-profile').addEventListener('click', () => {
      document.getElementById('result').innerHTML = '<article><h2>Profile</h2></article>';
    });
    document.getElementById('login-form').addEventListener('submit', (e) => {
      e.preventDefault();
      const val = document.getElementById('pw').value;
      document.getElementById('result').innerHTML = val ? '<aside><h3>Signed in</h3></aside>' : '<p role="alert">Missing</p>';
    });
  </script>
</body>
</html>`;

    const server = createServer((req, res) => {
      const pathname = new URL(req.url ?? "/", "http://local").pathname;
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
      res.end(pathname === "/sign-in" ? signInHtml : landingHtml);
    });

    const url = await listen(server, 0, "127.0.0.1");
    const outDir = await makeTempDir("flowshot-spa-resilience-");

    try {
      const { report } = await exploreSite({
        startUrl: url,
        outDir,
        maxDepth: 2,
        maxStates: 20,
        maxSteps: 30,
        seed: {
          formValues: [{ match: "password", value: "s3cret" }],
          extraUrls: [],
          targets: [
            {
              id: "route:/sign-in",
              kind: "route",
              pattern: "/sign-in",
              sourceFile: "src/routes/_signin.sign-in.tsx",
            },
          ],
        },
      });

      // Zero errors: no timeout on menu-occluded Shortcuts/Switch to dark, no leaked localStorage, no Show password clash
      expect(report.errors).toEqual([]);
      // Settled past Loading spinner onto /sign-in?return_to and matched static /sign-in route
      expect(report.discovered[0]?.location).toBe("/sign-in?return_to");
      expect(report.coverage.complete).toBe(true);
      // Reached menuitem inside Account menu cleanly at depth 2
      const replayPaths = report.discovered.map((s) => s.replayPath.map((a) => a.name));
      expect(replayPaths).toContainEqual(["Account", "Your account"]);
      // Never tried to click occluded Shortcuts while Account menu was open

      const fromAccount = report.transitions.filter(
        (tr) =>
          tr.fromState === report.discovered.find((s) => s.replayPath[0]?.name === "Account")?.id,
      );

      expect(fromAccount.map((tr) => tr.action.name)).not.toContain("Shortcuts");
    } finally {
      await closeServer(server);
    }
  });

  test("surfaces initial HTTP 500 responses and click-triggered uncaught pageerror in qa-report errors", async () => {
    const server500 = createServer((_req, res) => {
      res.writeHead(500, { "content-type": "application/json" });
      res.end(JSON.stringify({ code: "internal", message: "boom" }));
    });

    const serverCrash = createServer((_req, res) => {
      res.writeHead(200, { "content-type": "text/html; charset=utf-8" });
      res.end(`<!doctype html><html><head><title>Crash</title></head><body>
        <button type="button" id="boom">Trigger crash</button>
        <script>
          document.getElementById('boom').addEventListener('click', () => {
            setTimeout(() => { throw new Error('Exploded on click'); }, 0);
          });
        </script>
      </body></html>`);
    });

    const url500 = await listen(server500, 0, "127.0.0.1");
    const urlCrash = await listen(serverCrash, 0, "127.0.0.1");
    const out500 = await makeTempDir("flowshot-500-");
    const outCrash = await makeTempDir("flowshot-crash-");

    try {
      const res500 = await exploreSite({
        startUrl: url500,
        outDir: out500,
        maxDepth: 1,
        maxStates: 5,
        maxSteps: 5,
      });

      expect(res500.report.stats.errors).toBeGreaterThanOrEqual(1);
      expect(res500.report.errors[0]?.message).toMatch(/HTTP 500/);

      const resCrash = await exploreSite({
        startUrl: urlCrash,
        outDir: outCrash,
        maxDepth: 1,
        maxStates: 5,
        maxSteps: 5,
      });

      expect(resCrash.report.stats.errors).toBe(1);
      expect(resCrash.report.errors[0]?.message).toMatch(/Uncaught pageerror: Exploded on click/);
    } finally {
      await closeServer(server500);
      await closeServer(serverCrash);
    }
  });
});
