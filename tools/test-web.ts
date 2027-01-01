import { spawn } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { createHash } from "node:crypto";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { z } from "zod";

const root = resolve(import.meta.dirname, "..");

const bin = process.env["FLOWSHOT_BIN"] ?? resolve(root, "lean/.lake/build/bin/flowshot");

const QaReport = z.object({
  discovered: z.array(z.object({ id: z.string(), location: z.string(), title: z.string() })),
  transitions: z.array(
    z.object({
      fromState: z.string(),
      toState: z.string(),
      action: z.object({ kind: z.string(), name: z.string(), context: z.string().nullish() }),
    }),
  ),
  noEffect: z.array(z.string()).default([]),
  textOnlyChanges: z.array(z.string()).default([]),
  failedRequests: z.array(z.string()).default([]),
  markupOnlyChanges: z.array(z.string()).default([]),
  textVariants: z.array(z.string()).default([]),
  errors: z.array(z.string()),
  warnings: z.array(z.string()).default([]),
});

const Recording = z.object({ passed: z.boolean(), failedStep: z.string().nullish() });

const PersonaMatrix = z.object({
  passed: z.boolean(),
  findings: z.array(z.object({ kind: z.string(), personaId: z.string() })),
});

type Run = {
  readonly qa: z.infer<typeof QaReport>;
  readonly stdout: string;
  readonly out: string;
};

type Exit = { readonly code: number | null; readonly output: string };

const assert = (cond: boolean, msg: string): void => {
  if (!cond) throw new Error(msg);
};

const exec = (args: readonly string[]): Promise<Exit> =>
  new Promise((done, fail) => {
    const child = spawn(bin, [...args], { cwd: root, stdio: ["ignore", "pipe", "pipe"] });
    let output = "";
    child.stdout.on("data", (c: Buffer) => {
      output += c.toString();
    });
    child.stderr.on("data", (c: Buffer) => {
      output += c.toString();
    });
    child.on("error", fail);
    child.on("close", (code) => {
      done({ code, output });
    });
  });

const run = async (args: readonly string[]): Promise<string> => {
  const { code, output } = await exec(args);

  if (code === 0) return output;
  throw new Error(`flowshot ${args.join(" ")} exited ${code ?? "by signal"}:\n${output}`);
};

const gatePage = (style: string, script: string) => `<!doctype html><title>Gate</title>
<style>${style}</style>
<main><h1>Home</h1><div id="gate"><button id="enter">Enter</button></div>
<div id="app" hidden><a href="/a">Page A</a> <a href="/b">Page B</a></div></main>
<script>
document.getElementById("enter").onclick = () => {
  document.getElementById("gate").remove();
  document.getElementById("app").hidden = false;
};
${script}
</script>`;

const storyPage = `<!doctype html><title>Story</title><main><h1>Story</h1><button onclick="this.insertAdjacentHTML('afterend', '<ul><li>One</li></ul>')">Look</button></main><script>
if (location.search === "?open") history.replaceState(null, "", "/story");
else document.querySelector("main").inert = true;
</script>`;

const pages = new Map([
  [
    "/css-fade",
    gatePage("#enter{animation:f .3s 1200ms both}@keyframes f{from{opacity:0}to{opacity:1}}", ""),
  ],
  [
    "/timer-fade",
    gatePage(
      "#enter{opacity:0;transition:opacity .2s}#enter.on{opacity:1}",
      'setTimeout(() => document.getElementById("enter").classList.add("on"), 1500);',
    ),
  ],
  [
    "/transparent",
    '<!doctype html><title>Transparent</title><h1>Home</h1><a href="/a">Page A</a><button style="opacity:0">Ghost</button>',
  ],
  ["/a", "<!doctype html><title>A</title><h1>Page A</h1>"],
  ["/b", "<!doctype html><title>B</title><main><h1>Page B</h1><p>Text</p></main>"],
  // A file to save is not a screen.
  [
    "/download",
    '<!doctype html><title>Files</title><h1>Files</h1><a download href="/report.csv">Save</a> <a href="/a">Page A</a>',
  ],
  [
    "/deep",
    `<!doctype html><title>Deep</title><h1>Deep</h1>${"<div>".repeat(60)}<button onclick="this.replaceWith(document.createElement('nav'))">Open</button>${"</div>".repeat(60)}`,
  ],
  [
    "/wrapped",
    `<!doctype html><title>Wrapped</title><h1>Wrapped</h1><div style="pointer-events:none"><div style="display:contents"><button style="pointer-events:auto" onclick="this.insertAdjacentHTML('afterend','<ul><li>One</li></ul>')">Show list</button></div></div>`,
  ],
  [
    "/scroll",
    `<!doctype html><title>Scroll</title><h1>Top</h1><div style="height:4000px"></div><p id="end">End</p><script>
new IntersectionObserver((seen) => { if (seen.some((e) => e.isIntersecting) && !document.querySelector("a")) document.body.insertAdjacentHTML("beforeend", '<a href="/a">Page A</a>'); }).observe(document.getElementById("end"));
</script>`,
  ],
  [
    "/many-buttons",
    `<!doctype html><title>Many</title><h1>Many</h1>${Array.from({ length: 20 }, (_, n) => `<button onclick="document.title='Many ${n}'">Button ${"abcdefghijklmnopqrst"[n] ?? ""}</button>`).join("")}<a href="/a">Page A</a> <a href="/b">Page B</a>`,
  ],
  [
    "/environment",
    `<!doctype html><title>x</title><h1>Environment</h1><script>
const is = (q) => matchMedia(q).matches;
document.title = [innerWidth + "x" + innerHeight, is("(prefers-color-scheme: dark)") ? "dark" : "light", is("(prefers-reduced-motion: reduce)") ? "reduced" : "motion", window.seeded ?? "no script", localStorage.getItem("token") ?? "no state"].join(" ");
</script>`,
  ],
  [
    "/counter",
    `<!doctype html><title>Counter</title><h1>Counter</h1><p id="n">0</p><button onclick="n.textContent = +n.textContent + 1">Increase</button><button>Broken</button><button onclick="art.setAttribute('class', 'grown')">Grow</button><svg aria-hidden="true"><rect id="art" width="9" height="9"/></svg>`,
  ],
  [
    "/copy",
    // The label is back before the slow request lets the page rest
    `<!doctype html><title>Copy</title><h1>Share</h1><button onclick="fetch('/slow-answer'); said.textContent = 'Copied'; setTimeout(() => { said.textContent = ''; }, 600)">Copy</button><button>Broken</button><p id="said"></p>`,
  ],
  [
    "/twins",
    `<!doctype html><title>Twins</title><h1>Plans</h1><section><h2>Free</h2><button onclick="this.after(document.createElement('hr'))">Choose</button></section><section><h2>Pro</h2><button onclick="this.after(document.createElement('nav'))">Choose</button></section>`,
  ],
  [
    "/database",
    `<!doctype html><title>Notes</title><main id="m"></main><script>
let db;
const draw = () => { db.transaction("s").objectStore("s").get("made").onsuccess = (e) => { m.innerHTML = e.target.result ? "<h1>Made</h1><button>Edit</button>" : '<h1>Pick</h1><button onclick="pick(1)">Alpha</button><button onclick="pick(2)">Beta</button>'; }; };
const pick = (n) => { const t = db.transaction("s", "readwrite"); t.objectStore("s").put(n, "made"); t.oncomplete = draw; };
const open = indexedDB.open("app", 1);
open.onupgradeneeded = () => open.result.createObjectStore("s");
open.onsuccess = () => { db = open.result; draw(); };
</script>`,
  ],
  [
    "/hash",
    `<!doctype html><title>Hash</title><h1>Hash</h1><button onclick="this.replaceWith(Object.assign(document.createElement('button'), { textContent: 'Second', onclick() { this.replaceWith(document.createElement('nav')); } }))">First</button><button onclick="document.body.insertAdjacentHTML('beforeend', '<dialog open>Help</dialog>')">Other</button>`,
  ],
  [
    "/below",
    `<!doctype html><title>Below</title><h1>Below</h1><nav inert><button onclick="this.after(document.createElement('main'))">Top</button></nav><div style="height:2500px"></div><button>Broken</button><button onclick="this.before(document.createElement('table'))">Add</button><script>
addEventListener("scroll", () => { document.querySelector("nav").inert = scrollY < 300; });
</script>`,
  ],
  [
    "/fade-below",
    `<!doctype html><title>Fade below</title><h1>Fade below</h1><button id="low" style="opacity:0">Low</button><div style="height:2500px"></div><script>
addEventListener("scroll", () => { document.getElementById("low").style.opacity = 1; });
</script>`,
  ],
  [
    "/swap",
    `<!doctype html><title>Swap</title><h1>Swap</h1><button onclick="this.textContent = this.textContent === 'Add' ? 'Remove' : 'Add'">Add</button>`,
  ],
  [
    "/svg",
    `<!doctype html><title>Map</title><h1>Map</h1><svg width="100" height="100"><g role="button" aria-label="Region" tabindex="0"><rect width="90" height="90"/></g></svg><script>
document.querySelector("g").addEventListener("click", () => document.body.insertAdjacentHTML("beforeend", "<dialog open>Region</dialog>"));
</script>`,
  ],
  ["/cookie", '<!doctype html><title>Cookie</title><h1>Cookie</h1><a href="/use-cookie">Use</a>'],
  [
    "/use-cookie",
    `<!doctype html><title>Use</title><h1>Use</h1><script>
fetch("/session/check").then((r) => r.text()).then((t) => document.body.insertAdjacentHTML("beforeend", t === "yes" ? "<nav>Signed in</nav>" : "<form><button>Sign in</button></form>"));
</script>`,
  ],
  [
    "/slow",
    `<!doctype html><title>Slow</title><div id="root"></div><script>
setTimeout(() => { document.getElementById("root").innerHTML = '<h1>Ready</h1><a href="/a">Page A</a>'; }, 3000);
</script>`,
  ],
  [
    "/shell",
    `<!doctype html><title>Shell</title><nav><a href="/b">Page B</a></nav><main><h1>Shell</h1><a href="/a">Page A</a><button onclick="this.after(document.createElement('hr'))">Delete all</button></main>`,
  ],
  [
    "/canvas",
    `<!doctype html><title>Canvas</title><canvas width="300" height="200"></canvas><script>
let screen = "menu";
window.__flowshotState = () => screen;
window.__flowshotControls = () => screen === "menu" ? [{ name: "Play", press() { screen = "level"; } }] : [{ name: "Quit", press() { screen = "menu"; } }];
</script>`,
  ],
  [
    "/form",
    `<!doctype html><title>Form</title><h1>Form</h1><label>Email <input></label><button onclick="document.title = document.querySelector('input').value + ' ' + navigator.onLine">Save</button><a href="/a" target="_blank">Page A</a>`,
  ],
  [
    "/login",
    `<!doctype html><title>Login</title><form><h1>Login</h1><label>Email <input name="email"></label><label>Password <input type="password" name="password"></label><button>Sign in</button></form><p id="error"></p><script>
document.querySelector("form").onsubmit = (e) => { e.preventDefault(); const f = new FormData(e.target); if (f.get("password") === "right") { document.cookie = "user=1"; location.href = "/account#/home"; } else document.getElementById("error").textContent = "Wrong password"; };
</script>`,
  ],
  [
    "/slow-exit",
    `<!doctype html><title>Invoices</title><h1>Invoices</h1><button onclick="fetch('/slow-answer').then(() => { location.href = '/portal'; })">Open portal</button>`,
  ],
  [
    "/socket",
    `<!doctype html><title>Socket</title><h1>Socket</h1><script>
const socket = new WebSocket("ws://127.0.0.1:9/");
document.title = [WebSocket.OPEN, WebSocket.CLOSED, EventSource.OPEN, socket instanceof WebSocket, Object.hasOwn(socket, "send")].join();
</script>`,
  ],
  [
    "/chat",
    `<!doctype html><title>Chat</title><h1>Chat</h1><button onclick="socket.send('hello there')">Say hello</button><script>
const socket = new WebSocket("ws://" + location.host + "/talk");
socket.onmessage = (m) => document.body.insertAdjacentHTML("beforeend", "<nav>" + m.data + "</nav>");
</script>`,
  ],
  [
    "/offline-copy",
    `<!doctype html><title>Offline copy</title><main id="m"></main><script>
const keep = () => caches.open("copy").then(() => location.reload());
caches.has("copy").then((kept) => { m.innerHTML = kept ? "<h1>Kept</h1><nav>Ready offline</nav>" : '<h1>Empty</h1><button onclick="keep()">Keep small</button><button onclick="keep()">Keep large</button>'; });
</script>`,
  ],
  [
    "/poll",
    `<!doctype html><title>Poll</title><h1>Poll</h1><button onclick="fetch('/slow-answer').then(() => { location.href = '/portal'; })">Open portal</button><script>fetch("/never");</script>`,
  ],
  // Opened by its link it shows its content and shortens its address; opened by the short one, a gate
  ["/gate-home", '<!doctype html><title>Home</title><h1>Home</h1><a href="/story?open">Story</a>'],
  ["/story?open", storyPage],
  ["/story", storyPage],
  [
    "/focus",
    `<!doctype html><title>Focus</title><h1>Focus</h1><button onclick="document.title = document.hasFocus() ? 'focused' : 'not focused'; this.insertAdjacentHTML('afterend', '<ul><li>One</li></ul>')">Look</button>`,
  ],
  [
    "/refused",
    `<!doctype html><title>Refused</title><h1>Refused</h1><button onclick="fetch('/missing?x=1')">Pay</button>`,
  ],
  [
    "/worker",
    `<!doctype html><title>Worker</title><h1>Worker</h1><p id="n"></p><script>
for (const type of ["classic", "module"]) new Worker("/worker.js?" + type, { type }).onmessage = (m) => { n.textContent += m.data; };
</script>`,
  ],
  [
    "/prices",
    `<!doctype html><title>Prices</title><h1>Prices</h1><button onclick="pay(6)">Small</button><button onclick="pay(39)">Large</button><script>
const pay = (n) => { document.body.innerHTML = "<h1>Checkout</h1><p>Total $" + n + "</p><button>Pay $" + n + "</button>"; };
</script>`,
  ],
  ["/account", "<!doctype html><title>Account</title><h1>Your account</h1><nav>Menu</nav>"],
]);

let savedOnServer = 0;
let galleryFilled = false;
let sessionGiven = false;

const server = createServer((req, res) => {
  const path = req.url ?? "/";

  // An application that keeps its data on the server
  if (path === "/reset-server" || path === "/save-on-server") {
    savedOnServer = path === "/reset-server" ? 0 : savedOnServer + 1;
    res.writeHead(204).end();

    return;
  }

  // A start page that is gone for good once something was created
  if (path === "/fill-gallery" || path === "/empty-gallery") {
    galleryFilled = path === "/fill-gallery";
    res.writeHead(204).end();

    return;
  }

  if (path === "/gallery") {
    res.writeHead(200, { "content-type": "text/html" });
    res.end(
      galleryFilled
        ? "<!doctype html><title>Gallery</title><h1>One drawing</h1>"
        : `<!doctype html><title>Gallery</title><h1>Empty</h1><button onclick="fetch('/fill-gallery').then(() => location.reload())">Create</button><button>Import</button>`,
    );

    return;
  }

  if (path === "/server-data") {
    res.writeHead(200, { "content-type": "text/html" });
    res.end(
      `<!doctype html><title>Server data</title><h1>Saved</h1><ul>${"<li>Row</li>".repeat(Math.min(savedOnServer, 1))}</ul>${savedOnServer > 1 ? "<table><tr><td>Too many</td></tr></table>" : ""}<button onclick="fetch('/save-on-server').then(() => location.reload())">Save</button><button onclick="document.querySelector('dialog') ?? document.body.insertAdjacentHTML('beforeend', '<dialog open>Help</dialog>')">Help</button>`,
    );

    return;
  }

  if (path === "/session/check") {
    res.writeHead(200, { "content-type": "text/plain" });
    res.end(/session=1/.test(req.headers.cookie ?? "") ? "yes" : "no");

    return;
  }

  // Like a login: the cookie is given once, so flowshot has to keep it
  if (path === "/cookie" && !sessionGiven) {
    sessionGiven = true;
    res.setHeader("set-cookie", "session=1; Path=/session; HttpOnly");
  }

  if (path === "/slow-answer" || path === "/portal") {
    setTimeout(
      () => {
        res.writeHead(200, { "content-type": "text/html" });
        res.end("<!doctype html><title>Portal</title><h1>Portal</h1><a href='/a'>Page A</a>");
      },
      path === "/portal" ? 1500 : 5000,
    );

    return;
  }

  if (path.startsWith("/worker.js")) {
    res.writeHead(200, { "content-type": "text/javascript" });
    res.end('postMessage("ready ");');

    return;
  }

  // An answer that never comes, like a long poll
  if (path === "/never") return;

  const page = pages.get(path);
  res.writeHead(page === undefined ? 404 : 200, { "content-type": "text/html" });
  res.end(page ?? "missing");
});

// A chat server: it takes the handshake and says "welcome" once the page has sent something
server.on("upgrade", (req, socket) => {
  const key = `${req.headers["sec-websocket-key"] ?? ""}258EAFA5-E914-47DA-95CA-C5AB0DC85B11`;
  const accept = createHash("sha1").update(key).digest("base64");
  const head = "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n";
  socket.write(`${head}Sec-WebSocket-Accept: ${accept}\r\n\r\n`);
  socket.on("error", () => socket.destroy());
  socket.once("data", () => socket.write(Buffer.from([0x81, 7, ...Buffer.from("welcome")])));
});

const tmp = mkdtempSync(join(tmpdir(), "flowshot-web-"));

const urlOf = (path: string): string => {
  const address = z.object({ port: z.number() }).parse(server.address());

  return `http://127.0.0.1:${address.port}${path}`;
};

let runs = 0;
const newDir = (): string => join(tmp, `run-${(runs += 1)}`);

const tempFile = (name: string, content: string): string => {
  const file = join(tmp, name);
  writeFileSync(file, content);

  return file;
};

const webRun = async (command: string, path: string, flags: readonly string[]): Promise<Run> => {
  const out = newDir();
  const stdout = await run([command, urlOf(path), "-o", out, ...flags]);

  return {
    qa: QaReport.parse(JSON.parse(readFileSync(join(out, "qa-report.json"), "utf8"))),
    stdout,
    out,
  };
};

const explore = (path: string, ...flags: string[]): Promise<Run> => webRun("explore", path, flags);
const crawl = (path: string, ...flags: string[]): Promise<Run> => webRun("crawl", path, flags);

const record = async (path: string, steps: readonly object[], ...flags: string[]) => {
  const file = tempFile(`steps-${(runs += 1)}.json`, JSON.stringify(steps));
  const args = ["record", urlOf(path), "-o", newDir(), "--steps", file, "--no-video", ...flags];
  const exit = await exec([...args, "--no-filmstrip"]);
  const wrote = exit.output.startsWith("{");

  return { ...exit, result: wrote ? Recording.parse(JSON.parse(exit.output)) : undefined };
};

const locations = ({ qa }: Run): string => qa.discovered.map((s) => s.location).join();

const personas = async (password: string, expectation: { readonly expectLocation?: string }) => {
  const persona = {
    id: "member",
    startTarget: urlOf("/account"),
    loginSteps: [
      { kind: "navigate", target: urlOf("/login") },
      { kind: "fill", name: "Email", value: "qa@example.test" },
      { kind: "fill", name: "Password", value: password },
      { kind: "click", role: "button", name: "Sign in" },
    ],
    ...expectation,
  };

  const file = tempFile(`personas-${(runs += 1)}.json`, JSON.stringify([persona]));
  const { output } = await exec(["personas", urlOf("/account"), "--file", file, "-o", newDir()]);

  return PersonaMatrix.parse(JSON.parse(output.slice(output.indexOf("\n{") + 1)));
};

const cases: readonly (readonly [string, () => Promise<void>])[] = [
  [
    "explores the screens behind a button with a delayed CSS fade",
    async () => {
      const fade = await explore("/css-fade");
      assert(locations(fade) === "/css-fade,/css-fade,/a,/b", fade.stdout);
      assert(fade.qa.errors.length === 0 && fade.qa.warnings.length === 0, fade.stdout);
      assert(fade.stdout.includes("web · COMPLETE\n"), fade.stdout);
    },
  ],
  [
    "explores the screens behind a button that a timer fades in",
    async () => {
      const fade = await explore("/timer-fade");
      assert(locations(fade) === "/timer-fade,/timer-fade,/a,/b", fade.stdout);
      assert(fade.qa.errors.length === 0, fade.stdout);
    },
  ],
  [
    "reports a control that stays transparent",
    async () => {
      const ghost = await explore("/transparent");
      assert(ghost.qa.warnings.length === 1, ghost.stdout);
      assert((ghost.qa.warnings[0] ?? "").includes("button:Ghost"), ghost.stdout);
      assert(ghost.stdout.includes("COMPLETE with 1 warning(s)"), ghost.stdout);
    },
  ],
  [
    "leaves a download link out of the map",
    async () => {
      const files = await explore("/download");
      assert(locations(files) === "/download,/a", files.stdout);
      assert(files.qa.errors.length === 0, files.stdout);
    },
  ],
  [
    "finds a button deep in the page and behind wrappers that ignore the pointer",
    async () => {
      for (const path of ["/deep", "/wrapped"]) {
        const found = await explore(path);
        assert(found.qa.discovered.length === 2, found.stdout);
      }
    },
  ],
  [
    "scrolls down to find what appears there",
    async () => {
      const scrolled = await explore("/scroll");
      assert(locations(scrolled).endsWith("/a"), scrolled.stdout);
    },
  ],
  [
    "crawls the pages before it presses buttons, and the links behind a button",
    async () => {
      const many = await crawl("/many-buttons", "--max-steps", "6");
      assert(locations(many).includes("/a") && locations(many).includes("/b"), many.stdout);
      const gate = await crawl("/css-fade");
      assert(locations(gate).includes("/a") && locations(gate).includes("/b"), gate.stdout);
    },
  ],
  [
    "opens the page with the size, theme, motion, script and storage it is given",
    async () => {
      const plain = await explore("/environment");
      const title = plain.qa.discovered[0]?.title ?? "";
      assert(title.startsWith("1280x800 "), title);
      assert(title.endsWith(" motion no script no state"), title);

      const state = {
        cookies: [],
        origins: [{ origin: urlOf(""), localStorage: [{ name: "token", value: "abc" }] }],
      };

      const given = await explore(
        "/environment",
        "--size",
        "390x844",
        "--theme",
        "dark",
        "--reduced-motion",
        "--init-script",
        tempFile("init.js", "window.seeded = 'seeded';"),
        "--storage-state",
        tempFile("state.json", JSON.stringify(state)),
      );

      const givenTitle = given.qa.discovered[0]?.title ?? "";
      assert(givenTitle === "390x844 dark reduced seeded abc", givenTitle);

      const wrong = await exec(["explore", urlOf("/a"), "-o", newDir(), "--theme", "blue"]);
      assert(wrong.code !== 0 && wrong.output.includes("light"), wrong.output);
    },
  ],
  [
    "lists presses that do nothing apart from presses that change only text",
    async () => {
      const counter = await explore("/counter");
      assert(counter.qa.noEffect.join().includes("Broken"), counter.qa.noEffect.join());
      assert(!counter.qa.noEffect.join().includes("Increase"), counter.qa.noEffect.join());
      const markupOnly = counter.qa.markupOnlyChanges.join();
      assert(markupOnly.includes("Grow"), markupOnly);
      const textOnly = counter.qa.textOnlyChanges.join();
      assert(textOnly.includes("Increase"), textOnly);
    },
  ],
  [
    "reports a message that came and went while the page settled",
    async () => {
      const copy = await explore("/copy");
      const textOnly = copy.qa.textOnlyChanges.join();
      assert(textOnly.includes('"Copy"] showed for a moment: Copied'), copy.stdout + textOnly);
      assert(copy.qa.noEffect.join().includes("Broken"), copy.qa.noEffect.join());
    },
  ],
  [
    "leaves the page's own view of its sockets as it was",
    async () => {
      const socket = await explore("/socket");
      assert(socket.qa.discovered[0]?.title === "1,3,1,true,false", socket.stdout);
    },
  ],
  [
    "tells what a press did apart from what scrolling to it did",
    async () => {
      const below = await explore("/below", "--max-depth", "1");
      assert(below.qa.noEffect.join().includes("Broken"), below.stdout);
      assert(!below.qa.noEffect.join().includes("Add"), below.stdout);
      const fade = await explore("/fade-below");
      assert(fade.qa.warnings.length === 0, fade.qa.warnings.join());
    },
  ],
  [
    "keeps what a page and its server say over a socket",
    async () => {
      const chat = await explore("/chat", "--max-steps", "1");
      const network = readFileSync(join(chat.out, "trace/network.jsonl"), "utf8");
      assert(network.includes(">> hello there") && network.includes("<< welcome"), network);
    },
  ],
  [
    "starts every replay without the caches that earlier presses filled",
    async () => {
      const copy = await explore("/offline-copy");
      assert(copy.qa.errors.length === 0, copy.qa.errors.join());
      assert(copy.qa.transitions.length === 2, copy.stdout);
    },
  ],
  [
    "still waits for a slow press on a page with a request that never ends",
    async () => {
      const poll = await explore("/poll");
      assert(locations(poll) === "/poll,/portal,/a", poll.stdout);
      assert(poll.qa.warnings.join().includes("/never"), poll.qa.warnings.join());
    },
  ],
  [
    "opens a page again by the address that led to it",
    async () => {
      const story = await crawl("/gate-home");
      assert(story.qa.errors.length === 0, story.qa.errors.join());
      assert(story.qa.discovered.length === 3, story.stdout);
    },
  ],
  [
    "gives the page the keyboard focus, as a person who uses it would",
    async () => {
      const focus = await explore("/focus");
      assert(focus.qa.discovered[1]?.title === "focused", focus.stdout);
    },
  ],
  [
    "names a request that the server refused and the press it came after",
    async () => {
      const refused = await explore("/refused");
      const [request = ""] = refused.qa.failedRequests;
      assert(request.includes("/missing answered 404 (after ") && request.includes("Pay"), request);
      assert(refused.qa.failedRequests.length === 1, refused.qa.failedRequests.join());
    },
  ],
  [
    "does not wait for a worker's script that has long been loaded",
    async () => {
      const worker = await explore("/worker");
      assert(worker.qa.warnings.length === 0, worker.qa.warnings.join());
    },
  ],
  [
    "waits after a recorded press until the page it opens is there",
    async () => {
      const steps = [
        { kind: "click", name: "Open portal" },
        { kind: "click", role: "link", name: "Page A" },
      ];

      const slow = await record("/slow-exit", steps);
      assert(slow.result?.passed === true, slow.output);
    },
  ],
  [
    "waits for the next page when a press leaves slowly",
    async () => {
      const exit = await explore("/slow-exit");
      assert(locations(exit) === "/slow-exit,/portal,/a", exit.stdout);
    },
  ],
  [
    "lists presses that reach a known state with other words on it",
    async () => {
      const prices = await explore("/prices");
      assert(prices.qa.discovered.length === 2, prices.stdout);
      const variants = prices.qa.textVariants.join();
      assert(variants.includes("$39") || variants.includes("$6"), variants);
    },
  ],
  [
    "tells two buttons with one name apart by their heading",
    async () => {
      const twins = await explore("/twins", "--max-depth", "1");
      const contexts = twins.qa.transitions.map((t) => t.action.context).join();
      assert(contexts === "Free,Pro", contexts);
    },
  ],
  [
    "starts every replay with the stored data of the first load",
    async () => {
      const notes = await explore("/database");
      assert(notes.qa.discovered.length === 2, notes.stdout);
      const first = notes.qa.discovered[0]?.id;
      const picks = notes.qa.transitions.filter((t) => t.fromState === first);
      assert(picks.length === 2 && picks.every((t) => t.toState !== first), notes.stdout);
      assert(notes.qa.errors.length === 0, notes.stdout);
    },
  ],
  [
    "runs the reset command before every replay",
    async () => {
      savedOnServer = 0;

      const reset = await explore(
        "/server-data",
        "--max-depth",
        "3",
        "--max-steps",
        "12",
        "--reset-cmd",
        `curl -fsS ${urlOf("/reset-server")}`,
      );

      const first = reset.qa.transitions.filter((t) => t.fromState === reset.qa.discovered[0]?.id);
      assert(first.length === 2, reset.stdout);

      const bad = await exec([
        "explore",
        urlOf("/server-data"),
        "-o",
        newDir(),
        "--reset-cmd",
        "exit 3",
      ]);

      assert(bad.code !== 0 && bad.output.includes("exited 3"), bad.output);
    },
  ],
  [
    "suggests the reset command when saved data removed a control",
    async () => {
      const gone = await explore("/gallery");
      assert(gone.qa.warnings.join().includes("--reset-cmd"), gone.stdout);
      const reset = `curl -fsS ${urlOf("/empty-gallery")}`;
      const kept = await explore("/gallery", "--reset-cmd", reset);
      assert(kept.qa.errors.length === 0 && kept.qa.warnings.length === 0, kept.stdout);
    },
  ],
  [
    "loads a page with a hash in its address afresh for every replay",
    async () => {
      const hash = await explore("/hash#/start", "--max-depth", "2");

      const fromStart = hash.qa.transitions.filter(
        (t) => t.fromState === hash.qa.discovered[0]?.id,
      );

      assert(hash.qa.errors.length === 0 && fromStart.length === 2, hash.stdout);
      assert(hash.qa.discovered.length >= 4, hash.stdout);
    },
  ],
  [
    "sees a button that turned into another one as a new state",
    async () => {
      const swap = await explore("/swap");
      assert(swap.qa.discovered.length === 2, swap.stdout);
    },
  ],
  [
    "presses a button drawn in SVG and controls that a canvas declares",
    async () => {
      const svg = await explore("/svg");
      assert(svg.qa.discovered.length === 2 && svg.qa.errors.length === 0, svg.stdout);
      const canvas = await explore("/canvas");
      assert(canvas.qa.discovered.length === 2, canvas.stdout);
      assert(canvas.qa.transitions.length === 2, canvas.stdout);
    },
  ],
  [
    "keeps the cookies of the first load that have a path",
    async () => {
      const cookie = await explore("/cookie");
      const actions = cookie.qa.transitions.map((t) => t.action.name).join();
      assert(cookie.qa.errors.length === 0, cookie.qa.errors.join());
      assert(locations(cookie) === "/cookie,/use-cookie" && actions === "Use", cookie.stdout);
    },
  ],
  [
    "waits for a page that is blank at first, and fails when a page does not open",
    async () => {
      const slow = await explore("/slow");
      assert(locations(slow) === "/slow,/a", slow.stdout);
      const closed = await exec(["explore", "http://127.0.0.1:9/", "-o", newDir()]);
      assert(closed.code !== 0 && closed.output.includes("127.0.0.1:9"), closed.output);
    },
  ],
  [
    "leaves alone what it is told to leave alone",
    async () => {
      const named = await explore("/shell", "--exclude", "Page B");
      assert(locations(named) === "/shell,/a", named.stdout);
      const region = await explore("/shell", "--exclude-within", "nav");
      assert(locations(region) === "/shell,/a", region.stdout);
    },
  ],
  [
    "records written steps, follows links, and fails at the first step that fails",
    async () => {
      const good = await record("/form", [
        { kind: "fill", name: "Email", value: "qa@example.test" },
        { kind: "offline" },
        { kind: "click", name: "Save" },
        { kind: "online" },
        { kind: "reload" },
        { kind: "click", role: "link", name: "Page A" },
      ]);

      assert(good.code === 0 && good.result?.passed === true, good.output);

      const bad = await record("/form", [{ kind: "click", name: "Missing" }, { kind: "reload" }]);
      assert(bad.code === 1 && bad.result?.passed === false, bad.output);
      assert((bad.result?.failedStep ?? "").includes("Missing"), bad.output);

      const vague = await record("/form", [{ kind: "click" }]);
      assert(vague.code !== 0 && vague.output.includes("click"), vague.output);
    },
  ],
  [
    "reports a login that did not work",
    async () => {
      const right = await personas("right", { expectLocation: "/account" });
      assert(right.passed && right.findings.length === 0, JSON.stringify(right));
      const hashed = await personas("right", { expectLocation: "/account#/home" });
      assert(hashed.passed, JSON.stringify(hashed));
      const wrong = await personas("wrong", {});
      assert(wrong.findings.map((f) => f.kind).join() === "auth_error", JSON.stringify(wrong));
      assert(!wrong.passed, JSON.stringify(wrong));
    },
  ],
];

await new Promise<void>((done) => server.listen(0, "127.0.0.1", done));

// A few at a time: every case starts its own Chrome. Words on the command line pick the cases, and
// `1/2` and `2/2` each run half of them.
const words = process.argv.slice(2).filter((word) => !/^\d\/\d$/.test(word));

const [part = 1, parts = 1] = (process.argv.find((word) => /^\d\/\d$/.test(word)) ?? "1/1")
  .split("/")
  .map(Number);

const queue = cases.filter(
  ([name], n) => n % parts === part - 1 && words.every((word) => name.includes(word)),
);

if (queue.length === 0) {
  server.close();
  throw new Error(`no case has all of these words in its name: ${words.join(", ")}`);
}

let failed = 0;

const worker = async (): Promise<void> => {
  for (let next = queue.shift(); next !== undefined; next = queue.shift()) {
    const [name, check] = next;
    const start = performance.now();
    const took = (): string => `${((performance.now() - start) / 1000).toFixed(1)} s`;

    try {
      await check();
      process.stdout.write(`ok   ${name} (${took()})\n`);
    } catch (error) {
      failed += 1;
      process.stdout.write(`FAIL ${name}\n${String(error)}\n`);
    }
  }
};

try {
  await Promise.all([worker(), worker(), worker(), worker()]);
} finally {
  server.close();
  rmSync(tmp, { recursive: true, force: true });
}

process.exitCode = failed === 0 ? 0 : 1;
