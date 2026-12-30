import { createServer, type Server } from "node:http";

export type FixtureSite = {
  readonly url: string;
  readonly requests: readonly string[];
  readonly close: () => Promise<void>;
};

const listen = (server: Server, port: number, host: string): Promise<string> =>
  new Promise((resolve, reject) => {
    const onError = (error: Error) => {
      server.off("listening", onListening);
      reject(error);
    };

    const onListening = () => {
      server.off("error", onError);
      const address = server.address();

      if (!(address instanceof Object)) {
        reject(new Error("Expected an IP server address"));

        return;
      }

      resolve(`http://${host}:${address.port}`);
    };

    server.once("error", onError);
    server.once("listening", onListening);
    server.listen(port, host);
  });

const closeServer = (server: Server): Promise<void> =>
  new Promise((resolve, reject) => {
    server.close((error) => (error === undefined ? resolve() : reject(error)));
  });

export const productIds = Array.from({ length: 8 }, (_, i) => 101 + i);

export const postSlugs = [
  "hello-world",
  "second-post",
  "why-we-build",
  "release-notes",
  "on-templates",
];

const layout = (title: string, body: string): string => `<!doctype html>
<html lang="en">
<head><meta charset="utf-8"><title>${title}</title>
<style>body{font:16px system-ui;margin:0}nav{display:flex;gap:12px;padding:12px;background:#eee}main{padding:16px}</style></head>
<body>
<nav aria-label="Main">
  <a href="/">Home</a><a href="/products">Products</a><a href="/blog">Blog</a><a href="/about">About</a>
  <a href="/pricing">Pricing</a><a href="/terms">Terms</a><a href="/privacy">Privacy</a><a href="/logout">Log out</a>
</nav>
<main>${body}</main>
</body>
</html>`;

const legal = (title: string, paragraphs: readonly string[]): string =>
  layout(title, `<h1>${title}</h1>${paragraphs.map((text) => `<p>${text}</p>`).join("")}`);

const pages = new Map<string, () => string>([
  [
    "/",
    () =>
      layout(
        "Home",
        `<h1>Welcome</h1>
<button type="button" aria-haspopup="dialog" onclick="document.getElementById('settings').showModal()"><span style="display:block">Open</span><span>settings</span></button>
<button type="button" aria-haspopup="dialog" onclick="document.getElementById('danger').showModal()">Delete account</button>
<dialog id="settings" aria-label="Settings"><h2>Settings</h2><label>Name <input></label><button type="button" onclick="this.closest('dialog').close()">Close</button></dialog>
<dialog id="danger" aria-label="Danger"><h2>Danger zone</h2><button type="button">Confirm</button></dialog>
<p><a href="/missing">A broken link</a></p>`,
      ),
  ],
  [
    "/products",
    () =>
      layout(
        "Products",
        `<h1>Products</h1><ul>${productIds.map((id) => `<li><a href="/products/${id}" aria-labelledby="product-${id}"><h2>Details</h2><span id="product-${id}">Product ${id}</span></a></li>`).join("")}</ul>`,
      ),
  ],
  [
    "/blog",
    () =>
      layout(
        "Blog",
        `<h1>Blog</h1><ul>${postSlugs.map((slug) => `<li><a href="/blog/${slug}"><span>Post</span><h2>${slug}</h2><span>Read the post</span></a></li>`).join("")}</ul>`,
      ),
  ],
  [
    "/about",
    () =>
      layout(
        "About",
        `<h1>About</h1>
<div role="tablist" aria-label="About sections">
  <button role="tab" id="t1" aria-selected="true" aria-controls="p1">Team</button>
  <button role="tab" id="t2" aria-selected="false" aria-controls="p2">History</button>
</div>
<div role="tabpanel" id="p1" aria-labelledby="t1"><p>We are a small team.</p></div>
<div role="tabpanel" id="p2" aria-labelledby="t2" hidden><h2>History</h2><ol><li>Founded</li><li>Launched</li></ol><table><tr><th>Year</th></tr><tr><td>2020</td></tr></table></div>
<script>
for (const tab of document.querySelectorAll('[role=tab]')) tab.addEventListener('click', () => {
  for (const other of document.querySelectorAll('[role=tab]')) {
    other.setAttribute('aria-selected', String(other === tab));
    document.getElementById(other.getAttribute('aria-controls')).hidden = other !== tab;
  }
});
</script>`,
      ),
  ],
  [
    "/pricing",
    () =>
      layout(
        "Pricing",
        `<h1>Pricing</h1><table><thead><tr><th>Plan</th><th>Price</th></tr></thead><tbody><tr><td>Free</td><td>$0</td></tr><tr><td>Pro</td><td>$9</td></tr></tbody></table><form><label>Email <input type="email"></label><button>Subscribe</button></form>`,
      ),
  ],
  ["/terms", () => legal("Terms", ["You agree to these terms.", "We may change them."])],
  [
    "/privacy",
    () => legal("Privacy", ["We keep little data.", "We never sell it.", "Ask us to delete it."]),
  ],
]);

const product = (id: number): string =>
  layout(
    `Product ${id}`,
    `<h1>Product ${id}</h1><img alt="Product ${id} photo" width="80" height="80" src="data:image/gif;base64,R0lGODlhAQABAIAAAMzMzP///yH5BAEAAAAALAAAAAABAAEAAAICRAEAOw=="><p>Price: $${id % 50}</p>
<ul>${Array.from({ length: 1 + (id % 4) }, (_, i) => `<li>Feature ${i + 1} of product ${id}</li>`).join("")}</ul>
<a href="/products">Back to products</a>`,
  );

const post = (slug: string): string =>
  layout(
    slug,
    `<article><h1>${slug.replaceAll("-", " ")}</h1><p>Posted on the blog.</p><p>${slug.length} characters long.</p></article>`,
  );

const render = (path: string): string | null => {
  const exact = pages.get(path);

  if (exact !== undefined) return exact();
  const productMatch = /^\/products\/(\d+)$/.exec(path);

  if (productMatch?.[1] !== undefined) return product(Number(productMatch[1]));
  const postMatch = /^\/blog\/([a-z-]+)$/.exec(path);

  if (postMatch?.[1] !== undefined && postSlugs.includes(postMatch[1])) return post(postMatch[1]);

  return null;
};

export const startFixtureSite = async (): Promise<FixtureSite> => {
  const requests: string[] = [];

  const server = createServer((req, res) => {
    const path = new URL(req.url ?? "/", "http://fixture").pathname;
    requests.push(path);
    const html = path === "/logout" ? layout("Logged out", "<h1>Logged out</h1>") : render(path);
    res.writeHead(html === null ? 404 : 200, { "content-type": "text/html; charset=utf-8" });
    res.end(html ?? layout("Not found", "<h1>Not found</h1>"));
  });

  const url = await listen(server, 0, "127.0.0.1");

  return { url, requests, close: () => closeServer(server) };
};
