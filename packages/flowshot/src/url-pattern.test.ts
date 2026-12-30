import fc from "fast-check";
import { describe, expect, test } from "vite-plus/test";
import {
  alignable,
  canonicalize,
  formatPattern,
  generalize,
  locationPatternOf,
  looksLikeId,
  matches,
  patternOf,
} from "./url-pattern.ts";

const base = "https://example.test/";
const segment = fc.stringMatching(/^[a-z0-9-]{1,12}$/);
const path = fc.array(segment, { maxLength: 4 }).map((parts) => `/${parts.join("/")}`);

const query = fc
  .uniqueArray(fc.stringMatching(/^[a-z]{1,5}$/), { maxLength: 3 })
  .map((keys) => keys.map((key) => `${key}=1`).join("&"));

const href = fc.tuple(path, query).map(([p, q]) => (q === "" ? p : `${p}?${q}`));

const url = (text: string): URL => {
  const parsed = canonicalize(text, base);

  if (parsed === null) throw new Error(`fixture URL did not parse: ${text}`);

  return parsed;
};

describe("canonicalize", () => {
  test("is idempotent", () => {
    fc.assert(fc.property(href, (text) => url(url(text).href).href === url(text).href));
  });

  test("ignores the fragment, query order and a trailing slash", () => {
    expect(url("/a/b/?y=2&x=1#top").href).toBe(url("/a/b?x=1&y=2").href);
  });

  test("rejects non-http schemes", () => {
    expect(canonicalize("mailto:someone@example.test", base)).toBeNull();
    expect(canonicalize("javascript:void(0)", base)).toBeNull();
  });
});

describe("looksLikeId", () => {
  test("treats numbers, uuids and long hashes as ids", () => {
    fc.assert(fc.property(fc.nat(), (n) => looksLikeId(String(n))));
    fc.assert(fc.property(fc.uuid(), (id) => looksLikeId(id)));
    expect(looksLikeId("5f2b8c9e1a")).toBe(true);
  });

  test("keeps words and slugs as literals", () => {
    for (const word of ["products", "hello-world", "about", "2fa", "v2"])
      expect(looksLikeId(word)).toBe(false);
  });
});

describe("patterns", () => {
  test("every URL matches its own pattern", () => {
    fc.assert(fc.property(href, (text) => matches(patternOf(url(text)), url(text))));
  });

  test("a pattern generalized with another URL matches both", () => {
    fc.assert(
      fc.property(href, href, (a, b) => {
        fc.pre(alignable(patternOf(url(a)), url(b)));
        const merged = generalize(patternOf(url(a)), url(b));

        return matches(merged, url(a)) && matches(merged, url(b));
      }),
    );
  });

  test("URLs with a different segment count or query keys never match", () => {
    expect(matches(patternOf(url("/products/1")), url("/products/1/reviews"))).toBe(false);
    expect(matches(patternOf(url("/search?q=a")), url("/search?q=a&page=2"))).toBe(false);
  });

  test("formats ids, learned params and query keys", () => {
    expect(formatPattern(patternOf(url("/orders/42?tab=x")))).toBe("/orders/:id?tab");
    expect(formatPattern(generalize(patternOf(url("/blog/one")), url("/blog/two")))).toBe(
      "/blog/:param",
    );
    expect(formatPattern(patternOf(url("/")))).toBe("/");
  });
});

describe("locationPatternOf", () => {
  test("preserves hash-router SPA paths with normalized IDs and strips plain anchors", () => {
    expect(
      locationPatternOf(
        "http://127.0.0.1:4173/#/p/dea18ab8-8b60-489b-a666-736155b3ab32/d/3739e158-a13b-47ad-92ea-a57875f6cac3/table",
      ),
    ).toBe("/#/p/:id/d/:id/table");
    expect(locationPatternOf("http://127.0.0.1:4173/#/")).toBe("/");
    expect(locationPatternOf("http://127.0.0.1:4173/docs#section-2")).toBe("/docs");
    expect(locationPatternOf("http://127.0.0.1:4173/#!/items/42")).toBe("/#/items/:id");
    expect(locationPatternOf("http://127.0.0.1:4173/#//foo/bar")).toBe("/#/foo/bar");
    expect(locationPatternOf("https://app.test/?lang=en#/items/42")).toBe("/?lang#/items/:id");
  });
});
