export type Segment =
  | { readonly kind: "literal"; readonly value: string }
  | { readonly kind: "param"; readonly source: "id" | "learned" };

export type UrlPattern = {
  readonly segments: readonly Segment[];
  readonly queryKeys: readonly string[];
};

const idLike = [
  /^\d+$/,
  /^[\d-]{6,}$/,
  /^[\da-f]{8}-[\da-f]{4}-[\da-f]{4}-[\da-f]{4}-[\da-f]{12}$/i,
  /^[\da-f]{8,}$/i,
  /^(?=.*\d)[\w-]{16,}$/,
];

export const looksLikeId = (segment: string): boolean => idLike.some((re) => re.test(segment));

export const canonicalize = (href: string, base: string): URL | null => {
  let url: URL;

  try {
    url = new URL(href, base);
  } catch {
    return null;
  }

  if (url.protocol !== "http:" && url.protocol !== "https:") return null;
  url.hash = "";
  url.searchParams.sort();

  if (url.pathname.length > 1 && url.pathname.endsWith("/")) {
    url.pathname = url.pathname.replace(/\/+$/, "");
  }

  return url;
};

const decode = (part: string): string => {
  try {
    return decodeURIComponent(part);
  } catch {
    return part;
  }
};

export const pathSegments = (url: URL): string[] =>
  url.pathname
    .split("/")
    .filter((part) => part !== "")
    .map(decode);

const queryKeys = (url: URL): string[] => [...new Set(url.searchParams.keys())].toSorted();

export const patternOf = (url: URL): UrlPattern => ({
  segments: pathSegments(url).map((value): Segment =>
    looksLikeId(value) ? { kind: "param", source: "id" } : { kind: "literal", value },
  ),
  queryKeys: queryKeys(url),
});

const sameKeys = (a: readonly string[], b: readonly string[]): boolean =>
  a.length === b.length && a.every((key, i) => key === b[i]);

export const alignable = (pattern: UrlPattern, url: URL): boolean =>
  pattern.segments.length === pathSegments(url).length &&
  sameKeys(pattern.queryKeys, queryKeys(url));

export const matches = (pattern: UrlPattern, url: URL): boolean => {
  if (!alignable(pattern, url)) return false;
  const parts = pathSegments(url);

  return pattern.segments.every(
    (segment, i) => segment.kind === "param" || segment.value === parts[i],
  );
};

export const generalize = (pattern: UrlPattern, url: URL): UrlPattern => {
  const parts = pathSegments(url);

  return {
    segments: pattern.segments.map((segment, i): Segment =>
      segment.kind === "literal" && segment.value !== parts[i]
        ? { kind: "param", source: "learned" }
        : segment,
    ),
    queryKeys: pattern.queryKeys,
  };
};

export const formatPattern = (pattern: UrlPattern): string => {
  const path = `/${pattern.segments
    .map((segment) =>
      segment.kind === "literal" ? segment.value : segment.source === "id" ? ":id" : ":param",
    )
    .join("/")}`;

  return pattern.queryKeys.length === 0 ? path : `${path}?${pattern.queryKeys.join("&")}`;
};

/**
 * Formats a full URL into a normalized route location pattern.
 * Preserves hash-router SPA routes (`#/p/<uuid>/table`, `#!/items/42`) while
 * normalizing ID-like hash segments to `:id`, collapsing `/#/` to `/`, and
 * stripping plain in-page anchor hashes (`#section-2`).
 */
export const locationPatternOf = (rawHref: string): string => {
  let rawUrl: URL;

  try {
    rawUrl = new URL(rawHref);
  } catch {
    return rawHref;
  }

  const canonical = canonicalize(rawHref, rawHref);

  if (canonical === null) return rawHref;
  const basePattern = formatPattern(patternOf(canonical));
  const hash = rawUrl.hash;

  if (!hash.startsWith("#/") && !hash.startsWith("#!/")) {
    return basePattern;
  }

  const rawHashPath = hash.startsWith("#!/") ? hash.slice(2) : hash.slice(1);
  const hashPath = `/${rawHashPath.replace(/^\/+/, "")}`;
  const hashUrl = canonicalize(hashPath, "http://hash.local");

  if (hashUrl === null) return basePattern;
  const hashPattern = formatPattern(patternOf(hashUrl));

  if (hashPattern === "/") return basePattern;

  if (basePattern === "/") return `/#${hashPattern}`;

  if (basePattern.includes("?")) return `${basePattern}#${hashPattern}`;

  return `${basePattern}/#${hashPattern}`;
};
