import { Manifest, type Screen } from "flowshot/manifest";
import { z } from "zod";

export type ManifestLoad =
  | { readonly kind: "ok"; readonly manifest: Manifest }
  | { readonly kind: "missing"; readonly message: string }
  | { readonly kind: "failed"; readonly message: string };

const ServerError = z.object({ error: z.string() });

const readJson = async (
  response: Response,
): Promise<{ readonly json: unknown } | { readonly error: string }> => {
  try {
    return { json: await response.json() };
  } catch (error) {
    return { error: error instanceof Error ? error.message : String(error) };
  }
};

const fetchManifest = async (): Promise<ManifestLoad> => {
  let response: Response;

  try {
    response = await fetch("/api/manifest", { headers: { accept: "application/json" } });
  } catch (error) {
    const reason = error instanceof Error ? error.message : String(error);

    return { kind: "failed", message: `Could not reach the flowshot server: ${reason}` };
  }

  const body = await readJson(response);

  if ("error" in body)
    return {
      kind: "failed",
      message: `The server sent a response that is not JSON (HTTP ${response.status}).`,
    };

  if (!response.ok) {
    const parsed = ServerError.safeParse(body.json);

    const message = parsed.success
      ? parsed.data.error
      : `The server answered HTTP ${response.status}.`;

    return response.status === 404 ? { kind: "missing", message } : { kind: "failed", message };
  }

  const parsed = Manifest.safeParse(body.json);

  if (parsed.success) return { kind: "ok", manifest: parsed.data };

  return { kind: "failed", message: `The manifest is not valid: ${z.prettifyError(parsed.error)}` };
};

let pending: Promise<ManifestLoad> | undefined;

/** Fetches the manifest once per page load; every route shares the result. */
export const loadManifest = (): Promise<ManifestLoad> => {
  pending ??= fetchManifest();

  return pending;
};

/** The manifest's `image` is relative to the crawl directory (`screens/<id>.png`); the server serves that folder at `/shots/`. */
export const shotUrl = (screen: Screen): string => {
  const relative = screen.image.replace(/^screens\//, "");

  return `/shots/${relative.split("/").map(encodeURIComponent).join("/")}`;
};

export const ScreenKind = z.enum(["page", "state"]);

export type ScreenKind = z.infer<typeof ScreenKind>;

export const ViewerSearch = z.object({
  q: z.string().optional().catch(undefined),
  kind: ScreenKind.optional().catch(undefined),
});

export type ViewerSearch = z.infer<typeof ViewerSearch>;

export const matchesQuery = (screen: Screen, query: string): boolean => {
  const needle = query.trim().toLowerCase();

  if (needle === "") return true;

  const haystack = [
    screen.title,
    screen.urlPattern,
    ...screen.examples.map((example) => example.url),
  ];

  return haystack.some((text) => text.toLowerCase().includes(needle));
};

export const filterScreens = (screens: readonly Screen[], search: ViewerSearch): Screen[] =>
  screens.filter(
    (screen) =>
      (search.kind === undefined || screen.kind === search.kind) &&
      matchesQuery(screen, search.q ?? ""),
  );
