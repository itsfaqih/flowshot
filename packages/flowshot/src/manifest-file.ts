import { readFile } from "node:fs/promises";
import { join } from "node:path";
import { z } from "zod";
import { Manifest, manifestFileName, manifestVersion } from "./manifest.ts";

const Versioned = z.object({ version: z.number() });

export type ManifestRead =
  | { readonly kind: "ok"; readonly manifest: Manifest }
  | { readonly kind: "missing" | "invalid"; readonly message: string };

const readText = async (path: string): Promise<string | null> => {
  try {
    return await readFile(path, "utf8");
  } catch (error) {
    if (error instanceof Error && "code" in error && error.code === "ENOENT") return null;
    throw error;
  }
};

const parseJson = (text: string): { readonly json: unknown } | { readonly error: string } => {
  try {
    return { json: JSON.parse(text) };
  } catch (error) {
    return { error: error instanceof Error ? error.message : String(error) };
  }
};

export const readManifest = async (dir: string): Promise<ManifestRead> => {
  const path = join(dir, manifestFileName);
  const text = await readText(path);

  if (text === null) return { kind: "missing", message: `No crawl found: ${path} does not exist.` };
  const json = parseJson(text);

  if ("error" in json)
    return {
      kind: "invalid",
      message: `${path} is not a flowshot manifest: not JSON: ${json.error}`,
    };
  const parsed = Manifest.safeParse(json.json);

  if (parsed.success) return { kind: "ok", manifest: parsed.data };
  const versioned = Versioned.safeParse(json.json);

  if (versioned.success && versioned.data.version !== manifestVersion)
    return {
      kind: "invalid",
      message: `This manifest was written by another flowshot version. Crawl again. (${path})`,
    };

  return {
    kind: "invalid",
    message: `${path} is not a flowshot manifest: ${z.prettifyError(parsed.error)}`,
  };
};
