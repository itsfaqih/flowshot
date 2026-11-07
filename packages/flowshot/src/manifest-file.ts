import { readFile } from "node:fs/promises";
import { join } from "node:path";
import { z } from "zod";
import { Manifest, manifestFileName } from "./manifest.ts";

export type ManifestRead =
  | { readonly kind: "ok"; readonly manifest: Manifest }
  | { readonly kind: "missing"; readonly path: string }
  | { readonly kind: "invalid"; readonly path: string; readonly message: string };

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

  if (text === null) return { kind: "missing", path };
  const json = parseJson(text);

  if ("error" in json) return { kind: "invalid", path, message: `not JSON: ${json.error}` };
  const parsed = Manifest.safeParse(json.json);

  if (parsed.success) return { kind: "ok", manifest: parsed.data };

  return { kind: "invalid", path, message: z.prettifyError(parsed.error) };
};
