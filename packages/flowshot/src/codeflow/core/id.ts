/**
 * Deterministic path normalization, canonical IDs, stable sorting,
 * and cross-environment (Node + Browser) deterministic content hashing.
 */

export function normalizePath(rawPath: string): string {
  const replaced = rawPath.replace(/\\/g, "/");
  const segments = replaced.split("/");
  const resolved: string[] = [];

  for (const segment of segments) {
    if (segment === "" || segment === ".") {
      continue;
    }

    if (segment === "..") {
      if (resolved.length > 0 && resolved[resolved.length - 1] !== "..") {
        resolved.pop();
      } else {
        resolved.push("..");
      }

      continue;
    }

    resolved.push(segment);
  }

  return resolved.join("/");
}

export function getDirectory(normalizedPath: string): string {
  const idx = normalizedPath.lastIndexOf("/");

  if (idx <= 0) {
    return ".";
  }

  return normalizedPath.slice(0, idx);
}

export function getBaseName(normalizedPath: string): string {
  const idx = normalizedPath.lastIndexOf("/");

  return idx < 0 ? normalizedPath : normalizedPath.slice(idx + 1);
}

export function compareStrings(a: string, b: string): number {
  if (a < b) return -1;

  if (a > b) return 1;

  return 0;
}

export function makeModuleId(normalizedPath: string): string {
  return `mod:${normalizedPath}`;
}

export function makeSymbolId(normalizedPath: string, qualifiedName: string): string {
  return `sym:${normalizedPath}#${qualifiedName}`;
}

export function makeModuleEdgeId(fromModuleId: string, toModuleId: string, kind: string): string {
  return `medge:${fromModuleId}->${toModuleId}:${kind}`;
}

export function makeCallEdgeId(
  fromSymbolId: string,
  toSymbolId: string,
  line: number,
  callSiteName: string,
): string {
  return `cedge:${fromSymbolId}->${toSymbolId}@${line}:${callSiteName}`;
}

export function makeCfgNodeId(symbolId: string, index: number, kind: string): string {
  return `cfg:${symbolId}:n${String(index).padStart(3, "0")}:${kind}`;
}

export function makeCfgEdgeId(from: string, to: string, kind: string, ordinal: number): string {
  return `cfge:${from}->${to}:${kind}:${ordinal}`;
}

export function makeComponentId(normalizedPath: string, name: string): string {
  return `cmp:${normalizedPath}#${name}`;
}

export function makeComponentEdgeId(
  fromComponentId: string,
  toTarget: string,
  line: number,
  kind: string,
): string {
  return `cmpedge:${fromComponentId}->${toTarget}@${line}:${kind}`;
}

export function makeComponentRenderNodeId(
  componentId: string,
  index: number,
  kind: string,
): string {
  return `crender:${componentId}:n${String(index).padStart(3, "0")}:${kind}`;
}

export function makeDataDocId(normalizedPath: string): string {
  return `doc:${normalizedPath}`;
}

export function makeDataNodeId(normalizedPath: string, dataPath: string): string {
  return `data:${normalizedPath}#${dataPath}`;
}

export function makeDataLinkId(fromNodeId: string, toNodeId: string, kind: string): string {
  return `dlink:${fromNodeId}->${toNodeId}:${kind}`;
}

/**
 * Deterministic 64-bit FNV-1a hash encoded as 16 lowercase hex chars.
 * Works identically in Node.js and browser environments without async WebCrypto.
 */
export function fnv1a64Hex(input: string): string {
  let hash = 0xcbf29ce484222325n;
  const prime = 0x100000001b3n;
  const mask = 0xffffffffffffffffn;

  for (let i = 0; i < input.length; i += 1) {
    hash ^= BigInt(input.charCodeAt(i));
    hash = (hash * prime) & mask;
  }

  return hash.toString(16).padStart(16, "0");
}

const MERMAID_RESERVED = new Set([
  "end",
  "subgraph",
  "graph",
  "flowchart",
  "class",
  "classdef",
  "style",
  "linkstyle",
  "click",
  "default",
  "direction",
  "call",
  "href",
]);

/**
 * Produces a deterministic, collision-resistant Mermaid node identifier
 * strictly matching `[A-Za-z][A-Za-z0-9_]*` and avoiding reserved keywords.
 */
export function toMermaidNodeId(prefix: string, canonicalId: string): string {
  const safePrefix = prefix.replace(/[^A-Za-z0-9]/g, "") || "n";

  const slug = canonicalId
    .replace(/[^A-Za-z0-9]+/g, "_")
    .replace(/^_+|_+$/g, "")
    .slice(0, 28);

  const digest = fnv1a64Hex(canonicalId).slice(0, 8);
  const candidate = `${safePrefix}_${slug || "node"}_${digest}`;

  return MERMAID_RESERVED.has(candidate.toLowerCase()) ? `id_${candidate}` : candidate;
}
