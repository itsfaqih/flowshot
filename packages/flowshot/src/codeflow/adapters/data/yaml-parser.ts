import {
  isAlias,
  isMap,
  isNode,
  isPair,
  isScalar,
  isSeq,
  LineCounter,
  parseDocument,
  type Node as YamlNode,
} from "yaml";
import { z } from "zod";
import {
  compareStrings,
  getBaseName,
  getDirectory,
  makeDataDocId,
  makeDataLinkId,
  makeDataNodeId,
  normalizePath,
} from "../../core/id.ts";
import type {
  AnalyzerDiagnostic,
  DataTreeLink,
  DataTreeNode,
  DataValueKind,
  SourceSpan,
  VirtualFile,
} from "../../core/ir.ts";
import type { DataParseResult } from "./json-parser.ts";

const YamlScalarValue = z.union([z.string(), z.number(), z.boolean(), z.null()]);

type YamlScalarValue = z.infer<typeof YamlScalarValue>;

const extractScalarValue = (node: YamlNode | null | undefined): YamlScalarValue => {
  if (!isScalar(node)) return null;
  const parsed = YamlScalarValue.safeParse(node.value);

  return parsed.success ? parsed.data : null;
};

function appendPath(parentPath: string, key: string): string {
  if (/^[A-Za-z_][A-Za-z0-9_-]*$/.test(key)) {
    return `${parentPath}.${key}`;
  }

  return `${parentPath}[${JSON.stringify(key)}]`;
}

function pointerToPath(pointer: string): string | null {
  if (!pointer.startsWith("#/")) return null;

  const segments = pointer
    .slice(2)
    .split("/")
    .map((s) => s.replace(/~1/g, "/").replace(/~0/g, "~"));

  let path = "$";

  for (const seg of segments) {
    path = /^\d+$/.test(seg) ? `${path}[${seg}]` : appendPath(path, seg);
  }

  return path;
}

function scalarKind(val: YamlScalarValue): DataValueKind {
  if (val === null) return "null";

  if (z.boolean().safeParse(val).success) return "boolean";

  if (z.number().safeParse(val).success) return "number";

  return "string";
}

function scalarPreview(val: YamlScalarValue): string {
  if (val === null) return "null";
  const str = z.string().safeParse(val);

  if (str.success) {
    return str.data.length <= 36 ? `"${str.data}"` : `"${str.data.slice(0, 35)}…"`;
  }

  return String(val);
}

export function parseYamlDocument(file: VirtualFile): DataParseResult {
  const filePath = normalizePath(file.path);
  const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;
  const lineCounter = new LineCounter();
  const doc = parseDocument(file.content, { lineCounter, keepSourceTokens: false });

  const diagnostics: AnalyzerDiagnostic[] = doc.errors.map((err) => ({
    severity: "error" as const,
    file: filePath,
    line: err.linePos?.[0]?.line ?? 1,
    message: err.message,
  }));

  if (!doc.contents) {
    return { document: null, diagnostics };
  }

  const docId = makeDataDocId(filePath);
  const nodes: DataTreeNode[] = [];
  const nodeByPath = new Map<string, DataTreeNode>();
  const anchorToNodeId = new Map<string, string>();
  const aliasSites: Array<{ readonly fromNodeId: string; readonly anchorName: string }> = [];
  const refSites: Array<{ readonly fromNodeId: string; readonly pointer: string }> = [];

  const getSpan = (node: YamlNode | null | undefined): SourceSpan => {
    const range = node?.range;

    if (range) {
      const start = lineCounter.linePos(range[0]);
      const end = lineCounter.linePos(Math.max(range[0], range[1] - 1));

      return {
        file: filePath,
        startLine: start.line,
        startCol: start.col,
        endLine: Math.max(start.line, end.line),
        endCol: end.col,
      };
    }

    return { file: filePath, startLine: 1, startCol: 1, endLine: 1, endCol: 1 };
  };

  const buildNode = (
    yNode: YamlNode | null | undefined,
    key: string,
    dataPath: string,
    parentId: string | null,
    depth: number,
    overrideSpan?: SourceSpan,
  ): string => {
    const id = makeDataNodeId(filePath, dataPath);
    const span = overrideSpan ?? getSpan(yNode);

    const anchorParsed =
      yNode !== null && yNode !== undefined && "anchor" in yNode
        ? z.string().safeParse(yNode.anchor)
        : null;

    const anchor = anchorParsed !== null && anchorParsed.success ? anchorParsed.data : null;

    if (anchor) {
      anchorToNodeId.set(anchor, id);
    }

    if (isAlias(yNode)) {
      aliasSites.push({ fromNodeId: parentId ?? id, anchorName: yNode.source });

      const node: DataTreeNode = {
        id,
        documentId: docId,
        parentId,
        key,
        path: dataPath,
        kind: "alias",
        valuePreview: `*${yNode.source}`,
        childIds: [],
        depth,
        anchor: null,
        span,
      };

      nodes.push(node);
      nodeByPath.set(dataPath, node);

      return id;
    }

    if (isMap(yNode)) {
      const childIds: string[] = [];

      for (const pair of yNode.items) {
        if (!isPair(pair)) continue;

        const keyNode = isNode(pair.key) ? pair.key : null;
        const valNode = isNode(pair.value) ? pair.value : null;

        const rawKey = isScalar(keyNode)
          ? String(extractScalarValue(keyNode) ?? "")
          : keyNode !== null
            ? String(keyNode)
            : "";

        const childPath = appendPath(dataPath, rawKey);

        if (rawKey === "$ref" && isScalar(valNode)) {
          const refStr = z.string().safeParse(valNode.value);

          if (refStr.success) {
            refSites.push({ fromNodeId: id, pointer: refStr.data });
          }
        }

        const keySpan = getSpan(keyNode);
        const valSpan = getSpan(valNode);

        const pairSpan: SourceSpan = {
          file: filePath,
          startLine: keySpan.startLine,
          startCol: keySpan.startCol,
          endLine: Math.max(keySpan.endLine, valSpan.endLine),
          endCol: valSpan.endCol,
        };

        const childId = buildNode(valNode, rawKey, childPath, id, depth + 1, pairSpan);
        childIds.push(childId);
      }

      const node: DataTreeNode = {
        id,
        documentId: docId,
        parentId,
        key,
        path: dataPath,
        kind: "object",
        valuePreview: `${childIds.length} ${childIds.length === 1 ? "key" : "keys"}`,
        childIds,
        depth,
        anchor,
        span,
      };

      nodes.push(node);
      nodeByPath.set(dataPath, node);

      return id;
    }

    if (isSeq(yNode)) {
      const childIds: string[] = [];

      for (let i = 0; i < yNode.items.length; i += 1) {
        const rawItem = yNode.items[i];
        const item = isNode(rawItem) ? rawItem : null;
        const childPath = `${dataPath}[${i}]`;
        const childId = buildNode(item, `[${i}]`, childPath, id, depth + 1);
        childIds.push(childId);
      }

      const node: DataTreeNode = {
        id,
        documentId: docId,
        parentId,
        key,
        path: dataPath,
        kind: "array",
        valuePreview: `${childIds.length} ${childIds.length === 1 ? "item" : "items"}`,
        childIds,
        depth,
        anchor,
        span,
      };

      nodes.push(node);
      nodeByPath.set(dataPath, node);

      return id;
    }

    const val = extractScalarValue(yNode);

    const node: DataTreeNode = {
      id,
      documentId: docId,
      parentId,
      key,
      path: dataPath,
      kind: scalarKind(val),
      valuePreview: scalarPreview(val),
      childIds: [],
      depth,
      anchor,
      span,
    };

    nodes.push(node);
    nodeByPath.set(dataPath, node);

    return id;
  };

  const rootNode = isNode(doc.contents) ? doc.contents : null;
  const rootNodeId = buildNode(rootNode, getBaseName(filePath), "$", null, 0);

  const links: DataTreeLink[] = [];
  const linkDedup = new Set<string>();

  const addLink = (
    fromNodeId: string,
    toNodeId: string,
    kind: DataTreeLink["kind"],
    label: string,
  ) => {
    if (fromNodeId === toNodeId) return;
    const linkId = makeDataLinkId(fromNodeId, toNodeId, kind);

    if (linkDedup.has(linkId)) return;
    linkDedup.add(linkId);
    links.push({ id: linkId, fromNodeId, toNodeId, kind, label });
  };

  // 1. YAML anchor/alias links
  for (const site of aliasSites) {
    const targetId = anchorToNodeId.get(site.anchorName);

    if (targetId) {
      addLink(site.fromNodeId, targetId, "alias", `*${site.anchorName}`);
    }
  }

  // 2. OpenAPI / JSON Schema `$ref` links
  for (const site of refSites) {
    const targetPath = pointerToPath(site.pointer);

    if (!targetPath) continue;
    const targetNode = nodeByPath.get(targetPath);

    if (targetNode) {
      addLink(site.fromNodeId, targetNode.id, "ref", `$ref → ${targetNode.key}`);
    }
  }

  // 3. Domain-aware semantic links: Docker Compose `services.*.depends_on` & GitHub Actions `jobs.*.needs`
  const nodeById = new Map(nodes.map((n) => [n.id, n]));

  const extractStringList = (node: DataTreeNode): string[] => {
    if (node.kind === "string" && node.valuePreview) {
      return [node.valuePreview.replace(/^"|"$/g, "")];
    }

    if (node.kind === "array") {
      return node.childIds
        .map((cid) => nodeById.get(cid))
        .filter((c): c is DataTreeNode => c !== undefined && c.kind === "string")
        .map((c) => (c.valuePreview ?? "").replace(/^"|"$/g, ""));
    }

    if (node.kind === "object") {
      return node.childIds.map((cid) => nodeById.get(cid)?.key ?? "").filter((k) => k.length > 0);
    }

    return [];
  };

  // Docker Compose `$.services.<svc>.depends_on`
  const servicesRoot = nodeByPath.get("$.services");

  if (servicesRoot && servicesRoot.kind === "object") {
    const serviceByName = new Map<string, DataTreeNode>();

    for (const cid of servicesRoot.childIds) {
      const svc = nodeById.get(cid);

      if (svc) serviceByName.set(svc.key, svc);
    }

    for (const svc of serviceByName.values()) {
      const depNode = nodeByPath.get(`${svc.path}.depends_on`);

      if (!depNode) continue;

      for (const targetName of extractStringList(depNode)) {
        const target = serviceByName.get(targetName);

        if (target) {
          addLink(svc.id, target.id, "depends-on", "depends_on");
        }
      }
    }
  }

  // GitHub Actions `$.jobs.<job>.needs`
  const jobsRoot = nodeByPath.get("$.jobs");

  if (jobsRoot && jobsRoot.kind === "object") {
    const jobByName = new Map<string, DataTreeNode>();

    for (const cid of jobsRoot.childIds) {
      const job = nodeById.get(cid);

      if (job) jobByName.set(job.key, job);
    }

    for (const job of jobByName.values()) {
      const needsNode = nodeByPath.get(`${job.path}.needs`);

      if (!needsNode) continue;

      for (const targetName of extractStringList(needsNode)) {
        const target = jobByName.get(targetName);

        if (target) {
          addLink(target.id, job.id, "needs", "needs");
        }
      }
    }
  }

  nodes.sort(
    (a, b) =>
      a.depth - b.depth || a.span.startLine - b.span.startLine || compareStrings(a.id, b.id),
  );
  links.sort((a, b) => compareStrings(a.id, b.id));

  return {
    document: {
      id: docId,
      path: filePath,
      directory: getDirectory(filePath),
      name: getBaseName(filePath),
      format: "yaml",
      rootNodeId,
      lineCount,
      nodes,
      links,
    },
    diagnostics,
  };
}
