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
  DataTreeDocument,
  DataTreeLink,
  DataTreeNode,
  DataValueKind,
  SourceSpan,
  VirtualFile,
} from "../../core/ir.ts";

type JsonPrimitive = string | number | boolean | null;

export interface DataParseResult {
  readonly document: DataTreeDocument | null;
  readonly diagnostics: readonly AnalyzerDiagnostic[];
}

interface JsonAstNode {
  readonly kind: DataValueKind;
  readonly value: JsonPrimitive;
  readonly startLine: number;
  readonly startCol: number;
  readonly endLine: number;
  readonly endCol: number;
  readonly entries?: readonly {
    readonly key: string;
    readonly value: JsonAstNode;
    readonly keyLine: number;
  }[];
  readonly items?: readonly JsonAstNode[];
}

function formatPreview(kind: DataValueKind, value: JsonPrimitive, childCount: number): string {
  switch (kind) {
    case "object":
      return `${childCount} ${childCount === 1 ? "key" : "keys"}`;
    case "array":
      return `${childCount} ${childCount === 1 ? "item" : "items"}`;
    case "string": {
      const s = String(value);

      return s.length <= 36 ? `"${s}"` : `"${s.slice(0, 35)}…"`;
    }

    case "number":
    case "boolean":
      return String(value);
    case "null":
      return "null";
    case "document":
    case "alias":
      return String(value ?? "");
  }
}

class JsonParser {
  private readonly text: string;
  private pos = 0;
  private line = 1;
  private col = 1;

  constructor(text: string) {
    this.text = text;
  }

  private peek(): string {
    return this.text[this.pos] ?? "";
  }

  private advance(): string {
    const ch = this.text[this.pos++] ?? "";

    if (ch === "\n") {
      this.line += 1;
      this.col = 1;
    } else {
      this.col += 1;
    }

    return ch;
  }

  private skipTrivia(): void {
    while (this.pos < this.text.length) {
      const ch = this.peek();

      if (ch === " " || ch === "\t" || ch === "\r" || ch === "\n") {
        this.advance();
        continue;
      }

      // JSONC line comment
      if (ch === "/" && this.text[this.pos + 1] === "/") {
        while (this.pos < this.text.length && this.peek() !== "\n") this.advance();
        continue;
      }

      // JSONC block comment
      if (ch === "/" && this.text[this.pos + 1] === "*") {
        this.advance();
        this.advance();

        while (
          this.pos < this.text.length &&
          !(this.peek() === "*" && this.text[this.pos + 1] === "/")
        ) {
          this.advance();
        }

        if (this.pos < this.text.length) {
          this.advance();
          this.advance();
        }

        continue;
      }

      break;
    }
  }

  parseValue(): JsonAstNode {
    this.skipTrivia();
    const startLine = this.line;
    const startCol = this.col;
    const ch = this.peek();

    if (ch === "{") return this.parseObject();

    if (ch === "[") return this.parseArray();

    if (ch === '"') return this.parseString();

    if (ch === "-" || (ch >= "0" && ch <= "9")) return this.parseNumber();

    if (this.text.startsWith("true", this.pos)) {
      for (let i = 0; i < 4; i += 1) this.advance();

      return {
        kind: "boolean",
        value: true,
        startLine,
        startCol,
        endLine: this.line,
        endCol: this.col,
      };
    }

    if (this.text.startsWith("false", this.pos)) {
      for (let i = 0; i < 5; i += 1) this.advance();

      return {
        kind: "boolean",
        value: false,
        startLine,
        startCol,
        endLine: this.line,
        endCol: this.col,
      };
    }

    if (this.text.startsWith("null", this.pos)) {
      for (let i = 0; i < 4; i += 1) this.advance();

      return {
        kind: "null",
        value: null,
        startLine,
        startCol,
        endLine: this.line,
        endCol: this.col,
      };
    }

    throw new Error(`Unexpected token "${ch || "EOF"}" at line ${startLine}:${startCol}`);
  }

  private parseString(): JsonAstNode {
    const startLine = this.line;
    const startCol = this.col;
    const startPos = this.pos;
    this.advance(); // opening "

    while (this.pos < this.text.length && this.peek() !== '"') {
      if (this.peek() === "\\") {
        this.advance();

        if (this.pos < this.text.length) this.advance();
      } else {
        this.advance();
      }
    }

    if (this.peek() !== '"') {
      throw new Error(`Unterminated string at line ${startLine}:${startCol}`);
    }

    this.advance(); // closing "
    const raw = this.text.slice(startPos, this.pos);
    let parsed: string;

    try {
      parsed = z.string().parse(JSON.parse(raw));
    } catch {
      parsed = raw.slice(1, -1);
    }

    return {
      kind: "string",
      value: parsed,
      startLine,
      startCol,
      endLine: this.line,
      endCol: this.col,
    };
  }

  private parseNumber(): JsonAstNode {
    const startLine = this.line;
    const startCol = this.col;
    const startPos = this.pos;

    if (this.peek() === "-") this.advance();

    while (this.pos < this.text.length && /[0-9.eE+-]/.test(this.peek())) {
      this.advance();
    }

    const raw = this.text.slice(startPos, this.pos);

    return {
      kind: "number",
      value: Number(raw),
      startLine,
      startCol,
      endLine: this.line,
      endCol: this.col,
    };
  }

  private parseObject(): JsonAstNode {
    const startLine = this.line;
    const startCol = this.col;
    this.advance(); // {
    const entries: Array<{ key: string; value: JsonAstNode; keyLine: number }> = [];

    while (this.pos < this.text.length) {
      this.skipTrivia();

      if (this.peek() === "}") {
        this.advance();

        return {
          kind: "object",
          value: null,
          startLine,
          startCol,
          endLine: this.line,
          endCol: this.col,
          entries,
        };
      }

      const keyNode = this.parseString();
      this.skipTrivia();

      if (this.peek() !== ":") {
        throw new Error(`Expected ":" after key "${String(keyNode.value)}" at line ${this.line}`);
      }

      this.advance();
      const valNode = this.parseValue();
      entries.push({ key: String(keyNode.value), value: valNode, keyLine: keyNode.startLine });
      this.skipTrivia();

      if (this.peek() === ",") {
        this.advance();
      }
    }

    throw new Error(`Unterminated object starting at line ${startLine}`);
  }

  private parseArray(): JsonAstNode {
    const startLine = this.line;
    const startCol = this.col;
    this.advance(); // [
    const items: JsonAstNode[] = [];

    while (this.pos < this.text.length) {
      this.skipTrivia();

      if (this.peek() === "]") {
        this.advance();

        return {
          kind: "array",
          value: null,
          startLine,
          startCol,
          endLine: this.line,
          endCol: this.col,
          items,
        };
      }

      items.push(this.parseValue());
      this.skipTrivia();

      if (this.peek() === ",") {
        this.advance();
      }
    }

    throw new Error(`Unterminated array starting at line ${startLine}`);
  }
}

function appendJsonPath(parentPath: string, key: string): string {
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
    path = /^\d+$/.test(seg) ? `${path}[${seg}]` : appendJsonPath(path, seg);
  }

  return path;
}

export function parseJsonDocument(file: VirtualFile): DataParseResult {
  const filePath = normalizePath(file.path);
  const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;
  const diagnostics: AnalyzerDiagnostic[] = [];

  let rootAst: JsonAstNode;

  try {
    rootAst = new JsonParser(file.content).parseValue();
  } catch (err) {
    diagnostics.push({
      severity: "error",
      file: filePath,
      line: 1,
      message: err instanceof Error ? err.message : "Failed to parse JSON",
    });

    return { document: null, diagnostics };
  }

  const docId = makeDataDocId(filePath);
  const nodes: DataTreeNode[] = [];
  const nodeByPath = new Map<string, DataTreeNode>();
  const refSites: Array<{ readonly parentId: string; readonly refTarget: string }> = [];

  const buildNode = (
    ast: JsonAstNode,
    key: string,
    dataPath: string,
    parentId: string | null,
    depth: number,
    overrideStartLine?: number,
  ): string => {
    const id = makeDataNodeId(filePath, dataPath);

    const span: SourceSpan = {
      file: filePath,
      startLine: overrideStartLine ?? ast.startLine,
      startCol: ast.startCol,
      endLine: ast.endLine,
      endCol: ast.endCol,
    };

    const childIds: string[] = [];

    if (ast.kind === "object" && ast.entries) {
      for (const entry of ast.entries) {
        const childPath = appendJsonPath(dataPath, entry.key);

        if (entry.key === "$ref" && entry.value.kind === "string") {
          const refTarget = z.string().safeParse(entry.value.value);

          if (refTarget.success) {
            refSites.push({ parentId: id, refTarget: refTarget.data });
          }
        }

        const childId = buildNode(entry.value, entry.key, childPath, id, depth + 1, entry.keyLine);
        childIds.push(childId);
      }
    } else if (ast.kind === "array" && ast.items) {
      for (let i = 0; i < ast.items.length; i += 1) {
        const item = ast.items[i]!;
        const childPath = `${dataPath}[${i}]`;
        const childId = buildNode(item, `[${i}]`, childPath, id, depth + 1);
        childIds.push(childId);
      }
    }

    const node: DataTreeNode = {
      id,
      documentId: docId,
      parentId,
      key,
      path: dataPath,
      kind: ast.kind,
      valuePreview: formatPreview(ast.kind, ast.value, childIds.length),
      childIds,
      depth,
      anchor: null,
      span,
    };

    nodes.push(node);
    nodeByPath.set(dataPath, node);

    return id;
  };

  const rootNodeId = buildNode(rootAst, getBaseName(filePath), "$", null, 0);

  // Resolve internal `$ref` JSON pointer links
  const links: DataTreeLink[] = [];
  const linkDedup = new Set<string>();

  for (const site of refSites) {
    const targetPath = pointerToPath(site.refTarget);

    if (!targetPath) continue;
    const targetNode = nodeByPath.get(targetPath);

    if (!targetNode || targetNode.id === site.parentId) continue;
    const linkId = makeDataLinkId(site.parentId, targetNode.id, "ref");

    if (!linkDedup.has(linkId)) {
      linkDedup.add(linkId);
      links.push({
        id: linkId,
        fromNodeId: site.parentId,
        toNodeId: targetNode.id,
        kind: "ref",
        label: `$ref → ${targetNode.key}`,
      });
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
      format: "json",
      rootNodeId,
      lineCount,
      nodes,
      links,
    },
    diagnostics,
  };
}
