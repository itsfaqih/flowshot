export interface SourceToken {
  readonly kind: "ident" | "string" | "number" | "punct" | "eof";
  readonly value: string;
  readonly line: number;
  readonly col: number;
  readonly offset: number;
}

export interface LexerOptions {
  readonly lineComments: readonly string[];
  readonly blockComments: boolean;
  readonly nestedBlockComments?: boolean;
  readonly allowHashComment?: boolean;
  readonly dollarIdent?: boolean;
  readonly rustRawStrings?: boolean;
  readonly singleQuoteStrings?: boolean;
  readonly backtickStrings?: boolean;
  readonly tripleQuoteStrings?: boolean;
  readonly tripleQuoteNoEscape?: boolean;
}

/**
 * Deterministic, comment- & string-safe lexer for brace-based languages (PHP, Rust).
 */
export function lexBraceLanguage(source: string, opts: LexerOptions): SourceToken[] {
  const tokens: SourceToken[] = [];
  const len = source.length;
  let i = 0;
  let line = 1;
  let col = 1;

  const advance = (): string => {
    const ch = source[i++] ?? "";

    if (ch === "\n") {
      line += 1;
      col = 1;
    } else {
      col += 1;
    }

    return ch;
  };

  while (i < len) {
    const ch = source[i]!;

    // Whitespace
    if (ch === " " || ch === "\t" || ch === "\r" || ch === "\n") {
      advance();
      continue;
    }

    // Line comments (//, #)
    if (ch === "/" && source[i + 1] === "/" && opts.lineComments.includes("//")) {
      while (i < len && source[i] !== "\n") advance();
      continue;
    }

    if (ch === "#" && opts.allowHashComment && source[i + 1] !== "[") {
      while (i < len && source[i] !== "\n") advance();
      continue;
    }

    // Block comments /* ... */
    if (ch === "/" && source[i + 1] === "*" && opts.blockComments) {
      advance();
      advance();
      let depth = 1;

      while (i < len && depth > 0) {
        if (opts.nestedBlockComments && source[i] === "/" && source[i + 1] === "*") {
          depth += 1;
          advance();
          advance();
        } else if (source[i] === "*" && source[i + 1] === "/") {
          depth -= 1;
          advance();
          advance();
        } else {
          advance();
        }
      }

      continue;
    }

    const startLine = line;
    const startCol = col;
    const startOffset = i;

    // Rust raw strings r#"..."#
    if (opts.rustRawStrings && ch === "r" && (source[i + 1] === "#" || source[i + 1] === '"')) {
      let k = i + 1;
      let hashes = 0;

      while (source[k] === "#") {
        hashes += 1;
        k += 1;
      }

      if (source[k] === '"') {
        while (i <= k) advance();
        const closing = `"${"#".repeat(hashes)}`;

        while (i < len && !source.startsWith(closing, i)) advance();

        for (let h = 0; h < closing.length && i < len; h += 1) advance();
        tokens.push({
          kind: "string",
          value: source.slice(startOffset, i),
          line: startLine,
          col: startCol,
          offset: startOffset,
        });
        continue;
      }
    }

    // Go raw backtick strings `...`
    if (opts.backtickStrings && ch === "`") {
      advance();

      while (i < len && source[i] !== "`") advance();

      if (i < len) advance();
      tokens.push({
        kind: "string",
        value: source.slice(startOffset, i),
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    // Swift / Kotlin / Java triple-quoted strings """..."""
    if (opts.tripleQuoteStrings && ch === '"' && source[i + 1] === '"' && source[i + 2] === '"') {
      advance();
      advance();
      advance();

      while (i < len && !source.startsWith('"""', i)) {
        if (!opts.tripleQuoteNoEscape && source[i] === "\\") {
          advance();

          if (i < len) advance();
        } else {
          advance();
        }
      }

      for (let q = 0; q < 3 && i < len; q += 1) advance();
      tokens.push({
        kind: "string",
        value: source.slice(startOffset, i),
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    // Double-quoted strings
    if (ch === '"') {
      advance();

      while (i < len && source[i] !== '"') {
        if (source[i] === "\\") {
          advance();

          if (i < len) advance();
        } else {
          advance();
        }
      }

      if (i < len) advance();
      tokens.push({
        kind: "string",
        value: source.slice(startOffset, i),
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    // Single-quoted strings (PHP) or char literals (Rust)
    if (ch === "'") {
      if (opts.singleQuoteStrings) {
        advance();

        while (i < len && source[i] !== "'") {
          if (source[i] === "\\") {
            advance();

            if (i < len) advance();
          } else {
            advance();
          }
        }

        if (i < len) advance();
        tokens.push({
          kind: "string",
          value: source.slice(startOffset, i),
          line: startLine,
          col: startCol,
          offset: startOffset,
        });
        continue;
      }

      // Rust char literal vs lifetime ('a)
      if (source[i + 1] === "\\" && source[i + 3] === "'") {
        advance();
        advance();
        advance();
        advance();
        tokens.push({
          kind: "string",
          value: source.slice(startOffset, i),
          line: startLine,
          col: startCol,
          offset: startOffset,
        });
        continue;
      }

      if (source[i + 2] === "'") {
        advance();
        advance();
        advance();
        tokens.push({
          kind: "string",
          value: source.slice(startOffset, i),
          line: startLine,
          col: startCol,
          offset: startOffset,
        });
        continue;
      }
    }

    // Identifiers (and optional $var in PHP)
    if (
      (ch >= "a" && ch <= "z") ||
      (ch >= "A" && ch <= "Z") ||
      ch === "_" ||
      (opts.dollarIdent && ch === "$")
    ) {
      advance();

      while (
        i < len &&
        ((source[i]! >= "a" && source[i]! <= "z") ||
          (source[i]! >= "A" && source[i]! <= "Z") ||
          (source[i]! >= "0" && source[i]! <= "9") ||
          source[i] === "_")
      ) {
        advance();
      }

      tokens.push({
        kind: "ident",
        value: source.slice(startOffset, i),
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    // Numbers
    if (ch >= "0" && ch <= "9") {
      advance();

      while (i < len && /[0-9a-fA-FxXoObB._]/.test(source[i]!)) {
        advance();
      }

      tokens.push({
        kind: "number",
        value: source.slice(startOffset, i),
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    // Multi-char operators
    const two = source.slice(i, i + 2);

    if (
      two === "::" ||
      two === "->" ||
      two === "=>" ||
      two === ":=" ||
      two === "<-" ||
      two === "?." ||
      two === "?:" ||
      two === "==" ||
      two === "!=" ||
      two === "<=" ||
      two === ">=" ||
      two === "&&" ||
      two === "||" ||
      two === "??" ||
      two === ".."
    ) {
      advance();
      advance();
      tokens.push({
        kind: "punct",
        value: two,
        line: startLine,
        col: startCol,
        offset: startOffset,
      });
      continue;
    }

    advance();
    tokens.push({
      kind: "punct",
      value: ch,
      line: startLine,
      col: startCol,
      offset: startOffset,
    });
  }

  tokens.push({ kind: "eof", value: "", line, col, offset: len });

  return tokens;
}

export function findMatchingDelimiter(
  tokens: readonly SourceToken[],
  openIndex: number,
  openVal: string,
  closeVal: string,
  limit: number = tokens.length,
): number {
  const bound = Math.min(limit, tokens.length);
  let depth = 0;

  for (let i = openIndex; i < bound; i += 1) {
    const t = tokens[i]!;

    if (t.kind === "punct" && t.value === openVal) {
      depth += 1;
    } else if (t.kind === "punct" && t.value === closeVal) {
      depth -= 1;

      if (depth === 0) return i;
    }
  }

  return Math.max(openIndex, bound - 1);
}

/** Skips a balanced generic `<...>` argument list, returning the index after the closing `>`. */
export function skipAngleBrackets(
  tokens: readonly SourceToken[],
  openIndex: number,
  limit: number = tokens.length,
): number {
  const bound = Math.min(limit, tokens.length);

  if (tokens[openIndex]?.value !== "<") return openIndex;
  let depth = 0;

  for (let i = openIndex; i < bound; i += 1) {
    const val = tokens[i]?.value;

    if (val === "<") depth += 1;
    else if (val === ">") {
      depth -= 1;

      if (depth === 0) return i + 1;
    }
  }

  return openIndex + 1;
}

/** Deterministically disambiguates duplicate IDs within a file (`base`, `base#2`, `base#3`, ...). */
export function makeUniqueId(base: string, seen: Map<string, number>): string {
  const count = (seen.get(base) ?? 0) + 1;
  seen.set(base, count);

  return count === 1 ? base : `${base}#${count}`;
}

export function sliceTokensText(
  tokens: readonly SourceToken[],
  start: number,
  endExclusive: number,
): string {
  const parts: string[] = [];

  for (let i = start; i < endExclusive && i < tokens.length; i += 1) {
    const tok = tokens[i]!;

    if (tok.kind === "eof") break;
    const prev = i > start ? tokens[i - 1] : null;

    const noSpaceBefore =
      !prev ||
      tok.value === "(" ||
      tok.value === ")" ||
      tok.value === "[" ||
      tok.value === "]" ||
      tok.value === "," ||
      tok.value === ";" ||
      tok.value === "." ||
      tok.value === "::" ||
      tok.value === "->" ||
      tok.value === "?" ||
      prev.value === "(" ||
      prev.value === "[" ||
      prev.value === "." ||
      prev.value === "::" ||
      prev.value === "->" ||
      prev.value === "!" ||
      prev.value === "&";

    parts.push(noSpaceBefore ? tok.value : ` ${tok.value}`);
  }

  return parts.join("").trim();
}
