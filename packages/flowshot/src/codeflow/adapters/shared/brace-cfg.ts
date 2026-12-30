import type { SourceSpan } from "../../core/ir.ts";
import { findMatchingDelimiter, sliceTokensText, type SourceToken } from "./brace-scanner.ts";
import type { GenericStmt, SimpleCallRef } from "./cfg-builder.ts";

export interface ResolvedBraceCall {
  readonly call: SimpleCallRef | null;
  readonly isAwait: boolean;
}

export interface BraceCfgLanguageConfig {
  readonly filePath: string;
  readonly switchKeywords: readonly string[];
  readonly loopKeywords: readonly string[];
  readonly tryKeywords: readonly string[];
  readonly catchKeywords: readonly string[];
  readonly throwKeywords: readonly string[];
  readonly awaitKeywords: readonly string[];
  readonly guardKeyword?: string | undefined;
  readonly allowBracelessControl?: boolean | undefined;
  readonly resolveCall: (
    tokens: readonly SourceToken[],
    start: number,
    end: number,
  ) => ResolvedBraceCall;
}

const makeSpan = (
  filePath: string,
  tokens: readonly SourceToken[],
  startIdx: number,
  endIdx: number,
): SourceSpan => {
  const first = tokens[Math.max(0, Math.min(startIdx, tokens.length - 1))];
  const last = tokens[Math.max(0, Math.min(endIdx, tokens.length - 1))];
  const startLine = first?.line ?? 1;
  const startCol = first?.col ?? 1;
  const endLine = Math.max(startLine, last?.line ?? startLine);
  const endCol = (last?.col ?? startCol) + (last?.value.length ?? 0);

  return { file: filePath, startLine, startCol, endLine, endCol };
};

const STATEMENT_BOUNDARY_KEYWORDS = new Set([
  "return",
  "throw",
  "break",
  "continue",
  "if",
  "for",
  "while",
  "switch",
  "when",
  "try",
]);

const findNextBrace = (
  tokens: readonly SourceToken[],
  start: number,
  end: number,
  allowBracelessControl: boolean,
): number => {
  let parenDepth = 0;
  let bracketDepth = 0;
  const startsWithParen = tokens[start]?.value === "(";
  let closedHeaderParen = false;

  for (let i = start; i < end; i += 1) {
    const tok = tokens[i]!;

    if (tok.kind === "punct") {
      if (tok.value === "(") parenDepth += 1;
      else if (tok.value === ")") {
        parenDepth = Math.max(0, parenDepth - 1);

        if (startsWithParen && parenDepth === 0 && bracketDepth === 0) closedHeaderParen = true;
      } else if (tok.value === "[") bracketDepth += 1;
      else if (tok.value === "]") bracketDepth = Math.max(0, bracketDepth - 1);
      else if (tok.value === "{" && parenDepth === 0 && bracketDepth === 0) return i;
      else if (tok.value === "}" && parenDepth === 0 && bracketDepth === 0) return -1;
      else if (allowBracelessControl && tok.value === ";" && parenDepth === 0 && bracketDepth === 0)
        return -1;
    } else if (
      allowBracelessControl &&
      parenDepth === 0 &&
      bracketDepth === 0 &&
      tok.kind === "ident" &&
      STATEMENT_BOUNDARY_KEYWORDS.has(tok.value)
    ) {
      return -1;
    } else if (
      allowBracelessControl &&
      closedHeaderParen &&
      parenDepth === 0 &&
      bracketDepth === 0 &&
      tok.kind === "ident" &&
      tok.value !== "else" &&
      tok.value !== "where" &&
      tok.value !== "throws"
    ) {
      // Braceless `if (cond) doSomething()` or `for (...) stmt` in Java/Kotlin
      return -1;
    }
  }

  return -1;
};

const findStatementEnd = (tokens: readonly SourceToken[], start: number, end: number): number => {
  let parenDepth = 0;
  let bracketDepth = 0;
  let braceDepth = 0;
  const startLine = tokens[start]?.line ?? 1;

  for (let i = start; i < end; i += 1) {
    const tok = tokens[i]!;

    if (tok.kind === "punct") {
      if (tok.value === "(") parenDepth += 1;
      else if (tok.value === ")") parenDepth = Math.max(0, parenDepth - 1);
      else if (tok.value === "[") bracketDepth += 1;
      else if (tok.value === "]") bracketDepth = Math.max(0, bracketDepth - 1);
      else if (tok.value === "{") braceDepth += 1;
      else if (tok.value === "}") {
        if (braceDepth === 0) return i;
        braceDepth -= 1;

        if (braceDepth === 0 && parenDepth === 0 && bracketDepth === 0) return i + 1;
      } else if (tok.value === ";" && parenDepth === 0 && bracketDepth === 0 && braceDepth === 0) {
        return i + 1;
      }
    }

    const next = tokens[i + 1];

    if (
      next !== undefined &&
      parenDepth === 0 &&
      bracketDepth === 0 &&
      braceDepth === 0 &&
      next.line > tok.line &&
      tok.line >= startLine &&
      tok.value !== "." &&
      tok.value !== "," &&
      tok.value !== "+" &&
      tok.value !== "-" &&
      tok.value !== "=" &&
      tok.value !== ":=" &&
      tok.value !== "&&" &&
      tok.value !== "||" &&
      tok.value !== "?" &&
      tok.value !== ":" &&
      next.value !== "." &&
      next.value !== "{" &&
      next.value !== ")"
    ) {
      return i + 1;
    }
  }

  return end;
};

/**
 * Shared deterministic statement-to-CFG parser for brace-delimited languages
 * (Go, Java, Kotlin, Swift).
 */
export function parseBraceStatements(
  tokens: readonly SourceToken[],
  rangeStart: number,
  rangeEnd: number,
  config: BraceCfgLanguageConfig,
): GenericStmt[] {
  const statements: GenericStmt[] = [];
  let i = rangeStart;

  const allowBraceless = Boolean(config.allowBracelessControl);

  while (i < rangeEnd) {
    const tok = tokens[i];

    if (tok === undefined || tok.kind === "eof") break;

    if (tok.kind === "punct" && (tok.value === ";" || tok.value === "}")) {
      i += 1;
      continue;
    }

    // Skip annotations / attributes like @Override, @Composable, @MainActor
    if (tok.kind === "punct" && tok.value === "@") {
      i += 1;

      if (tokens[i]?.kind === "ident") i += 1;

      if (tokens[i]?.value === "(") {
        i = findMatchingDelimiter(tokens, i, "(", ")", rangeEnd) + 1;
      }

      continue;
    }

    // Swift `guard <cond> else { <early-exit> }`
    if (
      config.guardKeyword !== undefined &&
      tok.kind === "ident" &&
      tok.value === config.guardKeyword
    ) {
      const openBrace = findNextBrace(tokens, i + 1, rangeEnd, allowBraceless);

      if (openBrace !== -1 && openBrace < rangeEnd) {
        const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}", rangeEnd);

        const cond = sliceTokensText(tokens, i + 1, openBrace)
          .replace(/\belse\s*$/, "")
          .trim();

        const elseBranch = parseBraceStatements(tokens, openBrace + 1, closeBrace, config);

        statements.push({
          kind: "if",
          condition: cond || "guard",
          span: makeSpan(config.filePath, tokens, i, closeBrace),
          thenBranch: [],
          elseBranch,
        });
        i = closeBrace + 1;
        continue;
      }
    }

    // `if ... { ... } else if ... { ... } else { ... }` (and braceless single-statement `if (cond) stmt;`)
    if (tok.kind === "ident" && tok.value === "if") {
      const openBrace = findNextBrace(tokens, i + 1, rangeEnd, allowBraceless);

      if (openBrace !== -1 && openBrace < rangeEnd) {
        const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}", rangeEnd);
        const cond = sliceTokensText(tokens, i + 1, openBrace).replace(/^\((.*)\)$/, "$1");
        const thenBranch = parseBraceStatements(tokens, openBrace + 1, closeBrace, config);
        let cur = closeBrace + 1;
        let elseBranch: GenericStmt[] = [];

        if (cur < rangeEnd && tokens[cur]?.kind === "ident" && tokens[cur]?.value === "else") {
          cur += 1;

          if (cur < rangeEnd && tokens[cur]?.kind === "ident" && tokens[cur]?.value === "if") {
            const nestedEnd = findNextBrace(tokens, cur + 1, rangeEnd, allowBraceless);

            if (nestedEnd !== -1) {
              // Find end of full else-if chain
              let chainEnd = findMatchingDelimiter(tokens, nestedEnd, "{", "}", rangeEnd) + 1;

              while (
                chainEnd < rangeEnd &&
                tokens[chainEnd]?.kind === "ident" &&
                tokens[chainEnd]?.value === "else"
              ) {
                const b = findNextBrace(tokens, chainEnd + 1, rangeEnd, allowBraceless);

                if (b === -1) break;
                chainEnd = findMatchingDelimiter(tokens, b, "{", "}", rangeEnd) + 1;
              }

              elseBranch = parseBraceStatements(tokens, cur, Math.min(chainEnd, rangeEnd), config);
              cur = Math.min(chainEnd, rangeEnd);
            } else {
              const singleEnd = findStatementEnd(tokens, cur, rangeEnd);
              elseBranch = parseBraceStatements(tokens, cur, singleEnd, config);
              cur = singleEnd;
            }
          } else if (cur < rangeEnd && tokens[cur]?.value === "{") {
            const elseClose = findMatchingDelimiter(tokens, cur, "{", "}", rangeEnd);
            elseBranch = parseBraceStatements(tokens, cur + 1, elseClose, config);
            cur = elseClose + 1;
          } else if (cur < rangeEnd) {
            const singleEnd = findStatementEnd(tokens, cur, rangeEnd);
            elseBranch = parseBraceStatements(tokens, cur, singleEnd, config);
            cur = singleEnd;
          }
        }

        statements.push({
          kind: "if",
          condition: cond || "condition",
          span: makeSpan(config.filePath, tokens, i, cur - 1),
          thenBranch,
          elseBranch,
        });
        i = cur;
        continue;
      }

      if (tokens[i + 1]?.value === "(") {
        const closeCond = findMatchingDelimiter(tokens, i + 1, "(", ")", rangeEnd);
        const cond = sliceTokensText(tokens, i + 2, closeCond);
        const stmtStart = closeCond + 1;
        const stmtEnd = findStatementEnd(tokens, stmtStart, rangeEnd);
        const thenBranch = parseBraceStatements(tokens, stmtStart, stmtEnd, config);

        statements.push({
          kind: "if",
          condition: cond || "condition",
          span: makeSpan(config.filePath, tokens, i, Math.max(stmtStart, stmtEnd - 1)),
          thenBranch,
          elseBranch: [],
        });
        i = Math.max(i + 1, stmtEnd);
        continue;
      }
    }

    // `switch` / `when` / `select`
    if (tok.kind === "ident" && config.switchKeywords.includes(tok.value)) {
      const openBrace = findNextBrace(tokens, i + 1, rangeEnd, allowBraceless);

      if (openBrace !== -1 && openBrace < rangeEnd) {
        const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}", rangeEnd);
        const expr = sliceTokensText(tokens, i + 1, openBrace).replace(/^\((.*)\)$/, "$1");

        const cases: {
          readonly label: string;
          readonly isDefault: boolean;
          readonly body: readonly GenericStmt[];
        }[] = [];

        let cur = openBrace + 1;

        while (cur < closeBrace) {
          const ct = tokens[cur];

          if (ct === undefined) break;

          if (ct.kind === "ident" && (ct.value === "case" || ct.value === "default")) {
            const isDefault = ct.value === "default";
            let colonIdx = cur + 1;

            while (
              colonIdx < closeBrace &&
              tokens[colonIdx]?.value !== ":" &&
              tokens[colonIdx]?.value !== "->"
            ) {
              colonIdx += 1;
            }

            const label = isDefault
              ? "default"
              : sliceTokensText(tokens, cur + 1, colonIdx) || "case";

            let bodyEnd = colonIdx + 1;
            let depth = 0;

            while (bodyEnd < closeBrace) {
              const bt = tokens[bodyEnd]!;

              if (bt.value === "{") depth += 1;
              else if (bt.value === "}") depth = Math.max(0, depth - 1);
              else if (
                depth === 0 &&
                bt.kind === "ident" &&
                (bt.value === "case" || bt.value === "default")
              ) {
                break;
              }

              bodyEnd += 1;
            }

            cases.push({
              label,
              isDefault,
              body: parseBraceStatements(tokens, colonIdx + 1, bodyEnd, config),
            });
            cur = bodyEnd;
            continue;
          }

          // Kotlin `when` arrow arms: `expr -> stmt` or `else -> stmt`
          let arrowIdx = cur;
          let depth = 0;

          while (arrowIdx < closeBrace) {
            const bt = tokens[arrowIdx]!;

            if (bt.value === "(" || bt.value === "{") depth += 1;
            else if (bt.value === ")" || bt.value === "}") depth = Math.max(0, depth - 1);
            else if (depth === 0 && bt.value === "->") break;
            else if (depth === 0 && bt.line > ct.line) {
              arrowIdx = closeBrace;
              break;
            }

            arrowIdx += 1;
          }

          if (arrowIdx < closeBrace && tokens[arrowIdx]?.value === "->") {
            const label = sliceTokensText(tokens, cur, arrowIdx);
            const isDefault = label === "else";
            const afterArrow = arrowIdx + 1;

            if (tokens[afterArrow]?.value === "{") {
              const armClose = findMatchingDelimiter(tokens, afterArrow, "{", "}", closeBrace);
              cases.push({
                label: label || "branch",
                isDefault,
                body: parseBraceStatements(tokens, afterArrow + 1, armClose, config),
              });
              cur = armClose + 1;
            } else {
              const stmtEnd = findStatementEnd(tokens, afterArrow, closeBrace);
              cases.push({
                label: label || "branch",
                isDefault,
                body: parseBraceStatements(tokens, afterArrow, stmtEnd, config),
              });
              cur = stmtEnd;
            }

            continue;
          }

          cur += 1;
        }

        statements.push({
          kind: "switch",
          expression: expr || tok.value,
          span: makeSpan(config.filePath, tokens, i, closeBrace),
          cases,
        });
        i = closeBrace + 1;
        continue;
      }
    }

    // Loops (`for`, `while`, `repeat`)
    if (tok.kind === "ident" && config.loopKeywords.includes(tok.value)) {
      const openBrace = findNextBrace(tokens, i + 1, rangeEnd, allowBraceless);

      if (openBrace !== -1 && openBrace < rangeEnd) {
        const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}", rangeEnd);
        const header = sliceTokensText(tokens, i, openBrace);
        const body = parseBraceStatements(tokens, openBrace + 1, closeBrace, config);

        statements.push({
          kind: "loop",
          header: header || tok.value,
          span: makeSpan(config.filePath, tokens, i, closeBrace),
          body,
        });
        i = closeBrace + 1;
        continue;
      }
    }

    // `try` / Swift `do { ... } catch ...`
    if (tok.kind === "ident" && config.tryKeywords.includes(tok.value)) {
      const openBrace = findNextBrace(tokens, i + 1, rangeEnd, allowBraceless);

      if (openBrace !== -1 && openBrace < rangeEnd) {
        const closeBrace = findMatchingDelimiter(tokens, openBrace, "{", "}", rangeEnd);
        const tryBody = parseBraceStatements(tokens, openBrace + 1, closeBrace, config);
        let cur = closeBrace + 1;
        let catchBody: GenericStmt[] = [];
        let catchLabel: string | null = null;
        let catchSpan: SourceSpan | null = null;
        let finallyBody: GenericStmt[] = [];
        let finallySpan: SourceSpan | null = null;

        while (
          cur < rangeEnd &&
          tokens[cur]?.kind === "ident" &&
          config.catchKeywords.includes(tokens[cur]!.value)
        ) {
          const catchStart = cur;
          const cbOpen = findNextBrace(tokens, cur + 1, rangeEnd, allowBraceless);

          if (cbOpen === -1) break;
          const cbClose = findMatchingDelimiter(tokens, cbOpen, "{", "}", rangeEnd);
          catchLabel = sliceTokensText(tokens, catchStart, cbOpen) || "catch";
          catchSpan = makeSpan(config.filePath, tokens, catchStart, cbClose);
          catchBody.push(...parseBraceStatements(tokens, cbOpen + 1, cbClose, config));
          cur = cbClose + 1;
        }

        if (cur < rangeEnd && tokens[cur]?.kind === "ident" && tokens[cur]?.value === "finally") {
          const finStart = cur;
          const finOpen = findNextBrace(tokens, cur + 1, rangeEnd, allowBraceless);

          if (finOpen !== -1) {
            const finClose = findMatchingDelimiter(tokens, finOpen, "{", "}", rangeEnd);
            finallySpan = makeSpan(config.filePath, tokens, finStart, finClose);
            finallyBody = parseBraceStatements(tokens, finOpen + 1, finClose, config);
            cur = finClose + 1;
          }
        }

        statements.push({
          kind: "try",
          span: makeSpan(config.filePath, tokens, i, cur - 1),
          tryBody,
          catchLabel,
          catchSpan,
          catchBody,
          finallySpan,
          finallyBody,
        });
        i = cur;
        continue;
      }
    }

    // `return`
    if (tok.kind === "ident" && tok.value === "return") {
      const stmtEnd = findStatementEnd(tokens, i, rangeEnd);
      const label = sliceTokensText(tokens, i, stmtEnd);
      const { call, isAwait } = config.resolveCall(tokens, i + 1, stmtEnd);

      statements.push({
        kind: "return",
        label: label || "return",
        span: makeSpan(config.filePath, tokens, i, stmtEnd - 1),
        call,
        isAwait,
      });
      i = stmtEnd;
      continue;
    }

    // `throw` / `panic`
    if (tok.kind === "ident" && config.throwKeywords.includes(tok.value)) {
      const stmtEnd = findStatementEnd(tokens, i, rangeEnd);
      const label = sliceTokensText(tokens, i, stmtEnd);

      statements.push({
        kind: "throw",
        label: label || tok.value,
        span: makeSpan(config.filePath, tokens, i, stmtEnd - 1),
      });
      i = stmtEnd;
      continue;
    }

    if (tok.kind === "ident" && tok.value === "break") {
      const stmtEnd = findStatementEnd(tokens, i, rangeEnd);
      statements.push({ kind: "break", span: makeSpan(config.filePath, tokens, i, stmtEnd - 1) });
      i = stmtEnd;
      continue;
    }

    if (tok.kind === "ident" && tok.value === "continue") {
      const stmtEnd = findStatementEnd(tokens, i, rangeEnd);
      statements.push({
        kind: "continue",
        span: makeSpan(config.filePath, tokens, i, stmtEnd - 1),
      });
      i = stmtEnd;
      continue;
    }

    // Regular process / call statement
    const stmtEnd = findStatementEnd(tokens, i, rangeEnd);
    const label = sliceTokensText(tokens, i, stmtEnd);

    if (label.length > 0) {
      const { call, isAwait } = config.resolveCall(tokens, i, stmtEnd);

      statements.push({
        kind: "process",
        label,
        span: makeSpan(config.filePath, tokens, i, stmtEnd - 1),
        call,
        isAwait,
      });
    }

    i = Math.max(i + 1, stmtEnd);
  }

  return statements;
}
