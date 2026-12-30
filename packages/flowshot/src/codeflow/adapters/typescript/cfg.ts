import ts from "ts-ast";
import type {
  CfgEdge,
  CfgEdgeKind,
  CfgNode,
  CfgNodeKind,
  ControlFlowGraph,
  SourceSpan,
} from "../../core/ir.ts";
import { makeCfgEdgeId, makeCfgNodeId } from "../../core/id.ts";

export interface ResolvedCallInfo {
  readonly symbolId: string | null;
  readonly displayName: string;
}

export type CallResolver = (node: ts.CallExpression | ts.NewExpression) => ResolvedCallInfo | null;

interface PendingExit {
  readonly nodeId: string;
  readonly edgeKind: CfgEdgeKind;
  readonly label: string | null;
}

interface LoopContext {
  readonly continueTargetId: string;
  readonly breakExits: PendingExit[];
  readonly deferredContinues: PendingExit[];
  readonly isDoWhile: boolean;
}

interface SwitchContext {
  readonly breakExits: PendingExit[];
}

interface TryContext {
  readonly throwSites: string[];
  readonly hasCatch: boolean;
}

export interface BuildCfgInput {
  readonly symbolId: string;
  readonly qualifiedName: string;
  readonly parameters: readonly string[];
  readonly body: ts.ConciseBody;
  readonly sourceFile: ts.SourceFile;
  readonly filePath: string;
  readonly resolveCall: CallResolver;
}

function getSpan(node: ts.Node, sourceFile: ts.SourceFile, filePath: string): SourceSpan {
  const start = sourceFile.getLineAndCharacterOfPosition(node.getStart(sourceFile));
  const end = sourceFile.getLineAndCharacterOfPosition(node.getEnd());

  return {
    file: filePath,
    startLine: start.line + 1,
    startCol: start.character + 1,
    endLine: end.line + 1,
    endCol: end.character + 1,
  };
}

function compactText(raw: string, maxLen = 58): string {
  const collapsed = raw.replace(/\s+/g, " ").trim();

  if (collapsed.length <= maxLen) {
    return collapsed;
  }

  return `${collapsed.slice(0, maxLen - 1).trimEnd()}…`;
}

function nodeText(node: ts.Node, sourceFile: ts.SourceFile): string {
  return node.getText(sourceFile).replace(/\s+/g, " ").trim();
}

interface PrimaryCallMatch {
  readonly isAwait: boolean;
  readonly callNode: ts.CallExpression | ts.NewExpression | null;
  readonly resolved: ResolvedCallInfo | null;
}

function findPrimaryCall(expr: ts.Node, resolveCall: CallResolver): PrimaryCallMatch {
  let isAwait = false;
  let firstCall: ts.CallExpression | ts.NewExpression | null = null;
  let firstResolved: ResolvedCallInfo | null = null;
  let bestInternalCall: ts.CallExpression | ts.NewExpression | null = null;
  let bestInternalResolved: ResolvedCallInfo | null = null;

  const visit = (n: ts.Node): void => {
    // Do not descend into nested function bodies when inspecting a statement's direct calls
    if (
      n !== expr &&
      (ts.isFunctionExpression(n) ||
        ts.isArrowFunction(n) ||
        ts.isFunctionDeclaration(n) ||
        ts.isClassExpression(n))
    ) {
      return;
    }

    if (ts.isAwaitExpression(n)) {
      isAwait = true;
    }

    if (ts.isCallExpression(n) || ts.isNewExpression(n)) {
      const resolved = resolveCall(n);

      if (!firstCall) {
        firstCall = n;
        firstResolved = resolved;
      }

      if (resolved?.symbolId && !bestInternalCall) {
        bestInternalCall = n;
        bestInternalResolved = resolved;
      }
    }

    ts.forEachChild(n, visit);
  };

  visit(expr);

  return {
    isAwait,
    callNode: bestInternalCall ?? firstCall,
    resolved: bestInternalResolved ?? firstResolved,
  };
}

export function buildControlFlowGraph(input: BuildCfgInput): ControlFlowGraph {
  const { symbolId, qualifiedName, parameters, body, sourceFile, filePath, resolveCall } = input;

  const nodes: CfgNode[] = [];
  const edges: CfgEdge[] = [];
  const edgeDedup = new Set<string>();
  const loopStack: LoopContext[] = [];
  const breakStack: Array<LoopContext | SwitchContext> = [];
  const tryStack: TryContext[] = [];

  const addNode = (
    kind: CfgNodeKind,
    label: string,
    node: ts.Node | null,
    opts?: {
      detail?: string | null;
      calleeSymbolId?: string | null;
      calleeName?: string | null;
    },
  ): string => {
    const id = makeCfgNodeId(symbolId, nodes.length, kind);
    nodes.push({
      id,
      kind,
      label: compactText(label, 64),
      detail: opts?.detail ?? (node ? nodeText(node, sourceFile) : null),
      calleeSymbolId: opts?.calleeSymbolId ?? null,
      calleeName: opts?.calleeName ?? null,
      span: node ? getSpan(node, sourceFile, filePath) : null,
    });

    return id;
  };

  const addEdge = (from: string, to: string, kind: CfgEdgeKind, label: string | null): void => {
    const dedupKey = `${from}=>${to}|${kind}|${label ?? ""}`;

    if (edgeDedup.has(dedupKey)) {
      return;
    }

    edgeDedup.add(dedupKey);
    edges.push({
      id: makeCfgEdgeId(from, to, kind, edges.length),
      from,
      to,
      kind,
      label,
    });
  };

  const connectPending = (exits: readonly PendingExit[], targetId: string): void => {
    for (const exit of exits) {
      addEdge(exit.nodeId, targetId, exit.edgeKind, exit.label);
    }
  };

  const shortParamNames = parameters.map((p) => p.split(":")[0]?.trim() || p);
  const paramSummary = shortParamNames.length > 0 ? `(${shortParamNames.join(", ")})` : "()";
  const fullSig = `${qualifiedName}(${parameters.join(", ")})`;

  const entryId = addNode("entry", `Start ${qualifiedName}${paramSummary}`, body, {
    detail: fullSig,
  });

  // Exit node is created at the end so its node index is cleanly last,
  // while return/throw statements collect pending exit edges here.
  const pendingReturns: PendingExit[] = [];
  const pendingUncaughtThrows: PendingExit[] = [];

  const processStatements = (
    statements: readonly ts.Statement[],
    incoming: readonly PendingExit[],
  ): PendingExit[] => {
    let current = [...incoming];

    for (const stmt of statements) {
      if (current.length === 0) {
        // Dead code after unconditional return/throw/break/continue
        break;
      }

      current = processStatement(stmt, current);
    }

    return current;
  };

  const processStatement = (
    stmt: ts.Statement,
    incoming: readonly PendingExit[],
  ): PendingExit[] => {
    if (ts.isEmptyStatement(stmt)) {
      return [...incoming];
    }

    if (ts.isBlock(stmt)) {
      return processStatements(stmt.statements, incoming);
    }

    if (ts.isIfStatement(stmt)) {
      const condText = compactText(nodeText(stmt.expression, sourceFile), 52);
      const callInfo = findPrimaryCall(stmt.expression, resolveCall);

      const decisionId = addNode("decision", `${condText}?`, stmt.expression, {
        detail: `if (${nodeText(stmt.expression, sourceFile)})`,
        calleeSymbolId: callInfo.resolved?.symbolId ?? null,
        calleeName: callInfo.resolved?.displayName ?? null,
      });

      connectPending(incoming, decisionId);

      const thenExits = processStatement(stmt.thenStatement, [
        { nodeId: decisionId, edgeKind: "true", label: "true" },
      ]);

      const elseExits = stmt.elseStatement
        ? processStatement(stmt.elseStatement, [
            { nodeId: decisionId, edgeKind: "false", label: "false" },
          ])
        : [{ nodeId: decisionId, edgeKind: "false", label: "false" } satisfies PendingExit];

      return [...thenExits, ...elseExits];
    }

    if (ts.isSwitchStatement(stmt)) {
      const exprText = compactText(nodeText(stmt.expression, sourceFile), 48);

      const switchId = addNode("switch", `switch (${exprText})`, stmt.expression, {
        detail: `switch (${nodeText(stmt.expression, sourceFile)})`,
      });

      connectPending(incoming, switchId);

      const switchCtx: SwitchContext = { breakExits: [] };
      breakStack.push(switchCtx);

      let fallthrough: PendingExit[] = [];
      let hasDefault = false;

      for (const clause of stmt.caseBlock.clauses) {
        if (ts.isDefaultClause(clause)) {
          hasDefault = true;

          const clauseEntry: PendingExit = {
            nodeId: switchId,
            edgeKind: "default",
            label: "default",
          };

          fallthrough = processStatements(clause.statements, [...fallthrough, clauseEntry]);
        } else {
          const caseExpr = compactText(nodeText(clause.expression, sourceFile), 28);

          const clauseEntry: PendingExit = {
            nodeId: switchId,
            edgeKind: "case",
            label: `case ${caseExpr}`,
          };

          fallthrough = processStatements(clause.statements, [...fallthrough, clauseEntry]);
        }
      }

      breakStack.pop();

      const exits: PendingExit[] = [...switchCtx.breakExits, ...fallthrough];

      if (!hasDefault) {
        exits.push({ nodeId: switchId, edgeKind: "default", label: "no match" });
      }

      return exits;
    }

    if (
      ts.isForStatement(stmt) ||
      ts.isForOfStatement(stmt) ||
      ts.isForInStatement(stmt) ||
      ts.isWhileStatement(stmt)
    ) {
      let headerLabel: string;

      if (ts.isWhileStatement(stmt)) {
        headerLabel = `while (${compactText(nodeText(stmt.expression, sourceFile), 46)})`;
      } else if (ts.isForOfStatement(stmt)) {
        const prefix = stmt.awaitModifier ? "for await" : "for";
        headerLabel = `${prefix} (${compactText(nodeText(stmt.initializer, sourceFile), 24)} of ${compactText(nodeText(stmt.expression, sourceFile), 24)})`;
      } else if (ts.isForInStatement(stmt)) {
        headerLabel = `for (${compactText(nodeText(stmt.initializer, sourceFile), 24)} in ${compactText(nodeText(stmt.expression, sourceFile), 24)})`;
      } else {
        const initText = stmt.initializer
          ? compactText(nodeText(stmt.initializer, sourceFile), 20)
          : "";

        const condText = stmt.condition
          ? compactText(nodeText(stmt.condition, sourceFile), 22)
          : "";

        const incText = stmt.incrementor
          ? compactText(nodeText(stmt.incrementor, sourceFile), 16)
          : "";

        headerLabel = `for (${initText}; ${condText}; ${incText})`;
      }

      const loopId = addNode("loop", headerLabel, stmt, { detail: headerLabel });
      connectPending(incoming, loopId);

      const loopCtx: LoopContext = {
        continueTargetId: loopId,
        breakExits: [],
        deferredContinues: [],
        isDoWhile: false,
      };

      loopStack.push(loopCtx);
      breakStack.push(loopCtx);

      const bodyExits = processStatement(stmt.statement, [
        {
          nodeId: loopId,
          edgeKind: "loop-body",
          label: ts.isWhileStatement(stmt) ? "true" : "next",
        },
      ]);

      loopStack.pop();
      breakStack.pop();

      for (const bodyExit of bodyExits) {
        addEdge(bodyExit.nodeId, loopId, "loop-back", bodyExit.label ?? "repeat");
      }

      return [
        {
          nodeId: loopId,
          edgeKind: "loop-exit",
          label: ts.isWhileStatement(stmt) ? "false" : "done",
        },
        ...loopCtx.breakExits,
      ];
    }

    if (ts.isDoStatement(stmt)) {
      const doEntryId = addNode("process", "do loop", stmt, { detail: "do { ... } while (...)" });
      connectPending(incoming, doEntryId);

      const loopCtx: LoopContext = {
        continueTargetId: doEntryId,
        breakExits: [],
        deferredContinues: [],
        isDoWhile: true,
      };

      loopStack.push(loopCtx);
      breakStack.push(loopCtx);

      const bodyExits = processStatement(stmt.statement, [
        { nodeId: doEntryId, edgeKind: "normal", label: null },
      ]);

      loopStack.pop();
      breakStack.pop();

      const condLabel = `while (${compactText(nodeText(stmt.expression, sourceFile), 46)})?`;
      const condId = addNode("loop", condLabel, stmt.expression, { detail: condLabel });
      connectPending([...bodyExits, ...loopCtx.deferredContinues], condId);
      addEdge(condId, doEntryId, "loop-back", "true");

      return [{ nodeId: condId, edgeKind: "loop-exit", label: "false" }, ...loopCtx.breakExits];
    }

    if (ts.isTryStatement(stmt)) {
      const tryId = addNode("try", "try", stmt.tryBlock, { detail: "try { ... }" });
      connectPending(incoming, tryId);

      const tryCtx: TryContext = {
        throwSites: [],
        hasCatch: Boolean(stmt.catchClause),
      };

      tryStack.push(tryCtx);

      const tryNormalExits = processStatements(stmt.tryBlock.statements, [
        { nodeId: tryId, edgeKind: "normal", label: null },
      ]);

      tryStack.pop();

      let catchExits: PendingExit[] = [];

      if (stmt.catchClause) {
        const catchVar = stmt.catchClause.variableDeclaration
          ? nodeText(stmt.catchClause.variableDeclaration, sourceFile)
          : "";

        const catchLabel = catchVar ? `catch (${catchVar})` : "catch";
        const catchId = addNode("catch", catchLabel, stmt.catchClause, { detail: catchLabel });

        if (tryCtx.throwSites.length > 0) {
          for (const throwNodeId of tryCtx.throwSites) {
            addEdge(throwNodeId, catchId, "catch", "throws");
          }
        } else {
          addEdge(tryId, catchId, "catch", "on error");
        }

        catchExits = processStatements(stmt.catchClause.block.statements, [
          { nodeId: catchId, edgeKind: "normal", label: null },
        ]);
      }

      const combinedExits = [...tryNormalExits, ...catchExits];

      if (stmt.finallyBlock) {
        const finallyId = addNode("finally", "finally", stmt.finallyBlock, { detail: "finally" });

        if (combinedExits.length > 0) {
          connectPending(combinedExits, finallyId);
        } else {
          addEdge(tryId, finallyId, "finally", "finally");
        }

        return processStatements(stmt.finallyBlock.statements, [
          { nodeId: finallyId, edgeKind: "normal", label: null },
        ]);
      }

      return combinedExits;
    }

    if (ts.isReturnStatement(stmt)) {
      let current = [...incoming];

      if (stmt.expression) {
        const callInfo = findPrimaryCall(stmt.expression, resolveCall);

        if (callInfo.callNode && (callInfo.isAwait || callInfo.resolved?.symbolId)) {
          const callKind: CfgNodeKind = callInfo.isAwait ? "await" : "call";
          const callText = compactText(nodeText(stmt.expression, sourceFile), 56);

          const callNodeId = addNode(callKind, callText, stmt.expression, {
            calleeSymbolId: callInfo.resolved?.symbolId ?? null,
            calleeName: callInfo.resolved?.displayName ?? null,
          });

          connectPending(current, callNodeId);
          current = [{ nodeId: callNodeId, edgeKind: "normal", label: null }];
        }
      }

      const retLabel = stmt.expression
        ? `return ${compactText(nodeText(stmt.expression, sourceFile), 48)}`
        : "return";

      const retId = addNode("return", retLabel, stmt);
      connectPending(current, retId);
      pendingReturns.push({ nodeId: retId, edgeKind: "return", label: null });

      return [];
    }

    if (ts.isThrowStatement(stmt)) {
      const throwLabel = `throw ${compactText(nodeText(stmt.expression, sourceFile), 48)}`;
      const throwId = addNode("throw", throwLabel, stmt);
      connectPending(incoming, throwId);

      const enclosingTry = [...tryStack].reverse().find((ctx) => ctx.hasCatch);

      if (enclosingTry) {
        enclosingTry.throwSites.push(throwId);
      } else {
        pendingUncaughtThrows.push({ nodeId: throwId, edgeKind: "throw", label: "throws" });
      }

      return [];
    }

    if (ts.isBreakStatement(stmt)) {
      const target = breakStack[breakStack.length - 1];

      if (target) {
        for (const inc of incoming) {
          target.breakExits.push({
            nodeId: inc.nodeId,
            edgeKind: inc.edgeKind,
            label: inc.label ? `${inc.label} · break` : "break",
          });
        }
      }

      return [];
    }

    if (ts.isContinueStatement(stmt)) {
      const target = loopStack[loopStack.length - 1];

      if (target) {
        if (target.isDoWhile) {
          for (const inc of incoming) {
            target.deferredContinues.push({
              nodeId: inc.nodeId,
              edgeKind: "loop-back",
              label: inc.label ? `${inc.label} · continue` : "continue",
            });
          }
        } else {
          for (const inc of incoming) {
            addEdge(
              inc.nodeId,
              target.continueTargetId,
              "loop-back",
              inc.label ? `${inc.label} · continue` : "continue",
            );
          }
        }
      }

      return [];
    }

    if (ts.isVariableStatement(stmt) || ts.isExpressionStatement(stmt)) {
      const rawText = nodeText(stmt, sourceFile).replace(/;$/, "");
      const callInfo = findPrimaryCall(stmt, resolveCall);

      let kind: CfgNodeKind = "process";

      if (callInfo.isAwait) {
        kind = "await";
      } else if (callInfo.callNode) {
        kind = "call";
      }

      const id = addNode(kind, compactText(rawText, 58), stmt, {
        detail: rawText,
        calleeSymbolId: callInfo.resolved?.symbolId ?? null,
        calleeName: callInfo.resolved?.displayName ?? null,
      });

      connectPending(incoming, id);

      return [{ nodeId: id, edgeKind: "normal", label: null }];
    }

    // Fallback for declarations (local functions, type aliases, etc.)
    if (ts.isTypeAliasDeclaration(stmt) || ts.isInterfaceDeclaration(stmt)) {
      return [...incoming];
    }

    const fallbackText = compactText(nodeText(stmt, sourceFile), 56);
    const fallbackId = addNode("process", fallbackText, stmt);
    connectPending(incoming, fallbackId);

    return [{ nodeId: fallbackId, edgeKind: "normal", label: null }];
  };

  let tailExits: PendingExit[];

  if (ts.isBlock(body)) {
    tailExits = processStatements(body.statements, [
      { nodeId: entryId, edgeKind: "normal", label: null },
    ]);
  } else {
    // Concise arrow function body: `(x) => expr`
    let current: PendingExit[] = [{ nodeId: entryId, edgeKind: "normal", label: null }];
    const callInfo = findPrimaryCall(body, resolveCall);

    if (callInfo.callNode && (callInfo.isAwait || callInfo.resolved?.symbolId)) {
      const callKind: CfgNodeKind = callInfo.isAwait ? "await" : "call";

      const callNodeId = addNode(callKind, compactText(nodeText(body, sourceFile), 56), body, {
        calleeSymbolId: callInfo.resolved?.symbolId ?? null,
        calleeName: callInfo.resolved?.displayName ?? null,
      });

      connectPending(current, callNodeId);
      current = [{ nodeId: callNodeId, edgeKind: "normal", label: null }];
    }

    const retId = addNode("return", `return ${compactText(nodeText(body, sourceFile), 48)}`, body);
    connectPending(current, retId);
    pendingReturns.push({ nodeId: retId, edgeKind: "return", label: null });
    tailExits = [];
  }

  const exitId = addNode("exit", "End", null, { detail: `Exit ${qualifiedName}` });
  connectPending(tailExits, exitId);
  connectPending(pendingReturns, exitId);
  connectPending(pendingUncaughtThrows, exitId);

  return {
    symbolId,
    entryNodeId: entryId,
    exitNodeId: exitId,
    nodes,
    edges,
  };
}
