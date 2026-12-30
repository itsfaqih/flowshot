import { makeCfgEdgeId, makeCfgNodeId } from "../../core/id.ts";
import type {
  CfgEdge,
  CfgEdgeKind,
  CfgNode,
  CfgNodeKind,
  ControlFlowGraph,
  SourceSpan,
} from "../../core/ir.ts";

export interface SimpleCallRef {
  readonly symbolId: string | null;
  readonly name: string;
}

export type GenericStmt =
  | {
      readonly kind: "process";
      readonly label: string;
      readonly detail?: string;
      readonly span: SourceSpan;
      readonly call?: SimpleCallRef | null;
      readonly isAwait?: boolean;
    }
  | {
      readonly kind: "if";
      readonly condition: string;
      readonly span: SourceSpan;
      readonly thenBranch: readonly GenericStmt[];
      readonly elseBranch: readonly GenericStmt[];
    }
  | {
      readonly kind: "switch";
      readonly expression: string;
      readonly span: SourceSpan;
      readonly cases: readonly {
        readonly label: string;
        readonly isDefault: boolean;
        readonly body: readonly GenericStmt[];
      }[];
    }
  | {
      readonly kind: "loop";
      readonly header: string;
      readonly span: SourceSpan;
      readonly body: readonly GenericStmt[];
      readonly isDoWhile?: boolean;
    }
  | {
      readonly kind: "try";
      readonly span: SourceSpan;
      readonly tryBody: readonly GenericStmt[];
      readonly catchLabel?: string | null;
      readonly catchSpan?: SourceSpan | null;
      readonly catchBody: readonly GenericStmt[];
      readonly finallySpan?: SourceSpan | null;
      readonly finallyBody: readonly GenericStmt[];
    }
  | {
      readonly kind: "return";
      readonly label: string;
      readonly span: SourceSpan;
      readonly call?: SimpleCallRef | null;
      readonly isAwait?: boolean;
    }
  | {
      readonly kind: "throw";
      readonly label: string;
      readonly span: SourceSpan;
    }
  | {
      readonly kind: "break";
      readonly span: SourceSpan;
    }
  | {
      readonly kind: "continue";
      readonly span: SourceSpan;
    };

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

function compactText(raw: string, maxLen = 62): string {
  const collapsed = raw.replace(/\s+/g, " ").trim();

  if (collapsed.length <= maxLen) return collapsed;

  return `${collapsed.slice(0, maxLen - 1).trimEnd()}…`;
}

export function buildGenericCfg(input: {
  readonly symbolId: string;
  readonly qualifiedName: string;
  readonly parameters: readonly string[];
  readonly statements: readonly GenericStmt[];
  readonly span: SourceSpan;
}): ControlFlowGraph {
  const { symbolId, qualifiedName, parameters, statements, span } = input;
  const nodes: CfgNode[] = [];
  const edges: CfgEdge[] = [];
  const edgeDedup = new Set<string>();
  const loopStack: LoopContext[] = [];
  const breakStack: Array<LoopContext | SwitchContext> = [];
  const tryStack: TryContext[] = [];

  const addNode = (
    kind: CfgNodeKind,
    label: string,
    nodeSpan: SourceSpan | null,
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
      detail: opts?.detail ?? label,
      calleeSymbolId: opts?.calleeSymbolId ?? null,
      calleeName: opts?.calleeName ?? null,
      span: nodeSpan,
    });

    return id;
  };

  const addEdge = (from: string, to: string, kind: CfgEdgeKind, label: string | null = null) => {
    const key = `${from}->${to}:${kind}:${label ?? ""}`;

    if (edgeDedup.has(key)) return;
    edgeDedup.add(key);
    edges.push({
      id: makeCfgEdgeId(from, to, kind, edges.length),
      from,
      to,
      kind,
      label: label ? compactText(label, 34) : null,
    });
  };

  const connectIncoming = (incoming: readonly PendingExit[], targetId: string) => {
    for (const exit of incoming) {
      addEdge(exit.nodeId, targetId, exit.edgeKind, exit.label);
    }
  };

  const recordThrowSite = (nodeId: string) => {
    const activeTry = tryStack[tryStack.length - 1];

    if (activeTry?.hasCatch) {
      activeTry.throwSites.push(nodeId);
    }
  };

  const entryLabel = `Start: ${qualifiedName}(${parameters.slice(0, 3).join(", ")}${parameters.length > 3 ? ", …" : ""})`;

  const entryNodeId = addNode("entry", entryLabel, span, {
    detail: `${qualifiedName}(${parameters.join(", ")})`,
  });

  const returnExits: PendingExit[] = [];
  const uncaughtThrowExits: PendingExit[] = [];

  const processList = (
    stmts: readonly GenericStmt[],
    incoming: readonly PendingExit[],
  ): PendingExit[] => {
    let current = [...incoming];

    for (const stmt of stmts) {
      if (current.length === 0) break;
      current = processStmt(stmt, current);
    }

    return current;
  };

  const processStmt = (stmt: GenericStmt, incoming: readonly PendingExit[]): PendingExit[] => {
    switch (stmt.kind) {
      case "process": {
        const nodeKind: CfgNodeKind = stmt.isAwait
          ? "await"
          : stmt.call?.symbolId
            ? "call"
            : "process";

        const id = addNode(nodeKind, stmt.label, stmt.span, {
          detail: stmt.detail ?? stmt.label,
          calleeSymbolId: stmt.call?.symbolId ?? null,
          calleeName: stmt.call?.name ?? null,
        });

        connectIncoming(incoming, id);

        if (stmt.call || stmt.isAwait) {
          recordThrowSite(id);
        }

        return [{ nodeId: id, edgeKind: "normal", label: null }];
      }

      case "return": {
        let current = [...incoming];

        if (stmt.call?.symbolId) {
          const callId = addNode(
            stmt.isAwait ? "await" : "call",
            `${stmt.isAwait ? "await " : ""}${stmt.call.name}(…)`,
            stmt.span,
            {
              detail: stmt.label,
              calleeSymbolId: stmt.call.symbolId,
              calleeName: stmt.call.name,
            },
          );

          connectIncoming(current, callId);
          recordThrowSite(callId);
          current = [{ nodeId: callId, edgeKind: "normal", label: null }];
        }

        const retId = addNode("return", stmt.label, stmt.span);
        connectIncoming(current, retId);
        returnExits.push({ nodeId: retId, edgeKind: "return", label: null });

        return [];
      }

      case "throw": {
        const throwId = addNode("throw", stmt.label, stmt.span);
        connectIncoming(incoming, throwId);
        const activeTry = tryStack[tryStack.length - 1];

        if (activeTry?.hasCatch) {
          activeTry.throwSites.push(throwId);
        } else {
          uncaughtThrowExits.push({ nodeId: throwId, edgeKind: "throw", label: "throws" });
        }

        return [];
      }

      case "break": {
        const target = breakStack[breakStack.length - 1];

        if (target) {
          for (const exit of incoming) {
            target.breakExits.push({
              nodeId: exit.nodeId,
              edgeKind: exit.edgeKind,
              label: exit.label ? `${exit.label} · break` : "break",
            });
          }
        }

        return [];
      }

      case "continue": {
        const loop = loopStack[loopStack.length - 1];

        if (loop) {
          for (const exit of incoming) {
            const lbl = exit.label ? `${exit.label} · continue` : "continue";

            if (loop.isDoWhile) {
              loop.deferredContinues.push({
                nodeId: exit.nodeId,
                edgeKind: "loop-back",
                label: lbl,
              });
            } else {
              addEdge(exit.nodeId, loop.continueTargetId, "loop-back", lbl);
            }
          }
        }

        return [];
      }

      case "if": {
        const condText = stmt.condition.endsWith("?") ? stmt.condition : `${stmt.condition}?`;

        const decisionId = addNode("decision", condText, stmt.span, {
          detail: `if (${stmt.condition})`,
        });

        connectIncoming(incoming, decisionId);

        const thenExits = processList(stmt.thenBranch, [
          { nodeId: decisionId, edgeKind: "true", label: "true" },
        ]);

        const elseExits =
          stmt.elseBranch.length > 0
            ? processList(stmt.elseBranch, [
                { nodeId: decisionId, edgeKind: "false", label: "false" },
              ])
            : [{ nodeId: decisionId, edgeKind: "false" as const, label: "false" }];

        return [...thenExits, ...elseExits];
      }

      case "switch": {
        const switchId = addNode("switch", `match / switch ${stmt.expression}`, stmt.span, {
          detail: stmt.expression,
        });

        connectIncoming(incoming, switchId);

        const switchCtx: SwitchContext = { breakExits: [] };
        breakStack.push(switchCtx);
        const exits: PendingExit[] = [];
        let hasDefault = false;

        for (const c of stmt.cases) {
          if (c.isDefault) hasDefault = true;

          const branchExits = processList(c.body, [
            {
              nodeId: switchId,
              edgeKind: c.isDefault ? "default" : "case",
              label: c.isDefault ? "default" : c.label,
            },
          ]);

          exits.push(...branchExits);
        }

        breakStack.pop();

        if (!hasDefault) {
          exits.push({ nodeId: switchId, edgeKind: "default", label: "no match" });
        }

        return [...exits, ...switchCtx.breakExits];
      }

      case "loop": {
        if (stmt.isDoWhile) {
          const loopCtx: LoopContext = {
            continueTargetId: "",
            breakExits: [],
            deferredContinues: [],
            isDoWhile: true,
          };

          loopStack.push(loopCtx);
          breakStack.push(loopCtx);
          const bodyExits = processList(stmt.body, incoming);
          loopStack.pop();
          breakStack.pop();

          const condId = addNode("loop", stmt.header, stmt.span);
          connectIncoming([...bodyExits, ...loopCtx.deferredContinues], condId);
          const firstAfter = nodes.find((n) => n.id !== condId && edges.some((e) => e.to === n.id));

          if (firstAfter) {
            addEdge(condId, firstAfter.id, "loop-back", "repeat");
          }

          return [{ nodeId: condId, edgeKind: "loop-exit", label: "done" }, ...loopCtx.breakExits];
        }

        const headerId = addNode("loop", stmt.header, stmt.span);
        connectIncoming(incoming, headerId);

        const loopCtx: LoopContext = {
          continueTargetId: headerId,
          breakExits: [],
          deferredContinues: [],
          isDoWhile: false,
        };

        loopStack.push(loopCtx);
        breakStack.push(loopCtx);

        const bodyExits = processList(stmt.body, [
          { nodeId: headerId, edgeKind: "loop-body", label: "next" },
        ]);

        loopStack.pop();
        breakStack.pop();

        for (const exit of bodyExits) {
          addEdge(exit.nodeId, headerId, "loop-back", exit.label ?? "loop");
        }

        return [{ nodeId: headerId, edgeKind: "loop-exit", label: "done" }, ...loopCtx.breakExits];
      }

      case "try": {
        const tryId = addNode("try", "try", stmt.span);
        connectIncoming(incoming, tryId);

        const hasCatch = stmt.catchBody.length > 0 || Boolean(stmt.catchLabel);
        const tryCtx: TryContext = { throwSites: [tryId], hasCatch };
        tryStack.push(tryCtx);

        const tryExits = processList(stmt.tryBody, [
          { nodeId: tryId, edgeKind: "normal", label: null },
        ]);

        tryStack.pop();

        let catchExits: PendingExit[] = [];

        if (hasCatch) {
          const catchId = addNode("catch", stmt.catchLabel ?? "catch", stmt.catchSpan ?? stmt.span);

          for (const site of tryCtx.throwSites) {
            addEdge(site, catchId, "catch", "error");
          }

          catchExits = processList(stmt.catchBody, [
            { nodeId: catchId, edgeKind: "normal", label: null },
          ]);
        }

        const merged = [...tryExits, ...catchExits];

        if (stmt.finallyBody.length > 0) {
          const finId = addNode("finally", "finally", stmt.finallySpan ?? stmt.span);
          connectIncoming(merged, finId);

          return processList(stmt.finallyBody, [
            { nodeId: finId, edgeKind: "finally", label: null },
          ]);
        }

        return merged;
      }

      default: {
        const _exhaustive: never = stmt;

        return _exhaustive;
      }
    }
  };

  const fallthroughExits = processList(statements, [
    { nodeId: entryNodeId, edgeKind: "normal", label: null },
  ]);

  const exitNodeId = addNode("exit", `End: ${qualifiedName}`, span);
  connectIncoming([...fallthroughExits, ...returnExits, ...uncaughtThrowExits], exitNodeId);

  return {
    symbolId,
    entryNodeId,
    exitNodeId,
    nodes,
    edges,
  };
}
