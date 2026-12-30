import { parseCodeGraphBundle, type CodeGraphBundle } from "flowshot/codeflow";
import { z } from "zod";

export type CodeGraphLoad =
  | { readonly kind: "ok"; readonly bundle: CodeGraphBundle }
  | { readonly kind: "missing"; readonly message: string }
  | { readonly kind: "failed"; readonly message: string };

const ServerError = z.object({ error: z.string() });

const fetchCodeGraph = async (): Promise<CodeGraphLoad> => {
  let response: Response;

  try {
    response = await fetch("/api/code-graph", { headers: { accept: "application/json" } });
  } catch (error) {
    const reason = error instanceof Error ? error.message : String(error);

    return { kind: "failed", message: `Could not reach the flowshot server: ${reason}` };
  }

  let parsedJson: z.infer<typeof z.json>;

  try {
    parsedJson = z.json().parse(await response.json());
  } catch {
    return {
      kind: "failed",
      message: `The server sent a response that is not JSON (HTTP ${response.status}).`,
    };
  }

  if (!response.ok) {
    const err = ServerError.safeParse(parsedJson);
    const message = err.success ? err.data.error : `HTTP ${response.status}`;

    return response.status === 404 ? { kind: "missing", message } : { kind: "failed", message };
  }

  const bundle = parseCodeGraphBundle(parsedJson);

  if (bundle === null) {
    return { kind: "failed", message: "The code-graph.json payload is not valid." };
  }

  return { kind: "ok", bundle };
};

let pending: Promise<CodeGraphLoad> | undefined;

export const loadCodeGraph = (): Promise<CodeGraphLoad> => {
  pending ??= fetchCodeGraph();

  return pending;
};
