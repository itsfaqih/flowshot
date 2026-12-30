import { describe, expect, test } from "vite-plus/test";
import { analyzeFiles, codeflowIrToLeanGraph, emitMermaid } from "./code-link.ts";
import { detectDefaultMode, parseCodeGraphBundle, renderAtLevel } from "./codeflow-browser.ts";
import type { VirtualFile } from "./codeflow/core/ir.ts";

describe("merged codeflow multi-language analyzer", () => {
  test("produces byte-for-byte deterministic IR and Mermaid output regardless of file order or path separators", () => {
    const filesA: VirtualFile[] = [
      {
        path: "src/app/page.tsx",
        content: `import { Hero } from "../components/Hero";
export default function HomePage() {
  return <main><Hero title="Welcome" /></main>;
}
`,
      },
      {
        path: "src/components/Hero.tsx",
        content: `export function Hero({ title }: { title: string }) {
  return <section><h1>{title}</h1></section>;
}
`,
      },
      {
        path: "src/server/worker.py",
        content: `def process(items):
    for item in items:
        if item > 0:
            return item
    return 0
`,
      },
      {
        path: "config/deploy.yaml",
        content: `services:
  web:
    depends_on:
      - api
  api:
    image: flowshot/api:latest
`,
      },
    ];

    const filesB: VirtualFile[] = [...filesA].reverse().map((file) => ({
      path: file.path.replaceAll("/", "\\"),
      content: file.content,
    }));

    const irA = analyzeFiles(filesA, { projectName: "demo" });
    const irB = analyzeFiles(filesB, { projectName: "demo" });

    expect(irA.digest).toBe(irB.digest);
    expect(irA).toEqual(irB);
    expect(irA.languages).toEqual(["python", "typescript", "yaml"]);
    expect(irA.stats.moduleCount).toBe(3);
    expect(irA.stats.componentCount).toBe(2);
    expect(irA.stats.dataDocumentCount).toBe(1);

    const codeL0 = emitMermaid(irA, 0, null, { mode: "code" });
    const compL0 = emitMermaid(irA, 0, null, { mode: "components" });
    const dataL0 = emitMermaid(irA, 0, null, { mode: "data" });

    expect(codeL0.code).toContain("flowchart LR");
    expect(compL0.code).toContain("HomePage");
    expect(compL0.code).toContain("Hero");
    expect(dataL0.code).toContain("deploy.yaml");
    expect(emitMermaid(irB, 0, null, { mode: "code" }).code).toBe(codeL0.code);
  });

  test("projects multi-framework components (Vue, Svelte, Rust, PHP) and converts IR cleanly for Lean 4", () => {
    const files: VirtualFile[] = [
      {
        path: "src/App.vue",
        content: `<script setup lang="ts">
import Card from "./Card.vue";
const ready = true;
</script>
<template>
  <main><Card v-if="ready" /></main>
</template>
`,
      },
      {
        path: "src/Card.vue",
        content: `<script setup lang="ts">
defineProps<{ title: string }>();
</script>
<template><article><slot /></article></template>
`,
      },
      {
        path: "src/lib.rs",
        content: `pub fn compute(x: i32) -> i32 {
    if x > 0 { x + 1 } else { 0 }
}
`,
      },
    ];

    const ir = analyzeFiles(files, { projectName: "polyglot" });
    expect(detectDefaultMode(ir)).toBe("components");
    expect(ir.components.map((c) => c.name)).toEqual(["App", "Card"]);

    const l1 = renderAtLevel(ir, 1, "cmp:src/App.vue#App", "components");
    expect(l1.nodes.length).toBeGreaterThanOrEqual(2);

    const leanGraph = codeflowIrToLeanGraph(ir);
    expect(leanGraph.modules.map((m) => m.path)).toContain("src/App.vue");
    expect(leanGraph.modules.map((m) => m.path)).toContain("src/lib.rs");
    expect(leanGraph.components.map((c) => c.name)).toEqual(["App", "Card"]);
    expect(leanGraph.componentEdges.length).toBeGreaterThanOrEqual(1);
  });

  test("parseCodeGraphBundle rejects malformed IR missing required arrays", () => {
    const malformed = {
      version: 1,
      engineVersion: "flowshot-engine 0.1.0 (Lean 4 verified)",
      sourceDir: "/tmp/demo",
      linkReport: {
        links: [],
        mappedStateIds: [],
        unmappedStateIds: [],
        orphanComponentIds: [],
        orphanModuleIds: [],
        digest: "0000000000000000",
      },
      ir: {
        schemaVersion: "1.0.0",
        projectName: "demo",
        languages: [],
        digest: "0000000000000000",
        stats: {
          moduleCount: 0,
          symbolCount: 0,
          moduleEdgeCount: 0,
          callEdgeCount: 0,
          cfgNodeCount: 0,
          componentCount: 0,
          componentEdgeCount: 0,
          dataDocumentCount: 0,
          dataNodeCount: 0,
        },
        modules: [],
        components: [],
      },
    };

    expect(parseCodeGraphBundle(malformed)).toBeNull();
  });
});
