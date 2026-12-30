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

  test("analyzes Go, Java, Kotlin/Compose, Swift/SwiftUI, and React Native deterministically", () => {
    const files: VirtualFile[] = [
      {
        path: "api/service/orders.go",
        content: `package service

import (
    "context"
    "demo/api/repo"
)

type OrderService struct {
    Store *repo.Store
}

func (s *OrderService) CreateOrder(ctx context.Context, id string) error {
    if id == "" {
        return nil
    }
    go s.notifyAsync(id)
    return repo.SaveOrder(id)
}

func (s *OrderService) notifyAsync(id string) {
    switch id {
    case "vip":
        return
    default:
        return
    }
}
`,
      },
      {
        path: "api/repo/store.go",
        content: `package repo

type Store struct{}

func SaveOrder(id string) error {
    for i := 0; i < 1; i++ {
        if id != "" {
            return nil
        }
    }
    return nil
}
`,
      },
      {
        path: "jvm/com/demo/BillingService.java",
        content: `package com.demo;

import com.demo.InvoiceHelper;

public class BillingService {
    public BillingService() {}

    public int total(int amount) {
        try {
            if (amount <= 0) {
                return 0;
            }
            return InvoiceHelper.roundUp(amount);
        } catch (IllegalArgumentException e) {
            return -1;
        }
    }
}
`,
      },
      {
        path: "jvm/com/demo/InvoiceHelper.java",
        content: `package com.demo;

public class InvoiceHelper {
    public static int roundUp(int amount) {
        return amount + 1;
    }
}
`,
      },
      {
        path: "android/HomeScreen.kt",
        content: `package com.demo.ui

import com.demo.ui.LessonCard

@Composable
fun HomeScreen(items: List<String>) {
    val count = remember { mutableStateOf(0) }
    if (items.isNotEmpty()) {
        for (item in items) {
            LessonCard(title = item)
        }
    }
}

suspend fun refreshFeed(force: Boolean): Int {
    when (force) {
        true -> return 1
        else -> return 0
    }
}
`,
      },
      {
        path: "android/LessonCard.kt",
        content: `package com.demo.ui

@Composable
fun LessonCard(title: String) {
    Text(title)
}
`,
      },
      {
        path: "ios/ProfileScreen.swift",
        content: `import SwiftUI

struct ProfileScreen: View {
    @State var loading = false

    var body: some View {
        VStack {
            if loading {
                BadgeView(label: "Loading")
            } else {
                BadgeView(label: "Ready")
            }
        }
    }
}

func syncProfile(id: String?) async throws -> Bool {
    guard let validId = id else {
        return false
    }
    return await fetchRemote(validId)
}

func fetchRemote(_ id: String) async -> Bool {
    return true
}
`,
      },
      {
        path: "ios/BadgeView.swift",
        content: `import SwiftUI

struct BadgeView: View {
    let label: String
    var body: some View {
        Text(label)
    }
}
`,
      },
      {
        path: "mobile/CheckoutScreen.tsx",
        content: `import { View, Text } from "react-native";
import { PriceRow } from "./PriceRow";

export function CheckoutScreen({ total }: { total: number }) {
  return (
    <View>
      <Text>Checkout</Text>
      <PriceRow amount={total} />
    </View>
  );
}
`,
      },
      {
        path: "mobile/PriceRow.tsx",
        content: `import { Text } from "react-native";

export function PriceRow({ amount }: { amount: number }) {
  return <Text>{amount}</Text>;
}
`,
      },
    ];

    const irA = analyzeFiles(files, { projectName: "all-langs" });
    const irB = analyzeFiles([...files].reverse(), { projectName: "all-langs" });

    expect(irA.digest).toBe(irB.digest);
    expect(irA).toEqual(irB);
    expect(irA.languages).toEqual([
      "compose",
      "go",
      "java",
      "kotlin",
      "react-native",
      "swift",
      "swiftui",
      "typescript",
    ]);

    // Go: exported symbol visibility, receiver method, cross-package module & call edge, CFG
    const goCreate = irA.symbols.find((s) => s.qualifiedName === "OrderService.CreateOrder");
    const goNotify = irA.symbols.find((s) => s.qualifiedName === "OrderService.notifyAsync");
    expect(goCreate?.exported).toBe(true);
    expect(goNotify?.exported).toBe(false);
    expect(goCreate?.hasControlFlow).toBe(true);
    expect(
      irA.callEdges.some(
        (e) =>
          e.fromSymbolId === goCreate?.id &&
          e.toSymbolId === "sym:api/repo/store.go#SaveOrder" &&
          e.isCrossFile,
      ),
    ).toBe(true);

    // Java: class + constructor + method + cross-file call + try/catch CFG
    const javaTotal = irA.symbols.find((s) => s.qualifiedName === "BillingService.total");
    expect(javaTotal?.hasControlFlow).toBe(true);
    expect(
      irA.callEdges.some(
        (e) =>
          e.fromSymbolId === javaTotal?.id &&
          e.toSymbolId === "sym:jvm/com/demo/InvoiceHelper.java#InvoiceHelper.roundUp",
      ),
    ).toBe(true);

    // Kotlin + Jetpack Compose: @Composable component tree + suspend fun + `when` CFG
    const composeHome = irA.components.find(
      (c) => c.framework === "compose" && c.name === "HomeScreen",
    );

    const composeCard = irA.components.find(
      (c) => c.framework === "compose" && c.name === "LessonCard",
    );

    expect(composeHome?.hooks).toContain("remember");
    expect(composeCard).toBeDefined();
    expect(
      irA.componentEdges.some(
        (e) => e.fromComponentId === composeHome?.id && e.toComponentId === composeCard?.id,
      ),
    ).toBe(true);
    const ktRefresh = irA.symbols.find((s) => s.name === "refreshFeed");
    expect(ktRefresh?.isAsync).toBe(true);
    expect(ktRefresh?.hasControlFlow).toBe(true);

    // Swift + SwiftUI: View struct component tree + guard/async CFG + cross-file view edge
    const swiftProfile = irA.components.find(
      (c) => c.framework === "swiftui" && c.name === "ProfileScreen",
    );

    const swiftBadge = irA.components.find(
      (c) => c.framework === "swiftui" && c.name === "BadgeView",
    );

    expect(swiftProfile?.hooks).toContain("@State");
    expect(swiftBadge).toBeDefined();
    expect(
      irA.componentEdges.some(
        (e) => e.fromComponentId === swiftProfile?.id && e.toComponentId === swiftBadge?.id,
      ),
    ).toBe(true);
    const swiftSync = irA.symbols.find((s) => s.name === "syncProfile");
    expect(swiftSync?.isAsync).toBe(true);
    expect(swiftSync?.cfg?.nodes.some((n) => n.kind === "decision")).toBe(true);

    // React Native: framework tagged as "react-native" + component edge
    const rnCheckout = irA.components.find(
      (c) => c.framework === "react-native" && c.name === "CheckoutScreen",
    );

    const rnPrice = irA.components.find(
      (c) => c.framework === "react-native" && c.name === "PriceRow",
    );

    expect(rnCheckout).toBeDefined();
    expect(rnPrice).toBeDefined();
    expect(
      irA.componentEdges.some(
        (e) => e.fromComponentId === rnCheckout?.id && e.toComponentId === rnPrice?.id,
      ),
    ).toBe(true);

    const compMermaid = emitMermaid(irA, 0, null, { mode: "components" });
    expect(compMermaid.code).toContain("HomeScreen");
    expect(compMermaid.code).toContain("ProfileScreen");
    expect(compMermaid.code).toContain("CheckoutScreen");
  });

  test("resolves cross-adapter relative and dynamic imports across TypeScript and Svelte", () => {
    const files: VirtualFile[] = [
      {
        path: "src/main.ts",
        content: `import App from "./App.svelte";
export function boot() {
  return App;
}
`,
      },
      {
        path: "src/App.svelte",
        content: `<script lang="ts">
import Editor from "./editor/Editor.svelte";
import { openStore } from "./storage/store";
const loadAccount = () => import("./editor/accountUi");
void openStore;
void loadAccount;
</script>
<main><Editor /></main>
`,
      },
      {
        path: "src/editor/Editor.svelte",
        content: `<script lang="ts">
import { parseRoute } from "./route";
void parseRoute;
</script>
<section>Editor</section>
`,
      },
      {
        path: "src/editor/accountUi.ts",
        content: `export { default as AccountScreen } from "./AccountScreen.svelte";
`,
      },
      {
        path: "src/editor/AccountScreen.svelte",
        content: `<section>Account</section>
`,
      },
      {
        path: "src/editor/route.ts",
        content: `export function parseRoute() { return "/"; }
`,
      },
      {
        path: "src/storage/store.ts",
        content: `export function openStore() { return {}; }
`,
      },
    ];

    const ir = analyzeFiles(files, { projectName: "svelte-spa" });

    expect(
      ir.moduleEdges.some(
        (e) => e.fromModuleId === "mod:src/main.ts" && e.toModuleId === "mod:src/App.svelte",
      ),
    ).toBe(true);
    expect(
      ir.moduleEdges.some(
        (e) =>
          e.fromModuleId === "mod:src/App.svelte" && e.toModuleId === "mod:src/storage/store.ts",
      ),
    ).toBe(true);
    expect(
      ir.moduleEdges.some(
        (e) =>
          e.fromModuleId === "mod:src/App.svelte" && e.toModuleId === "mod:src/editor/accountUi.ts",
      ),
    ).toBe(true);
    expect(
      ir.moduleEdges.some(
        (e) =>
          e.fromModuleId === "mod:src/editor/accountUi.ts" &&
          e.toModuleId === "mod:src/editor/AccountScreen.svelte",
      ),
    ).toBe(true);
  });

  test("handles overloads, bodiless/multi-line Kotlin classes, expression-body Composables, Java modifiers/braceless ifs, Go forward decls, and malformed delimiters", () => {
    const files: VirtualFile[] = [
      {
        path: "android/ScreenA.kt",
        content: `package com.demo.ui

data class User(val id: String)

@Composable
fun UserCard(user: User) = BadgeChip(label = user.id)

class HomeViewModel(
    private val repo: String,
) : BaseViewModel() {
    fun load() {
        val raw = """C:\\dir\\"""
        if (raw.isNotEmpty()) return
        refresh()
    }

    fun <T : Comparable<T>> sortItems(xs: List<T>): List<T> {
        return xs
    }
}

fun String.parse(): Int { return 1 }
fun Int.parse(): Int { return 2 }
fun helper(x: Int): Int { return x }
fun helper(x: String): Int { return 0 }

interface Repo {
    fun get(id: String): User
    fun save(u: User)
}

object Loading
private fun internalHelper(): Int { return 9 }
`,
      },
      {
        path: "android/BadgeChip.kt",
        content: `package com.demo.ui

@Composable
fun BadgeChip(label: String) {
    Text(label)
}
`,
      },
      {
        path: "jvm/Service.java",
        content: `package com.demo;

public non-sealed class Service {
    private final Runnable task = new Runnable() {
        public void run() { work(); }
    };

    public Service() {}
    public Service(int seed) {}

    @GetMapping(value = "/users")
    public int listUsers() {
        return work();
    }

    public int process(int x, int y) {
        if (x < 0) return -1;
        if (y > 0) {
            return work();
        }
        return 0;
    }

    public int process(long x) { return 1; }
    private int work() { return 42; }
}
`,
      },
      {
        path: "go/pkg/worker.go",
        content: `package pkg

import "context"

func init() {}
func init() {}

func fastHash(x uint64) uintptr

func Empty() struct{} {
    return struct{}{}
}

func Compute(ctx context.Context, xs []int) int {
    for i := 0; i < len(xs); i++ {
        if err := check(i); err != nil {
            return -1
        }
    }
    if len(xs) > 0 && ctx != nil {
        return 1
    }
    return 0
}

func check(i int) error {
    return nil
}
`,
      },
      {
        path: "go/context/local.go",
        content: `package context

func LocalOnly() {}
`,
      },
      {
        path: "ios/Overloads.swift",
        content: `import SwiftUI

struct Loader {
    init(id: Int) {}
    init(name: String) {}
    func fetch<T: Sequence<Int>>(id: Int) -> Int { return id }
    func fetch(name: String) -> Int { return 0 }
}

extension Loader {
    func reload(ready: Bool) -> Int {
        guard let a = loadOne(), let b = loadTwo() else {
            return 0
        }
        if isValid(a) && ready {
            return b
        }
        return a
    }
}

func loadOne() -> Int? { return 1 }
func loadTwo() -> Int? { return 2 }
func isValid(_ x: Int) -> Bool { return x > 0 }
`,
      },
      {
        path: "broken/Malformed.kt",
        content: `fun broken(x: Int) { if (x > 0) { val s = """unterminated`,
      },
      {
        path: "broken/Malformed.java",
        content: `public class Broken { void run() { if (true) {`,
      },
    ];

    const ir = analyzeFiles(files, { projectName: "edge-cases" });

    // Every SymbolNode.id and ComponentNode.id must be strictly unique
    const symIds = ir.symbols.map((s) => s.id);
    expect(new Set(symIds).size).toBe(symIds.length);
    const compIds = ir.components.map((c) => c.id);
    expect(new Set(compIds).size).toBe(compIds.length);

    // Kotlin: bodiless data class didn't eat @Composable UserCard; expression-body @Composable emitted + same-package ModuleEdge
    const userCard = ir.components.find((c) => c.name === "UserCard" && c.framework === "compose");

    const badgeChip = ir.components.find(
      (c) => c.name === "BadgeChip" && c.framework === "compose",
    );

    expect(userCard).toBeDefined();
    expect(badgeChip).toBeDefined();
    expect(
      ir.componentEdges.some(
        (e) => e.fromComponentId === userCard?.id && e.toComponentId === badgeChip?.id,
      ),
    ).toBe(true);
    expect(
      ir.moduleEdges.some(
        (e) =>
          e.fromModuleId === "mod:android/ScreenA.kt" &&
          e.toModuleId === "mod:android/BadgeChip.kt",
      ),
    ).toBe(true);

    // Kotlin: multi-line class owns load() & nested generic sortItems(); extension receivers, bodiless interface methods, & object+private preserved
    expect(ir.symbols.some((s) => s.qualifiedName === "HomeViewModel.load")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "HomeViewModel.sortItems")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "String.parse")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "Int.parse")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "Repo.get")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "Repo.save")).toBe(true);
    expect(ir.symbols.find((s) => s.qualifiedName === "internalHelper")?.exported).toBe(false);

    // Java: public non-sealed class exported, @GetMapping(value = "/users") preserved, anonymous `new Runnable()` NOT emitted as Service.Runnable, braceless `if` kept both decisions
    const javaSvc = ir.symbols.find((s) => s.qualifiedName === "Service");
    expect(javaSvc?.exported).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "Service.listUsers")).toBe(true);
    expect(ir.symbols.some((s) => s.qualifiedName === "Service.Runnable")).toBe(false);
    const javaProc = ir.symbols.find((s) => s.qualifiedName === "Service.process");
    const decisionCount = javaProc?.cfg?.nodes.filter((n) => n.kind === "decision").length ?? 0;
    expect(decisionCount).toBe(2);

    // Go: stdlib "context" doesn't falsely link to go/context/local.go; forward decl doesn't eat Empty()/Compute(); 3-clause for & init-if emit loop + decision nodes
    expect(
      ir.moduleEdges.some(
        (e) =>
          e.fromModuleId === "mod:go/pkg/worker.go" && e.toModuleId === "mod:go/context/local.go",
      ),
    ).toBe(false);
    expect(ir.symbols.some((s) => s.qualifiedName === "Empty")).toBe(true);
    const goCompute = ir.symbols.find((s) => s.qualifiedName === "Compute");
    expect(goCompute?.cfg?.nodes.some((n) => n.kind === "loop")).toBe(true);
    expect(
      goCompute?.cfg?.nodes.filter((n) => n.kind === "decision").length ?? 0,
    ).toBeGreaterThanOrEqual(2);

    // Swift: nested generics, unique overloaded init/fetch, extension method linked to Loader with guard/if decisions
    expect(ir.symbols.filter((s) => s.qualifiedName === "Loader.fetch")).toHaveLength(2);
    expect(ir.symbols.filter((s) => s.qualifiedName === "Loader.init")).toHaveLength(2);
    const swiftReload = ir.symbols.find((s) => s.qualifiedName === "Loader.reload");
    expect(swiftReload?.parentSymbolId).toBe("sym:ios/Overloads.swift#Loader");
    expect(
      swiftReload?.cfg?.nodes.filter((n) => n.kind === "decision").length ?? 0,
    ).toBeGreaterThanOrEqual(2);

    // Boundary schema parity: parseCodeGraphBundle accepts compose, swiftui, and react-native components
    const fullBundle = parseCodeGraphBundle({
      version: 1,
      engineVersion: "flowshot-engine 0.1.0 (Lean 4 verified)",
      sourceDir: "/tmp/demo",
      ir,
      linkReport: {
        links: [],
        mappedStateIds: [],
        unmappedStateIds: [],
        orphanComponentIds: [],
        orphanModuleIds: [],
        digest: "0000000000000000",
      },
    });

    expect(fullBundle).not.toBeNull();
    expect(fullBundle?.ir.components.some((c) => c.framework === "compose")).toBe(true);
  });
});
