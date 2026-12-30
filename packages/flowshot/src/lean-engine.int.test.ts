import { describe, expect, test } from "vite-plus/test";
import { analyzeFiles, codeflowIrToLeanGraph } from "./code-link.ts";
import { structureOf, type AriaNode } from "./fingerprint.ts";
import {
  LeanEngineSession,
  auditWithLeanEngine,
  computeImpactWithLeanEngine,
  fingerprintWithLeanEngine,
  leanEngineVersion,
  linkCodeWithLeanEngine,
  type EngineAction,
} from "./lean-engine.ts";

describe("Lean 4 flowshot-engine", () => {
  test("reports its Lean 4 verified version string", async () => {
    const version = await leanEngineVersion();
    expect(version).toBe("flowshot-engine 0.1.0 (Lean 4 verified)");
  });

  test("matches TypeScript structureOf and collapses repeated collection items identically", async () => {
    const treeA: AriaNode[] = [
      {
        role: "main",
        children: [
          { role: "heading", level: 1, children: [{ role: "text" }] },
          {
            role: "list",
            children: [
              { role: "listitem", children: [{ role: "text" }] },
              { role: "listitem", children: [{ role: "img" }] },
            ],
          },
        ],
      },
    ];

    const treeB: AriaNode[] = [
      {
        role: "main",
        children: [
          { role: "heading", level: 1, children: [{ role: "text" }] },
          {
            role: "list",
            children: [
              { role: "listitem", children: [{ role: "text" }] },
              { role: "listitem", children: [{ role: "text" }] },
              { role: "listitem", children: [{ role: "text" }] },
            ],
          },
        ],
      },
    ];

    const leanA = await fingerprintWithLeanEngine(treeA);
    const leanB = await fingerprintWithLeanEngine(treeB);

    expect(leanA).toBe("main(heading@1,list(listitem))");
    expect(leanB).toBe("main(heading@1,list(listitem))");
    expect(leanA).toBe(structureOf(treeA));
  });

  test("explores a cyclic graph deterministically, blocks destructive actions, and audits static targets", async () => {
    const openModal: EngineAction = {
      kind: "click",
      role: "button",
      name: "Open settings",
      target: "button:Open settings",
    };

    const deleteAccount: EngineAction = {
      kind: "click",
      role: "button",
      name: "Delete account",
      target: "button:Delete account",
    };

    const securityTab: EngineAction = {
      kind: "click",
      role: "tab",
      name: "Security",
      target: "tab:Security",
    };

    const closeModal: EngineAction = {
      kind: "click",
      role: "button",
      name: "Close",
      target: "button:Close",
    };

    const actionsByState = new Map<string, readonly EngineAction[]>([
      ["s:home", [deleteAccount, openModal]],
      ["s:settings", [closeModal, securityTab]],
      ["s:security", [closeModal]],
    ]);

    const step = (from: string, action: EngineAction) => {
      if (from === "s:home" && action.name === "Open settings")
        return { id: "s:settings", title: "Settings", location: "/settings" };

      if (from === "s:settings" && action.name === "Security")
        return { id: "s:security", title: "Security", location: "/settings/security" };

      return { id: "s:home", title: "Home", location: "/" };
    };

    const session = await LeanEngineSession.start({ maxDepth: 3, maxStates: 10, maxSteps: 20 });

    try {
      const queued = await session.observeStart({
        stateId: "s:home",
        title: "Home",
        location: "/",
        actions: actionsByState.get("s:home") ?? [],
      });

      expect(queued).toBe(1);

      let doneStateIds: string[] = [];
      let donePaths: Record<string, string[]> = {};
      let budgetExhausted = true;
      const executedNames: string[] = [];

      for (;;) {
        const cmd = await session.next();

        if (cmd.kind === "done") {
          budgetExhausted = cmd.budgetExhausted;
          doneStateIds = cmd.discovered.map((d) => d.id);
          donePaths = Object.fromEntries(
            cmd.discovered.map((d) => [d.id, d.replayPath.map((a) => a.name)]),
          );
          break;
        }

        executedNames.push(cmd.work.action.name);
        const next = step(cmd.work.fromState, cmd.work.action);

        await session.record({
          work: cmd.work,
          toStateId: next.id,
          title: next.title,
          location: next.location,
          actions: actionsByState.get(next.id) ?? [],
        });
      }

      expect(budgetExhausted).toBe(false);
      expect(executedNames).not.toContain("Delete account");
      expect(doneStateIds).toEqual(["s:home", "s:settings", "s:security"]);
      expect(donePaths).toEqual({
        "s:home": [],
        "s:settings": ["Open settings"],
        "s:security": ["Open settings", "Security"],
      });

      const report = await session.audit([
        { id: "route:/", kind: "route", pattern: "/", sourceFile: "app/page.tsx" },
        {
          id: "route:/settings/security",
          kind: "route",
          pattern: "/settings/security",
          sourceFile: "app/settings/security/page.tsx",
        },
        {
          id: "route:/billing",
          kind: "route",
          pattern: "/billing",
          sourceFile: "app/billing/page.tsx",
        },
      ]);

      expect(report.complete).toBe(false);
      expect(report.coveredTargets.map((t) => t.pattern)).toEqual(["/", "/settings/security"]);
      expect(report.uncoveredTargets.map((t) => t.pattern)).toEqual(["/billing"]);
      expect(report.checklist).toHaveLength(3);
    } finally {
      await session.close();
    }
  });

  test("standalone audit certifies complete coverage when all static targets are matched", async () => {
    const report = await auditWithLeanEngine({
      targets: [
        { id: "route:/", kind: "route", pattern: "/", sourceFile: "app/page.tsx" },
        { id: "route:/about", kind: "route", pattern: "/about", sourceFile: "app/about/page.tsx" },
      ],
      discovered: [
        { id: "s1", title: "Home", location: "/", depth: 0, replayPath: [] },
        {
          id: "s2",
          title: "About",
          location: "/about",
          depth: 1,
          replayPath: [{ kind: "navigate", role: "link", name: "About", target: "/about" }],
        },
      ],
      transitions: [
        {
          fromState: "s1",
          action: { kind: "navigate", role: "link", name: "About", target: "/about" },
          toState: "s2",
        },
      ],
      budgetExhausted: false,
    });

    expect(report.complete).toBe(true);
    expect(report.uncoveredTargets).toEqual([]);
    expect(report.coveredTargets).toHaveLength(2);
    expect(report.checklist[0]?.outgoingTransitions).toBe(1);
  });

  test("rejects cleanly instead of crashing or hanging when given a nonexistent engine binary", async () => {
    await expect(
      LeanEngineSession.start({}, "/nonexistent/flowshot-engine-binary"),
    ).rejects.toThrow(/spawn error|exited unexpectedly/i);
  });

  test("distinguishes interactive ARIA state flags, live status text, and radiogroup selection order", async () => {
    const idleBtn = await fingerprintWithLeanEngine([{ role: "button" }]);
    const pressedBtn = await fingerprintWithLeanEngine([{ role: "button", pressed: true }]);
    expect(idleBtn).toBe("button");
    expect(pressedBtn).toBe("button[pressed]");
    expect(pressedBtn).not.toBe(idleBtn);

    const emptyStatus = await fingerprintWithLeanEngine([{ role: "status" }]);

    const filledStatus = await fingerprintWithLeanEngine([
      { role: "status", text: "The Mac download is not ready yet." },
    ]);

    expect(emptyStatus).toBe("status");
    expect(filledStatus).toBe("status[nonempty]");

    const radioFirst = await fingerprintWithLeanEngine([
      {
        role: "radiogroup",
        children: [{ role: "radio", checked: true }, { role: "radio" }],
      },
    ]);

    const radioSecond = await fingerprintWithLeanEngine([
      {
        role: "radiogroup",
        children: [{ role: "radio" }, { role: "radio", checked: true }],
      },
    ]);

    expect(radioFirst).toBe("radiogroup(radio[checked],radio)");
    expect(radioSecond).toBe("radiogroup(radio,radio[checked])");
    expect(radioFirst).not.toBe(radioSecond);
  });

  test("matches scene prefix locations in standalone coverage audit", async () => {
    const report = await auditWithLeanEngine({
      targets: [
        { id: "scene:board", kind: "scene", pattern: "board", sourceFile: "desktop/src/scenes.rs" },
      ],
      discovered: [
        {
          id: "s0",
          title: "board/hq-board-tab-All",
          location: "board/hq-board-tab-All",
          depth: 0,
          replayPath: [],
        },
      ],
      transitions: [],
      budgetExhausted: false,
    });

    expect(report.complete).toBe(true);
    expect(report.coveredTargets.map((t) => t.id)).toEqual(["scene:board"]);
    expect(report.uncoveredTargets).toEqual([]);
  });

  test("distinguishes middle selected options in 4-item tablist and radiogroup and strips query strings in coverage audit", async () => {
    const tab1 = await fingerprintWithLeanEngine([
      {
        role: "tablist",
        children: [
          { role: "tab" },
          { role: "tab", selected: true },
          { role: "tab" },
          { role: "tab" },
        ],
      },
    ]);

    const tab2 = await fingerprintWithLeanEngine([
      {
        role: "tablist",
        children: [
          { role: "tab" },
          { role: "tab" },
          { role: "tab", selected: true },
          { role: "tab" },
        ],
      },
    ]);

    expect(tab1).toBe("tablist(tab,tab[selected],tab,tab)");
    expect(tab2).toBe("tablist(tab,tab,tab[selected],tab)");
    expect(tab1).not.toBe(tab2);

    const report = await auditWithLeanEngine({
      targets: [
        {
          id: "route:/sign-in",
          kind: "route",
          pattern: "/sign-in",
          sourceFile: "src/routes/_signin.sign-in.tsx",
        },
      ],
      discovered: [
        {
          id: "s0",
          title: "Sign in",
          location: "/sign-in?return_to",
          depth: 0,
          replayPath: [],
        },
      ],
      transitions: [],
      budgetExhausted: false,
    });

    expect(report.complete).toBe(true);
    expect(report.coveredTargets.map((t) => t.id)).toEqual(["route:/sign-in"]);
    expect(report.uncoveredTargets).toEqual([]);

    // Visiting /courses/:id must NOT falsely mark /courses as covered, and #fragment is stripped
    const webRouteReport = await auditWithLeanEngine({
      targets: [
        { id: "route:/courses", kind: "route", pattern: "/courses", sourceFile: "courses.tsx" },
        {
          id: "route:/courses/:id",
          kind: "route",
          pattern: "/courses/:id",
          sourceFile: "course.tsx",
        },
      ],
      discovered: [
        {
          id: "s1",
          title: "Course detail",
          location: "/courses/:id?tab=1#top",
          depth: 0,
          replayPath: [],
        },
      ],
      transitions: [],
      budgetExhausted: false,
    });

    expect(webRouteReport.complete).toBe(false);
    expect(webRouteReport.coveredTargets.map((t) => t.id)).toEqual(["route:/courses/:id"]);
    expect(webRouteReport.uncoveredTargets.map((t) => t.id)).toEqual(["route:/courses"]);
  });

  test("links Vite Svelte 5 SPA via src/main.ts without matching library index.ts barrels and traces change impact", async () => {
    const ir = analyzeFiles(
      [
        {
          path: "src/main.ts",
          content: `import App from "./App.svelte";
export default App;
`,
        },
        {
          path: "src/App.svelte",
          content: `<script lang="ts">
import Editor from "./editor/Editor.svelte";
const loadAccount = () => import("./editor/accountUi");
void loadAccount;
</script>
<main><Editor /></main>
`,
        },
        {
          path: "src/editor/Editor.svelte",
          content: `<section>Canvas</section>`,
        },
        {
          path: "src/editor/accountUi.ts",
          content: `export { default as AccountScreen } from "./AccountScreen.svelte";`,
        },
        {
          path: "src/editor/AccountScreen.svelte",
          content: `<section>Sign in</section>`,
        },
        {
          path: "packages/kit/src/index.ts",
          content: `export const helper = () => 42;`,
        },
      ],
      { projectName: "diagram-spa" },
    );

    const codeGraph = codeflowIrToLeanGraph(ir);

    const linkReport = await linkCodeWithLeanEngine({
      targets: [{ id: "page:/", kind: "page", pattern: "/", sourceFile: "src/main.ts" }],
      codeGraph,
      discovered: [
        { id: "s:home", title: "Home", location: "/#/p/:id", depth: 0, replayPath: [] },
        {
          id: "s:signin",
          title: "Sign in",
          location: "/account/sign-in",
          depth: 1,
          replayPath: [
            { kind: "click", role: "button", name: "Sign in", target: "button:Sign in" },
          ],
        },
      ],
    });

    expect(linkReport.mappedStateIds).toEqual(["s:home", "s:signin"]);
    expect(linkReport.orphanComponentIds).toEqual([]);
    expect(linkReport.links[0]?.entryModules).toContain("mod:src/main.ts");
    expect(linkReport.links[0]?.entryModules).not.toContain("mod:packages/kit/src/index.ts");
    expect(linkReport.links[0]?.reachableComponents).toContain("cmp:src/App.svelte#App");
    expect(linkReport.links[0]?.reachableComponents).toContain(
      "cmp:src/editor/Editor.svelte#Editor",
    );
    expect(linkReport.links[0]?.reachableComponents).toContain(
      "cmp:src/editor/AccountScreen.svelte#AccountScreen",
    );

    const impact = await computeImpactWithLeanEngine({
      changedPaths: ["src/editor/Editor.svelte"],
      codeGraph,
      links: linkReport.links,
    });

    expect(impact.impactedStates.map((s) => s.stateId)).toEqual(["s:home", "s:signin"]);
  });
});
