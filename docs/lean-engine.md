# Lean 4 Verified Exploration Engine

`flowshot` uses a Lean 4 core (`lean/`) compiled to a native binary (`lean/.lake/build/bin/flowshot-engine`) to drive deterministic UI flow and state-path exploration across local web, Electron, mobile, and desktop apps.

## Why Lean 4

Black-box scripts and LLM explorers can drift, miss nested states, or depend on non-deterministic action ordering. Putting the exploration planner, accessibility-tree canonicalizer, and static-vs-dynamic coverage auditor in Lean 4 gives:

1. **Machine-checked invariants** compiled with zero external Lean dependencies and zero `sorryAx` (verified by `vp run lint:lean` via `lean/Flowshot/Verify.lean`).
2. **One engine across all platforms:** Web (Playwright), Electron (Playwright `_electron`), Mobile (`agent-device` / Appium via `--driver-cmd`), and Desktop (macOS AX / Windows UIA via `--driver-cmd`) all speak the same accessibility-tree + action JSON protocol.

## Proven Theorems

| Module                   | Theorem                                                                                                                                                                                     | Guarantee                                                                                                                                                                                     |
| :----------------------- | :------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Flowshot/Tree.lean`     | `collapseRuns_noAdjDup`, `collapseRuns_idempotent`, `collapseRuns_mem_iff`                                                                                                                  | Repeated-sibling collapsing produces no adjacent duplicates, is idempotent, and never drops distinct layout elements                                                                          |
| `Flowshot/Tree.lean`     | `structureOf_deterministic`, `skeletonOf_state_distinguishes_flag`, `radiogroup_selection_distinguished`, `tablist_middle_options_distinguished`, `radiogroup_middle_options_distinguished` | Identical trees hash identically; toggling state flags (`pressed`, `selected`, `checked`, `expanded`, `nonempty`) or any option in a `tablist` or `radiogroup` produces distinct fingerprints |
| `Flowshot/Graph.lean`    | `canonicalizeActions_mem_iff`, `canonicalizeActions_safe`                                                                                                                                   | Destructive actions are always filtered out, and deduplication + canonical sorting never drops any safe action                                                                                |
| `Flowshot/Graph.lean`    | `bfs_replay_sound`                                                                                                                                                                          | Every discovered state carries a `replayPath` from `start` that deterministically reaches that exact state                                                                                    |
| `Flowshot/Graph.lean`    | `bfs_complete_states`                                                                                                                                                                       | Every state reachable within `maxDepth` safe transitions from `start` is guaranteed to be visited                                                                                             |
| `Flowshot/Graph.lean`    | `bfs_complete_transitions`                                                                                                                                                                  | Every safe enabled transition out of every state reachable at depth `< maxDepth` is recorded                                                                                                  |
| `Flowshot/Graph.lean`    | `bfs_deterministic`                                                                                                                                                                         | Same oracle, actions, start, and depth always yield the exact same state graph and replay paths                                                                                               |
| `Flowshot/Coverage.lean` | `covered_mem_iff`, `uncovered_mem_iff`, `coverage_disjoint`, `coverage_exact_count`                                                                                                         | Static source targets are cleanly partitioned into covered vs. uncovered with zero overlap and zero dropped targets                                                                           |
| `Flowshot/Coverage.lean` | `zero_missed_iff`                                                                                                                                                                           | `uncoveredTargets = []` if and only if every static route/screen target is matched by a discovered state                                                                                      |
| `Flowshot/Coverage.lean` | `checklist_covers_all_states`, `stateMatchesTarget_of_base_eq`                                                                                                                              | Every discovered state appears in the emitted QA checklist with its verified `replayPath`, and query-string URLs match their base static route                                                |
| `Flowshot/Codeflow.lean` | `fnv1a64Hex_deterministic`, `reachableNodes_seed_mem`, `reverseReachableNodes_seed_mem`, `reachableNodes_deterministic`                                                                     | Canonical 64-bit FNV-1a digest and bounded forward/reverse BFS reachability over code graphs are deterministic and contain every seed node                                                    |
| `Flowshot/Codeflow.lean` | `linkScreensToCode_deterministic`, `linkScreensToCode_length`, `mapped_unmapped_exact_count`, `orphanComponents_disjoint_reached`                                                           | Every discovered screen/state gets a deterministic code link (zero drops), mapped/unmapped partition all states, and orphan components never overlap reached components                       |
| `Flowshot/Codeflow.lean` | `computeCodeImpact_deterministic`, `computeCodeImpact_sound_and_complete`, `computeCodeImpact_partition`                                                                                    | Change-impact analysis from edited files to UI screens/states + replay paths is deterministic, sound & complete (`↔`), and partitions all linked screens cleanly                              |
| `Flowshot/Codeflow.lean` | `projectCodeZoom_deterministic`, `projectCodeZoom_L0_preserves_module_count`                                                                                                                | Semantic zoom projections (`L0` Architecture / `L1` Call Graph / `L2` Component focus) are deterministic and preserve all module nodes at `L0`                                                |

## Anomaly Rune Native Desktop Driver (`--rune-bin`)

For native Rust desktop apps built with Anomaly Rune (such as `desktop-app`), pass `--platform desktop --rune-bin <path> [--scene <name>] [--theme dark|light] [--size WxH] [--realtime]`. `flowshot` replays each BFS path atomically via Rune's headless `--script`, `--tree`, and `--snap`, filters offscreen/clipped controls using Rune's `clips` & viewport rects, and audits discovered states against `DEMO_SCENES` (`**/scenes.rs`) and `docs/features.map.json`.

## Cross-Platform External Driver Protocol (`--driver-cmd`)

For mobile (`agent-device`, Appium, Maestro) or native desktop (macOS AXUIElement, Windows UIA) apps, pass `--driver-cmd <binary>` (and repeatable `--driver-arg <arg>`). The driver speaks line-delimited JSON on stdin/stdout:

- `{"op":"reset","target":"..."}` → `{"ok":true}`
- `{"op":"snapshot"}` → `{"ok":true,"location":"/home","title":"Home","tree":[...],"actions":[{"kind":"click","role":"button","name":"Settings","target":"btn:settings"}]}`
- `{"op":"perform","action":{...}}` → `{"ok":true}`
- `{"op":"screenshot","path":"/abs/path.png"}` → `{"ok":true}` (either write directly to `path` or return `{"ok":true,"pngBase64":"..."}`)
- `{"op":"quit"}` → exit cleanly

## Output Artifacts

`flowshot explore` writes up to three files in the output directory:

1. `manifest.json` + `screens/*.png` — compatible with `flowshot view` so the existing WebGL flow viewer renders the explored states.
2. `qa-report.json` — the full Lean-certified state graph (`discovered`, `transitions`, `errors`) and `coverage` (`coveredTargets`, `uncoveredTargets`, `checklist` with exact `replayPath`s).
3. `code-graph.json` (when `--source <dir>` is passed, or via `flowshot link`) — deterministic multi-language Codeflow IR (TypeScript, JavaScript, React, React Native, Solid, Vue, Svelte, Go, Java, Kotlin / Jetpack Compose, Swift / SwiftUI, Python, PHP, Rust, YAML, JSON) with cross-adapter relative import resolution (`.ts` ↔ `.svelte` ↔ `.vue` + dynamic `import()`) plus Lean-certified screen↔code links (`entryModules`, `reachableModules`, `entryComponents`, `reachableComponents`, `handlerSymbols`, `orphanComponentIds`), served at `/api/code-graph` for the interactive viewer's `/code` view and per-screen Linked Code panels.

## Code Analysis & Change-Impact Commands

- `flowshot code <dir> [--mode code|components|data] [--level 0|1|2] [--focus <id>] [--format mermaid|ir]` — deterministic multi-language Mermaid flowchart or IR generator.
- `flowshot link [dir] --source <dir>` — link an existing crawl to source code via Lean 4 `flowshot-engine link`.
- `flowshot impact [dir] --source <dir> --changed <path>...` — compute Lean 4 verified UI screens, states, and deterministic replay paths impacted by changed source files.
