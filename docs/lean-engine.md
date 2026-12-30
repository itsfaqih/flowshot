# Lean 4 Verified Exploration Engine

`flowshot` uses a Lean 4 core (`lean/`) compiled to a native binary (`lean/.lake/build/bin/flowshot-engine`) to drive deterministic UI flow and state-path exploration across local web, Electron, mobile, and desktop apps.

## Why Lean 4

Black-box scripts and LLM explorers can drift, miss nested states, or depend on non-deterministic action ordering. Putting the exploration planner, accessibility-tree canonicalizer, and static-vs-dynamic coverage auditor in Lean 4 gives:

1. **Machine-checked invariants** compiled with zero external Lean dependencies and zero `sorryAx` (verified by `vp run lint:lean` via `lean/Flowshot/Verify.lean`).
2. **One engine across all platforms:** Web (Playwright), Electron (Playwright `_electron`), Mobile (`agent-device` / Appium via `--driver-cmd`), and Desktop (macOS AX / Windows UIA via `--driver-cmd`) all speak the same accessibility-tree + action JSON protocol.

## Proven Theorems

| Module                   | Theorem                                                                                                  | Guarantee                                                                                                                                                                   |
| :----------------------- | :------------------------------------------------------------------------------------------------------- | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Flowshot/Tree.lean`     | `collapseRuns_noAdjDup`, `collapseRuns_idempotent`, `collapseRuns_mem_iff`                               | Repeated-sibling collapsing produces no adjacent duplicates, is idempotent, and never drops distinct layout elements                                                        |
| `Flowshot/Tree.lean`     | `structureOf_deterministic`, `skeletonOf_state_distinguishes_flag`, `radiogroup_selection_distinguished` | Identical trees hash identically; toggling state flags (`pressed`, `selected`, `checked`, `expanded`, `nonempty`) or radio selections always produces distinct fingerprints |
| `Flowshot/Graph.lean`    | `canonicalizeActions_mem_iff`, `canonicalizeActions_safe`                                                | Destructive actions are always filtered out, and deduplication + canonical sorting never drops any safe action                                                              |
| `Flowshot/Graph.lean`    | `bfs_replay_sound`                                                                                       | Every discovered state carries a `replayPath` from `start` that deterministically reaches that exact state                                                                  |
| `Flowshot/Graph.lean`    | `bfs_complete_states`                                                                                    | Every state reachable within `maxDepth` safe transitions from `start` is guaranteed to be visited                                                                           |
| `Flowshot/Graph.lean`    | `bfs_complete_transitions`                                                                               | Every safe enabled transition out of every state reachable at depth `< maxDepth` is recorded                                                                                |
| `Flowshot/Graph.lean`    | `bfs_deterministic`                                                                                      | Same oracle, actions, start, and depth always yield the exact same state graph and replay paths                                                                             |
| `Flowshot/Coverage.lean` | `covered_mem_iff`, `uncovered_mem_iff`, `coverage_disjoint`, `coverage_exact_count`                      | Static source targets are cleanly partitioned into covered vs. uncovered with zero overlap and zero dropped targets                                                         |
| `Flowshot/Coverage.lean` | `zero_missed_iff`                                                                                        | `uncoveredTargets = []` if and only if every static route/screen target is matched by a discovered state                                                                    |
| `Flowshot/Coverage.lean` | `checklist_covers_all_states`                                                                            | Every discovered state appears in the emitted QA checklist with its verified `replayPath`                                                                                   |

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

`flowshot explore` writes two files in the output directory:

1. `manifest.json` + `screens/*.png` — compatible with `flowshot view` so the existing WebGL flow viewer renders the explored states.
2. `qa-report.json` — the full Lean-certified state graph (`discovered`, `transitions`, `errors`) and `coverage` (`coveredTargets`, `uncoveredTargets`, `checklist` with exact `replayPath`s).
