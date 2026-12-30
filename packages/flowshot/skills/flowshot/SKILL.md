---
name: flowshot
description: Screenshot every distinct screen of a website once per template, then browse the screens in a local gallery. Use when asked to capture all pages of a site, map an app's screens, or review a site visually, including from a signed-in agent-browser session.
---

# flowshot

flowshot crawls a site and keeps one screenshot per template. Pages that share a layout and differ only in data (`/products/1`, `/products/2`) become one screen whose URLs are listed as examples. Dialogs, menus, tabs and disclosures become extra "state" screens. Each screen records the link or control that first led to it, so the viewer shows the site as flows and `list_screens` says how each screen was reached.

## Crawl in the agent-browser session you already have

Sign in with agent-browser first if the site needs it, then crawl in that session's browser so the crawl keeps its cookies:

```sh
flowshot crawl https://app.example.com --agent-browser --session <name> -o flowshot-output
flowshot view flowshot-output
```

`--session` is optional and defaults to agent-browser's default session. The crawl opens its own tab and leaves the session's current page as it was.

## Other ways to run it

- Standalone browser: `flowshot crawl <url>` (add `--storage-state auth.json` to start signed in).
- Any running Chromium: `flowshot crawl <url> --cdp ws://...`.
- Lean 4 verified deep state-graph QA crawl (web, Electron, mobile, desktop):
  - Web + source route diff: `flowshot explore http://localhost:3000 --source ./my-app -o flowshot-output`
  - Electron desktop app: `flowshot explore ./dist/main.js --platform electron --source ./my-app`
  - Anomaly Rune native desktop app: `flowshot explore board --platform desktop --rune-bin ./target/debug/my-app --scene board --source ./my-app`
  - Mobile / native desktop via driver bridge: `flowshot explore com.example.app --platform mobile --driver-cmd ./my-driver`
  - Offline coverage audit: `flowshot audit flowshot-output --source ./my-app`
  - Deterministic codebase / component-tree / data-tree Mermaid & IR (TS/JS/React/React Native/Vue/Svelte/Solid/Go/Java/Kotlin+Compose/Swift+SwiftUI/Python/PHP/Rust/YAML/JSON): `flowshot code ./my-app --mode components --level 0`
  - Link screens/states to source code (Lean 4 verified): `flowshot link flowshot-output --source ./my-app`
  - Change-impact analysis (Lean 4 verified): `flowshot impact flowshot-output --source ./my-app --changed src/lib/pricing.ts`
- MCP: `flowshot mcp` serves `crawl_site`, `explore_app`, `get_qa_checklist`, `analyze_code`, `get_screen_code`, `get_code_impact`, `list_screens`, `get_screen`, and `open_viewer`.

## Limits worth knowing

- Logout links and buttons named like delete, remove or sign out are never clicked.
- `--max-pages` (default 50) caps page loads; matched URLs do not count against it.
- `--samples` (default 2) is how many URLs of one pattern load before the rest are matched without loading.
