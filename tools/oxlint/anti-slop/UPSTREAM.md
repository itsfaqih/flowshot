# anti-slop provenance

- Source: github.com/dmmulroy/anti-slop, skill `install-anti-slop`, installed with `vp dlx skills@1.7.6 add dmmulroy/anti-slop -s install-anti-slop` and copied by its `scripts/install.mjs` on 2026-11-07.
- Source identity: upstream commit `13909c9e07590f5a85d93c62712259fe14a883f7` (HEAD on 2026-11-07). A clone at that commit matched the installed skill byte for byte (`diff -r`), and `skills-lock.json` records the skill's `computedHash` (`1b9b5d3c…`).
- Installed paths: `index.ts` (generic rules), with its `rules/`, `shared/` and `vendor/` helpers. The Effect rule group is not installed, since flowshot does not use Effect.
- Copied from the software-factory project's vendored copy of the same commit, which carries the deviations below.

## Deviations

- Every `@oxlint/plugins` import reads `vite-plus/lint/plugins`. Vite+ re-exports the plugin API that matches its bundled Oxlint, and `@oxlint/plugins` does not resolve from this directory under pnpm's strict layout.
- Two lines satisfy the repo's strict compiler set, since `tsconfig.tools.json` type-checks this plugin: `rules/no-runtime-typeof.ts` reads `option["allowInTypeGuards"]` (`noPropertyAccessFromIndexSignature`), and `shared/dictionary-types.ts` returns `unsafeMembers[0] ?? null` (`noUncheckedIndexedAccess`).
