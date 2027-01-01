import Std.Data.HashMap
import Std.Data.HashSet
import Flowshot.Tree
import Flowshot.Codeflow
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyzers.TypeScript
import Flowshot.Codeflow.Analyzers.WebSfc
import Flowshot.Codeflow.Analyzers.Systems
import Flowshot.Codeflow.Analyzers.MobileJvm
import Flowshot.Codeflow.Analyzers.Python
import Flowshot.Codeflow.Analyzers.Data

namespace Flowshot.Codeflow.Analyze

open Lean (toJson)
open Flowshot.Tree (dedupSorted)
open Flowshot.Codeflow (fnv1a64Hex)
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyzers.TypeScript
open Flowshot.Codeflow.Analyzers.WebSfc
open Flowshot.Codeflow.Analyzers.Systems
open Flowshot.Codeflow.Analyzers.MobileJvm
open Flowshot.Codeflow.Analyzers.Python
open Flowshot.Codeflow.Analyzers.Data

private def crossAdapterExts : List String :=
  [".ts", ".tsx", ".mts", ".cts", ".js", ".jsx", ".mjs", ".cjs", ".svelte", ".vue", ".astro", ".svelte.ts", ".svelte.js"]

private def resolveCrossAdapterRelative (fromPath spec : String) (known : Std.HashSet String) : Option String :=
  if !spec.startsWith "." && !spec.startsWith "@/" && !spec.startsWith "$lib/" then none
  else
    let rawBase :=
      if spec.startsWith "$lib/" then "src/lib/" ++ (spec.drop 5).toString
      else if spec.startsWith "@/" then "src/" ++ (spec.drop 2).toString
      else
        let dir := getDirectory fromPath
        if dir == "." then spec else dir ++ "/" ++ spec
    let norm := normalizePath rawBase
    if known.contains norm then some norm
    else
      let stripped :=
        match [".mjs", ".cjs", ".jsx", ".js"].find? (fun e => norm.toLower.endsWith e) with
        | some e => (norm.dropEnd e.length).toString
        | none => norm
      let cands :=
        crossAdapterExts.flatMap (fun e => [normalizePath (norm ++ e), normalizePath (stripped ++ e)]) ++
        [".ts", ".tsx", ".js", ".jsx", ".svelte", ".vue"].map (fun e => normalizePath (stripped ++ "/index" ++ e))
      cands.find? (fun c => known.contains c)

private def extBucket (path : String) : Option String :=
  let l := path.toLower
  if l.endsWith ".ts" || l.endsWith ".tsx" || l.endsWith ".mts" || l.endsWith ".cts" ||
     l.endsWith ".js" || l.endsWith ".jsx" || l.endsWith ".mjs" || l.endsWith ".cjs" then some "ts"
  else if l.endsWith ".svelte" then some "svelte"
  else if l.endsWith ".vue" then some "vue"
  else if l.endsWith ".astro" then some "astro"
  else if l.endsWith ".go" then some "go"
  else if l.endsWith ".rs" then some "rust"
  else if l.endsWith ".php" then some "php"
  else if l.endsWith ".java" then some "java"
  else if l.endsWith ".kt" || l.endsWith ".kts" then some "kotlin"
  else if l.endsWith ".swift" then some "swift"
  else if l.endsWith ".py" then some "python"
  else if l.endsWith ".json" || l.endsWith ".jsonc" then some "json"
  else if l.endsWith ".yml" || l.endsWith ".yaml" then some "yaml"
  else none

/-- Deterministically analyze any set of virtual files across all 17 supported languages/frameworks,
    resolve cross-adapter relative/dynamic imports (`.ts` <-> `.svelte` <-> `.vue`), canonically sort
    all outputs, and compute a deterministic FNV-1a digest. -/
def analyzeFiles (files : List VirtualFile) (projectName : String := "workspace") : CodeflowIR :=
  Id.run do
    let projName :=
      let t := projectName.trimAscii.toString
      if t.isEmpty then "workspace" else t
    let sorted := (files.map fun f => { f with path := normalizePath f.path }).toArray.qsort (fun a b => a.path < b.path)
    let mut buckets : Std.HashMap String (Array VirtualFile) := {}
    for f in sorted do
      if let some b := extBucket f.path then
        buckets := buckets.insert b ((buckets.getD b #[]).push f)

    let mut results : Array LanguageAnalysisResult := #[]
    if let some fs := buckets.get? "ts" then results := results.push (analyzeTypeScriptFiles fs.toList)
    if let some fs := buckets.get? "svelte" then results := results.push (analyzeSfcFiles fs.toList "svelte")
    if let some fs := buckets.get? "vue" then results := results.push (analyzeSfcFiles fs.toList "vue")
    if let some fs := buckets.get? "astro" then results := results.push (analyzeSfcFiles fs.toList "astro")
    if let some fs := buckets.get? "go" then results := results.push (analyzeGoFiles fs.toList)
    if let some fs := buckets.get? "rust" then results := results.push (analyzeRustFiles fs.toList)
    if let some fs := buckets.get? "php" then results := results.push (analyzePhpFiles fs.toList)
    if let some fs := buckets.get? "java" then results := results.push (analyzeJavaFiles fs.toList)
    if let some fs := buckets.get? "kotlin" then results := results.push (analyzeKotlinFiles fs.toList)
    if let some fs := buckets.get? "swift" then results := results.push (analyzeSwiftFiles fs.toList)
    if let some fs := buckets.get? "python" then results := results.push (analyzePythonFiles fs.toList)
    if let some fs := buckets.get? "json" then results := results.push (analyzeJsonFiles fs.toList)
    if let some fs := buckets.get? "yaml" then results := results.push (analyzeYamlFiles fs.toList)

    let mut modules : Array ModuleNode := #[]
    let mut modEdges : Array ModuleEdge := #[]
    let mut symbols : Array SymbolNode := #[]
    let mut callEdges : Array CallEdge := #[]
    let mut components : Array ComponentNode := #[]
    let mut compEdges : Array ComponentEdge := #[]
    let mut dataTrees : Array DataTreeDocument := #[]
    let mut diagnostics : Array AnalyzerDiagnostic := #[]
    let mut langs : List String := []

    for r in results do
      langs := langs ++ r.languages
      for m in r.modules do modules := modules.push m
      for e in r.moduleEdges do modEdges := modEdges.push e
      for s in r.symbols do symbols := symbols.push s
      for e in r.callEdges do callEdges := callEdges.push e
      for c in r.components do components := components.push c
      for e in r.componentEdges do compEdges := compEdges.push e
      for d in r.dataTrees do dataTrees := dataTrees.push d
      for dg in r.diagnostics do diagnostics := diagnostics.push dg

    -- Cross-adapter relative import resolution pass (`.ts` <-> `.svelte` <-> `.vue` + dynamic `import()`)
    let mut allPaths : Std.HashSet String := {}
    for m in modules do allPaths := allPaths.insert m.path
    let mut existingEdgeIds : Std.HashSet String := {}
    for e in modEdges do existingEdgeIds := existingEdgeIds.insert e.id

    for idx in [0:modules.size] do
      let mod := modules[idx]!
      let mut changed := false
      let mut newImps : Array ModuleImport := #[]
      for imp in mod.imports do
        if imp.resolvedModuleId.isSome then
          newImps := newImps.push imp
        else
          match resolveCrossAdapterRelative mod.path imp.specifier allPaths with
          | none => newImps := newImps.push imp
          | some targetPath =>
              let targetModId := makeModuleId targetPath
              if targetModId == mod.id then
                newImps := newImps.push imp
              else
                changed := true
                let ek := if imp.isTypeOnly then "type-import" else "import"
                let eid := makeModuleEdgeId mod.id targetModId ek
                if !existingEdgeIds.contains eid then
                  existingEdgeIds := existingEdgeIds.insert eid
                  modEdges := modEdges.push {
                    id := eid, fromModuleId := mod.id, toModuleId := targetModId,
                    kind := ek, specifiers := imp.specifiers.map (·.localName), line := imp.span.startLine
                  }
                newImps := newImps.push { imp with resolvedModuleId := some targetModId, isExternal := false }
      if changed then
        modules := modules.set! idx { mod with imports := newImps.toList }

    let sortedModules := (modules.qsort (fun a b => a.id < b.id)).toList
    let sortedModEdges := (modEdges.qsort (fun a b =>
      if a.fromModuleId != b.fromModuleId then a.fromModuleId < b.fromModuleId
      else if a.toModuleId != b.toModuleId then a.toModuleId < b.toModuleId
      else a.kind < b.kind)).toList
    let sortedSymbols := (symbols.qsort (fun a b => a.id < b.id)).toList
    let sortedCallEdges := (callEdges.qsort (fun a b =>
      if a.fromSymbolId != b.fromSymbolId then a.fromSymbolId < b.fromSymbolId
      else if a.toSymbolId != b.toSymbolId then a.toSymbolId < b.toSymbolId
      else a.line < b.line)).toList
    let sortedComponents := (components.qsort (fun a b => a.id < b.id)).toList
    let sortedCompEdges := (compEdges.qsort (fun a b =>
      if a.fromComponentId != b.fromComponentId then a.fromComponentId < b.fromComponentId
      else a.toComponentName < b.toComponentName)).toList
    let sortedDataTrees := (dataTrees.qsort (fun a b => a.id < b.id)).toList
    let sortedDiags := (diagnostics.qsort (fun a b => a.file < b.file)).toList
    let sortedLangs := dedupSorted langs

    let cfgNodeCount := sortedSymbols.foldl (fun acc s => acc + match s.cfg with | some g => g.nodes.length | none => 0) 0
    let dataNodeCount := sortedDataTrees.foldl (fun acc d => acc + d.nodes.length) 0
    let stats : IrStats := {
      moduleCount := sortedModules.length
      symbolCount := sortedSymbols.length
      moduleEdgeCount := sortedModEdges.length
      callEdgeCount := sortedCallEdges.length
      cfgNodeCount
      componentCount := sortedComponents.length
      componentEdgeCount := sortedCompEdges.length
      dataDocumentCount := sortedDataTrees.length
      dataNodeCount
    }
    let digestSeed :=
      projName ++ "|" ++ String.intercalate "," sortedLangs ++ "|" ++
      String.intercalate "," (sortedModules.map (·.id)) ++ "|" ++
      String.intercalate "," (sortedModEdges.map (·.id)) ++ "|" ++
      String.intercalate "," (sortedSymbols.map (·.id)) ++ "|" ++
      String.intercalate "," (sortedComponents.map (·.id)) ++ "|" ++
      String.intercalate "," (sortedDataTrees.map (·.id))
    return {
      schemaVersion := IR_SCHEMA_VERSION
      projectName := projName
      languages := sortedLangs
      digest := fnv1a64Hex digestSeed
      stats
      modules := sortedModules
      moduleEdges := sortedModEdges
      symbols := sortedSymbols
      callEdges := sortedCallEdges
      components := sortedComponents
      componentEdges := sortedCompEdges
      dataTrees := sortedDataTrees
      diagnostics := sortedDiags
    }

-- ============================================================================
-- Deterministic Filesystem Loader in Pure Lean 4
-- ============================================================================

private def skipDirs : List String :=
  [ "node_modules", ".git", ".jj", ".lake", ".next", ".nuxt", ".svelte-kit", ".astro"
  , ".turbo", ".cache", "dist", "dist-inspect", "build", "target", "coverage", "__pycache__"
  , ".venv", "venv", "vendor", "flowshot-output", "e2e-artifacts", ".playwright", "Pods", ".build" ]

private def skipLockFiles : List String :=
  [ "package-lock.json", "pnpm-lock.yaml", "yarn.lock", "Cargo.lock", "composer.lock"
  , "poetry.lock", "uv.lock", "Package.resolved", "lake-manifest.json" ]

private partial def loadVirtualFilesLoop (root dir : System.FilePath) (relPrefix : String)
    (excludeDirs : List String) (acc : Array VirtualFile) : IO (Array VirtualFile) := do
  let entries ←
    try dir.readDir
    catch _ => pure #[]
  let sorted := entries.qsort (fun a b => a.fileName < b.fileName)
  let mut out := acc
  for entry in sorted do
    let name := entry.fileName
    let full := entry.path
    let rel := if relPrefix.isEmpty then name else relPrefix ++ "/" ++ name
    let isDir ←
      try full.isDir
      catch _ => pure false
    if isDir then
      if !skipDirs.contains name && !excludeDirs.contains full.toString && !excludeDirs.contains rel then
        out ← loadVirtualFilesLoop root full rel excludeDirs out
    else
      if !skipLockFiles.contains name && (extBucket rel).isSome then
        let md? ←
          try some <$> full.metadata
          catch _ => pure none
        let tooBig := match md? with
          | some md => md.byteSize > 524288
          | none => false
        if !tooBig then
          let content? ←
            try some <$> IO.FS.readFile full
            catch _ => pure none
          if let some content := content? then
            out := out.push { path := rel, content }
  pure out

/-- Load and analyze a local directory in pure Lean 4. -/
def analyzeDirectory (sourceDir : System.FilePath) (excludeDirs : List String := []) : IO CodeflowIR := do
  let files ← loadVirtualFilesLoop sourceDir sourceDir "" excludeDirs #[]
  let projName := sourceDir.fileName.getD "workspace"
  pure (analyzeFiles files.toList projName)

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

theorem analyzeFiles_deterministic {f₁ f₂ : List VirtualFile} {p₁ p₂ : String}
    (hf : f₁ = f₂) (hp : p₁ = p₂) :
    analyzeFiles f₁ p₁ = analyzeFiles f₂ p₂ := by
  subst hf; subst hp; rfl

end Flowshot.Codeflow.Analyze
