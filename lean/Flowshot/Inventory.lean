import Lean.Data.Json
import Flowshot.Tree
import Flowshot.Coverage

namespace Flowshot.Inventory

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Tree
open Flowshot.Coverage

structure SeedFieldValue where
  matchPattern : String
  value : String
  deriving Repr, BEq, Inhabited

structure SeedConfig where
  formValues : List SeedFieldValue := []
  extraUrls : List String := []
  targets : List StaticTarget := []
  destructiveKeywords : Option (List String) := none
  deriving Repr, BEq, Inhabited

private def ignoredDirs : List String :=
  [ "node_modules", ".git", ".jj", ".next", ".svelte-kit", ".astro", ".turbo"
  , ".cache", "dist", "build", "target", "coverage", ".lake", "e2e-artifacts"
  ]

private def hasSubstr (s needle : String) : Bool :=
  !needle.isEmpty && (s.splitOn needle).length > 1

private def normalizeDynamicSegment (seg : String) : Option String :=
  if seg.isEmpty || seg.startsWith "(" || seg.startsWith "@" then none
  else if (seg.startsWith "[..." && seg.endsWith "]") ||
          (seg.startsWith "[[..." && seg.endsWith "]]") then some ":param"
  else if (seg.startsWith "[" && seg.endsWith "]") || seg.startsWith "$" then some ":id"
  else some seg

def formatRouteFromSegments (segments : List String) : String :=
  let mapped := segments.filterMap normalizeDynamicSegment
  if mapped.isEmpty then "/" else "/" ++ String.intercalate "/" mapped

private def stripExt (s : String) (exts : List String) : Option String :=
  match exts.find? (fun ext => s.endsWith ext) with
  | none => none
  | some ext => some (s.dropEnd ext.length).toString

private def afterMarker (rel marker : String) : Option String :=
  if rel.startsWith marker then some (rel.drop marker.length).toString
  else
    let slashMarker := "/" ++ marker
    match rel.splitOn slashMarker with
    | [] | [_] => none
    | _ :: tail => some (String.intercalate slashMarker tail)

private def isJsTsPageFile (name : String) : Bool :=
  name == "page.tsx" || name == "page.ts" || name == "page.jsx" || name == "page.js"

/-- Next.js App Router (`app/**/page.{tsx,ts,jsx,js}` or `src/app/**/page.*`). -/
def routeFromNextApp (rel : String) : Option String :=
  let rest? := afterMarker rel "src/app/" |>.orElse fun _ => afterMarker rel "app/"
  match rest? with
  | none => none
  | some rest =>
      let parts := rest.splitOn "/"
      match parts.reverse with
      | [] => none
      | leaf :: dirRev =>
          if isJsTsPageFile leaf then some (formatRouteFromSegments dirRev.reverse)
          else none

private def isNonHtmlPagesFile (raw : String) : Bool :=
  let lower := raw.toLower
  raw.startsWith "api/" || raw.startsWith "_" ||
  lower.endsWith ".txt" || lower.endsWith ".xml" || lower.endsWith ".json" ||
  lower.endsWith ".rss" || lower.endsWith ".atom" || lower.endsWith ".ico" ||
  lower.endsWith ".png" || lower.endsWith ".svg" || lower.endsWith ".css" || lower.endsWith ".js"

/-- Next.js Pages Router (`pages/**/*.{tsx,ts,jsx,js}`). -/
def routeFromNextPages (rel : String) : Option String :=
  let rest? := afterMarker rel "src/pages/" |>.orElse fun _ => afterMarker rel "pages/"
  match rest? with
  | none => none
  | some rest =>
      match stripExt rest [".tsx", ".ts", ".jsx", ".js"] with
      | none => none
      | some raw =>
          if isNonHtmlPagesFile raw then none
          else
            let segs := raw.splitOn "/"
            let trimmed :=
              match segs.reverse with
              | "index" :: initRev => initRev.reverse
              | _ => segs
            some (formatRouteFromSegments trimmed)

/-- SvelteKit (`src/routes/**/+page.svelte`). -/
def routeFromSvelteKit (rel : String) : Option String :=
  match afterMarker rel "src/routes/" with
  | none => none
  | some rest =>
      let parts := rest.splitOn "/"
      match parts.reverse with
      | "+page.svelte" :: dirRev => some (formatRouteFromSegments dirRev.reverse)
      | _ => none

/-- Astro (`src/pages/**/*.astro`). -/
def routeFromAstro (rel : String) : Option String :=
  match afterMarker rel "src/pages/" with
  | none => none
  | some rest =>
      match stripExt rest [".astro"] with
      | none => none
      | some raw =>
          let segs := raw.splitOn "/"
          let leaf := segs.reverse.headD ""
          if segs.any (fun p => p.startsWith "_") then none
          else
            let trimmed :=
              match segs.reverse with
              | "index" :: initRev => initRev.reverse
              | _ => segs
            some (formatRouteFromSegments trimmed)

/-- TanStack Router (nested and flat dot-delimited `src/routes/**/*.{tsx,ts}`),
    skipping SvelteKit `+*.ts` companion files and pure layout files (`__root`, `_app`). -/
def routeFromTanStack (rel : String) : Option String :=
  match afterMarker rel "src/routes/" with
  | none => none
  | some rest =>
      match stripExt rest [".tsx", ".ts"] with
      | none => none
      | some raw =>
          if hasSubstr raw ".test." || hasSubstr raw ".spec." then none
          else
            let parts := raw.splitOn "/"
            match parts.reverse with
            | [] => none
            | filePart :: dirRev =>
                if filePart.startsWith "+" then none
                else
                  let dotParts := filePart.splitOn "."
                  if dotParts.all (fun p => p.startsWith "_") then none
                  else
                    let combined := (dirRev.reverse ++ dotParts).filter fun p =>
                      !p.isEmpty && p != "index" && !p.startsWith "_"
                    some (formatRouteFromSegments combined)

/-- Extract `createRoute({ ..., path: "/..." })` code-defined TanStack routes. -/
def extractCodeTanStackRoutes (source relFile : String) : List StaticTarget :=
  if !hasSubstr source "createRoute" then []
  else
    let chunks := (source.splitOn "createRoute").drop 1
    chunks.filterMap fun chunk =>
      let window := (chunk.take 400).toString
      match window.splitOn "path" with
      | [] | [_] => none
      | _ :: afterPath :: _ =>
          let trimmed := afterPath.trimAsciiStart.toString
          if !trimmed.startsWith ":" then none
          else
            let afterColon := (trimmed.drop 1).toString.trimAsciiStart.toString
            let quote? :=
              if afterColon.startsWith "\"" then some '"'
              else if afterColon.startsWith "'" then some '\''
              else none
            match quote? with
            | none => none
            | some q =>
                let body := (afterColon.drop 1).toString
                match body.splitOn (String.singleton q) with
                | rawPath :: _ =>
                    if rawPath.isEmpty then none
                    else
                      let segs := (rawPath.splitOn "/").filter (fun p => !p.isEmpty)
                      let normalized := formatRouteFromSegments segs
                      some { id := "route:" ++ normalized, kind := "route", pattern := normalized, sourceFile := relFile }
                | _ => none

/-- Extract Rust/Anomaly Rune `const DEMO_SCENES: ... = [ ("name", ...), ... ];`. -/
def extractRuneDemoScenes (rustSource relFile : String) : List StaticTarget :=
  match rustSource.splitOn "const DEMO_SCENES:" with
  | [] | [_] => []
  | _ :: afterMarker :: _ =>
      let body :=
        match afterMarker.splitOn "\n];" with
        | b :: _ => b
        | [] => ""
      let lines := body.splitOn "\n"
      lines.filterMap fun line =>
        let isItem := line.startsWith "    (\"" || line.startsWith "        \""
        if !isItem then none
        else
          match line.splitOn "\"" with
          | _ :: name :: _ =>
              if name.isEmpty then none
              else some { id := "scene:" ++ name, kind := "scene", pattern := name, sourceFile := relFile }
          | _ => none

private def fileBaseStem (rel ext : String) : String :=
  let fileName := (rel.splitOn "/").reverse.headD rel
  if fileName.endsWith ext then (fileName.dropEnd ext.length).toString else fileName

def screenFromSwift (rel : String) : Option String :=
  if !rel.endsWith "Screen.swift" then none
  else
    let stem := fileBaseStem rel ".swift"
    if stem == "Screen" then none else some stem

def screenFromKotlin (rel : String) : Option String :=
  if !rel.endsWith "Screen.kt" then none
  else
    let stem := fileBaseStem rel ".kt"
    if stem == "Screen" then none else some stem

def screenFromReactNative (rel content : String) : Option String :=
  let ext? :=
    if rel.endsWith "Screen.tsx" then some ".tsx"
    else if rel.endsWith "Screen.jsx" then some ".jsx"
    else none
  match ext? with
  | none => none
  | some ext =>
      let hasRnImport :=
        hasSubstr content "\"react-native\"" || hasSubstr content "'react-native'" ||
        hasSubstr content "\"expo-router\"" || hasSubstr content "'expo-router'" ||
        hasSubstr content "@react-navigation/"
      if !hasRnImport then none
      else
        let stem := fileBaseStem rel ext
        if stem == "Screen" then none else some stem

/-- Resolve `<script type="module" src="/src/main.ts">` inside an SPA `index.html`. -/
def resolveHtmlScriptEntry (htmlRel htmlContent : String) (knownRelPaths : List String) : String :=
  let htmlDir :=
    match (htmlRel.splitOn "/").reverse with
    | [] | [_] => ""
    | _ :: dirRev => String.intercalate "/" dirRev.reverse
  let scriptChunks := (htmlContent.splitOn "<script").drop 1
  let candidates := scriptChunks.filterMap fun chunk =>
    let tag := (chunk.splitOn ">").headD ""
    match tag.splitOn "src=" with
    | [] | [_] => none
    | _ :: afterSrc :: _ =>
        let t := afterSrc.trimAsciiStart.toString
        let q? :=
          if t.startsWith "\"" then some '"'
          else if t.startsWith "'" then some '\''
          else none
        match q? with
        | none => none
        | some q =>
            let rawSrc := ((t.drop 1).toString.splitOn (String.singleton q)).headD "" |>.trimAscii.toString
            if rawSrc.isEmpty || rawSrc.startsWith "http://" || rawSrc.startsWith "https://" then none
            else
              let noDot := if rawSrc.startsWith "./" then (rawSrc.drop 2).toString else rawSrc
              let cleaned := String.ofList (noDot.toList.dropWhile (· == '/'))
              let joined := if htmlDir.isEmpty then cleaned else htmlDir ++ "/" ++ cleaned
              if knownRelPaths.contains joined then some joined
              else if knownRelPaths.contains cleaned then some cleaned
              else none
  candidates.headD htmlRel

/-- Kind of a page that is shown instead of another one (Astro's `404.astro`). No link leads to it,
    so it is listed and linked to code but is not part of the coverage audit. -/
def errorPageKind : String := "error_page"

private def webTargetKinds : List String := ["route", "page", "modal", "state", errorPageKind]
private def nativeTargetKinds : List String := ["scene", "screen", "modal", "state"]
private def cliTargetKinds : List String := ["command", "subcommand", "state"]
private def tuiTargetKinds : List String := ["tui_view", "screen", "state"]
private def httpTargetKinds : List String := ["endpoint"]
private def wsTargetKinds : List String := ["ws_event", "endpoint"]
private def mcpTargetKinds : List String := ["mcp_tool", "mcp_resource", "mcp_prompt"]

/-- Extract quoted string argument immediately after a known marker like `.get("` or `mkTool "`. -/
private def extractQuotedAfterMarker (content marker : String) : List String :=
  (content.splitOn marker).drop 1 |>.filterMap fun chunk =>
    let val := (chunk.splitOn "\"").headD "" |>.trimAscii.toString
    if val.isEmpty || val.length > 80 || val.contains '\n' then none else some val

/-- Extract HTTP endpoints from OpenAPI YAML/JSON specs (`paths:` section). -/
private def extractOpenApiTargets (rel content : String) : List StaticTarget :=
  let lowerRel := rel.toLower
  if !(lowerRel.endsWith "openapi.yaml" || lowerRel.endsWith "openapi.yml" || lowerRel.endsWith "openapi.json" ||
       hasSubstr lowerRel "openapi") then []
  else if lowerRel.endsWith ".json" then
    match Json.parse content with
    | .ok j =>
        match j.getObjVal? "paths" with
        | .ok (.obj pathsObj) =>
            pathsObj.toList.flatMap fun (pathStr, methodsVal) =>
              if !pathStr.startsWith "/" then []
              else match methodsVal with
                | .obj mObj =>
                    mObj.toList.filterMap fun (meth, _) =>
                      let ml := meth.toLower
                      if ["get", "post", "put", "patch", "delete"].contains ml then
                        let mu := ml.toUpper
                        some { id := s!"endpoint:{mu} {pathStr}", kind := "endpoint", pattern := s!"{mu} {pathStr}", sourceFile := rel }
                      else none
                | _ => [{ id := s!"endpoint:GET {pathStr}", kind := "endpoint", pattern := s!"GET {pathStr}", sourceFile := rel }]
        | _ => []
    | .error _ => []
  else
    -- Pure Lean YAML `paths:` scanner (handles standard 2-space indented OpenAPI 3.x YAML)
    let lines := content.splitOn "\n"
    let rec walk (inPaths : Bool) (curPath : Option String) (acc : List StaticTarget) : List String → List StaticTarget
      | [] => acc.reverse
      | ln :: rest =>
          let trimmed := ln.trimAscii.toString
          let indent := (ln.toList.takeWhile (· == ' ')).length
          if trimmed.isEmpty || trimmed.startsWith "#" then walk inPaths curPath acc rest
          else if indent == 0 then
            if trimmed == "paths:" then walk true none acc rest
            else walk false none acc rest
          else if !inPaths then walk false none acc rest
          else if trimmed.startsWith "/" && trimmed.endsWith ":" then
            let p := (trimmed.dropEnd 1).toString.trimAscii.toString
            walk true (some p) acc rest
          else if trimmed.startsWith "\"/" && trimmed.endsWith "\":" then
            let p := ((trimmed.drop 1).toString.dropEnd 2).toString
            walk true (some p) acc rest
          else
            match curPath with
            | some p =>
                let mRaw := (trimmed.splitOn ":").headD "" |>.trimAscii.toString.toLower
                if ["get", "post", "put", "patch", "delete"].contains mRaw then
                  let mu := mRaw.toUpper
                  let t : StaticTarget := { id := s!"endpoint:{mu} {p}", kind := "endpoint", pattern := s!"{mu} {p}", sourceFile := rel }
                  walk true (some p) (t :: acc) rest
                else walk true curPath acc rest
            | none => walk true none acc rest
    walk false none [] lines

private def isTestOrFakeSource (rel : String) : Bool :=
  let lower := ("/" ++ rel).toLower
  lower.endsWith "_test.go" || lower.endsWith ".test.ts" || lower.endsWith ".test.tsx" ||
  lower.endsWith ".spec.ts" || lower.endsWith ".spec.tsx" || lower.endsWith ".test.js" ||
  hasSubstr lower "/fakes/" || hasSubstr lower "/testkit/" || hasSubstr lower "/mocks/" ||
  hasSubstr lower "/__tests__/" || hasSubstr lower "/fixtures/"

/-- The quoted value right after `key:` in a piece of source. -/
private def quotedField (source key : String) : Option String :=
  match source.splitOn (key ++ ":") with
  | _ :: after :: _ =>
      let t := after.trimAsciiStart.toString
      ["\"", "'", "`"].findSome? fun q =>
        if t.startsWith q then some (((t.drop 1).toString.splitOn q).headD "") else none
  | _ => none

/-- Routes declared as object literals: `{ method: "POST", path: "api/projects", … }`, in either
    order, as typed API contracts write them. -/
def extractRouteLiterals (source : String) : List (String × String) :=
  let verbs := ["GET", "POST", "PUT", "PATCH", "DELETE"]
  let chunks := source.splitOn "method:"
  (chunks.zip (chunks.drop 1)).filterMap fun (before, after) => do
    let meth ← quotedField ("method:" ++ (after.take 20).toString) "method"
    if !verbs.contains meth.toUpper then none
    let inLiteral := ((after.take 300).toString.splitOn "}").headD ""
    let lead := ((before.splitOn "{").getLast?).getD ""
    let path ← (quotedField inLiteral "path").orElse fun _ => quotedField lead "path"
    some (meth.toUpper, if path.startsWith "/" then path else "/" ++ path)

private def extractProtocolTargets (rel content : String) : List StaticTarget :=
  if isTestOrFakeSource rel then []
  else
  let httpMethodMarkers : List (String × String) := [
    (".get(\"", "GET"), (".post(\"", "POST"), (".put(\"", "PUT"), (".patch(\"", "PATCH"), (".delete(\"", "DELETE"),
    (".Get(\"", "GET"), (".Post(\"", "POST"), (".Put(\"", "PUT"), (".Patch(\"", "PATCH"), (".Delete(\"", "DELETE"),
    ("HandleFunc(\"", "GET"), ("Handle(\"", "GET"),
    ("http.MethodGet+\" \"+options.BaseURL+\"", "GET"),
    ("http.MethodPost+\" \"+options.BaseURL+\"", "POST"),
    ("http.MethodPut+\" \"+options.BaseURL+\"", "PUT"),
    ("http.MethodPatch+\" \"+options.BaseURL+\"", "PATCH"),
    ("http.MethodDelete+\" \"+options.BaseURL+\"", "DELETE"),
    ("@GetMapping(\"", "GET"), ("@PostMapping(\"", "POST"), ("#[get(\"", "GET"), ("#[post(\"", "POST"),
    ("pathname == \"/api/", "GET"), ("pathname === \"/api/", "GET"),
    ("pathname === '/api/", "GET"), ("pathname.startsWith(\"/api/", "GET")
  ]
  let httpRoutes := httpMethodMarkers.flatMap fun (m, defaultMethod) =>
    (extractQuotedAfterMarker content m).filterMap fun r =>
      let raw :=
        if m.endsWith "/api/" then "/api/" ++ r
        else r
      let cleanRaw :=
        if m.endsWith "'/api/" then (raw.splitOn "'").headD raw
        else raw
      -- Handle Go 1.22+ ServeMux `"GET /path"` or `"POST /path"` patterns
      let (meth, pathPart) :=
        match cleanRaw.splitOn " " with
        | [mStr, pStr] =>
            let mu := mStr.toUpper
            if ["GET", "POST", "PUT", "PATCH", "DELETE"].contains mu && pStr.startsWith "/" then (mu, pStr)
            else (defaultMethod, cleanRaw)
        | _ => (defaultMethod, cleanRaw)
      if pathPart.startsWith "/" then
        some { id := s!"endpoint:{meth} {pathPart}", kind := "endpoint", pattern := s!"{meth} {pathPart}", sourceFile := rel }
      else none
  let literalRoutes := (extractRouteLiterals content).map fun (meth, path) =>
    { id := s!"endpoint:{meth} {path}", kind := "endpoint", pattern := s!"{meth} {path}", sourceFile := rel : StaticTarget }
  let openApiRoutes := extractOpenApiTargets rel content
  let wsMarkers := ["ws.on(\"", "socket.on(\"", "| \"ping\" =>", "| \"topology\" =>"]
  let wsEvents := wsMarkers.take 2 |>.flatMap fun m =>
    (extractQuotedAfterMarker content m).map fun ev =>
      { id := "ws_event:" ++ ev, kind := "ws_event", pattern := "ws:/" ++ ev, sourceFile := rel }
  let mcpMarkers := ["mkTool \"", "server.tool(\"", "registerTool(\""]
  let mcpTools := mcpMarkers.flatMap fun m =>
    (extractQuotedAfterMarker content m).map fun t =>
      { id := "mcp_tool:" ++ t, kind := "mcp_tool", pattern := "mcp:/tool/" ++ t, sourceFile := rel }
  httpRoutes ++ literalRoutes ++ openApiRoutes ++ wsEvents ++ mcpTools

/-- Filter auto-extracted static targets to those relevant for the active platform. -/
def filterInventoryForPlatform (targets : List StaticTarget) (platform : String) : List StaticTarget :=
  let allowed :=
    if platform == "web" || platform == "electron" then webTargetKinds
    else if platform == "cli" then cliTargetKinds
    else if platform == "tui" then tuiTargetKinds
    else if platform == "http" then httpTargetKinds
    else if platform == "ws" then wsTargetKinds
    else if platform == "mcp" then mcpTargetKinds
    else nativeTargetKinds
  targets.filter (fun t => allowed.contains t.kind)

/-- Pure inventory extraction over `(relPath, content)` pairs (ideal for tests and Lean proofs). -/
def extractStaticInventoryFromFiles (files : List (String × String)) : List StaticTarget :=
  let sortedFiles := (files.toArray.qsort (fun a b => a.1 < b.1)).toList
  let knownRelPaths := sortedFiles.map (·.1)
  let isAstro := knownRelPaths.any fun rel => (afterMarker rel "src/pages/").isSome && rel.endsWith ".astro"
  let initial :=
    sortedFiles.foldl (fun (acc : List StaticTarget × Bool × List (String × String)) (rel, content) =>
      let (targs, hasWeb, htmls) := acc
      let addIfNew (ts : List StaticTarget) (t : StaticTarget) : List StaticTarget :=
        if ts.any (fun x => x.id == t.id) then ts else t :: ts
      -- In an Astro project a script under `src/pages` answers a request, like `robots.txt.ts`
      let astroEndpoint? :=
        if !isAstro then none
        else (afterMarker rel "src/pages/").bind fun rest => (stripExt rest [".ts", ".js"]).map fun raw =>
          "GET " ++ formatRouteFromSegments (raw.splitOn "/")
      let webRoute? :=
        routeFromNextApp rel
        |>.orElse (fun _ => if astroEndpoint?.isSome then none else routeFromNextPages rel)
        |>.orElse (fun _ => routeFromSvelteKit rel)
        |>.orElse (fun _ => routeFromAstro rel)
        |>.orElse (fun _ => routeFromTanStack rel)
      let (targs1, hasWeb1) :=
        match webRoute? with
        | some r =>
            let kind := if isAstro && ["/404", "/500"].any (r.endsWith ·) then errorPageKind else "route"
            (addIfNew targs { id := "route:" ++ r, kind, pattern := r, sourceFile := rel }, true)
        | none =>
            match astroEndpoint? with
            | some e => (addIfNew targs { id := "endpoint:" ++ e, kind := "endpoint", pattern := e, sourceFile := rel }, hasWeb)
            | none => (targs, hasWeb)
      let (targs2, hasWeb2) :=
        if rel.endsWith "/router.tsx" || rel.endsWith "/router.ts" || rel == "router.tsx" || rel == "router.ts" then
          let cr := extractCodeTanStackRoutes content rel
          (cr.foldl addIfNew targs1, hasWeb1 || !cr.isEmpty)
        else (targs1, hasWeb1)
      let targs3 :=
        if rel.endsWith "/scenes.rs" || rel == "scenes.rs" then
          (extractRuneDemoScenes content rel).foldl addIfNew targs2
        else targs2
      let targs4 :=
        match screenFromSwift rel with
        | some s => addIfNew targs3 { id := "screen:" ++ s, kind := "screen", pattern := s, sourceFile := rel }
        | none => targs3
      let targs5 :=
        match screenFromKotlin rel with
        | some s => addIfNew targs4 { id := "screen:" ++ s, kind := "screen", pattern := s, sourceFile := rel }
        | none => targs4
      let targs6 :=
        match screenFromReactNative rel content with
        | some s => addIfNew targs5 { id := "screen:" ++ s, kind := "screen", pattern := s, sourceFile := rel }
        | none => targs5
      let targs7 :=
        if !content.isEmpty then
          (extractProtocolTargets rel content).foldl addIfNew targs6
        else targs6
      let htmls1 :=
        if rel == "index.html" || rel == "landing/index.html" then (rel, content) :: htmls else htmls
      (targs7, hasWeb2, htmls1)) ([], false, [])
  let (targs, hasWeb, htmls) := initial
  let finalTargs :=
    if hasWeb then targs
    else
      htmls.reverse.foldl (fun ts (rel, content) =>
        if ts.any (fun x => x.id == "page:/") then ts
        else
          let resolved := resolveHtmlScriptEntry rel content knownRelPaths
          { id := "page:/", kind := "page", pattern := "/", sourceFile := resolved } :: ts) targs
  (finalTargs.toArray.qsort (fun a b => a.id < b.id)).toList

private partial def walkRelFiles (root dir : System.FilePath) (relPrefix : String) : IO (List String) := do
  let entries ←
    try dir.readDir
    catch _ => pure #[]
  let sorted := entries.qsort (fun a b => a.fileName < b.fileName)
  let mut acc : List String := []
  for entry in sorted do
    let name := entry.fileName
    let full := entry.path
    let rel := if relPrefix.isEmpty then name else relPrefix ++ "/" ++ name
    let isDir ←
      try full.isDir
      catch _ => pure false
    if isDir then
      if !ignoredDirs.contains name then
        let nested ← walkRelFiles root full rel
        acc := acc ++ nested
    else
      acc := acc ++ [rel]
  pure acc

private def parseDeclarativeInventoryJson (raw : String) : Except String (List StaticTarget) := do
  let j ← Json.parse raw
  let arr ← (j.getObjVal? "targets").bind Json.getArr?
  arr.toList.mapM fun item => do
    let id ← (item.getObjVal? "id").bind Json.getStr?
    let kind ← (item.getObjVal? "kind").bind Json.getStr?
    let pattern ← (item.getObjVal? "pattern").bind Json.getStr?
    let sourceFile ← (item.getObjVal? "sourceFile").bind Json.getStr?
    pure { id, kind, pattern, sourceFile }

private def parseFeaturesMapJson (raw : String) : Except String (List StaticTarget) := do
  let j ← Json.parse raw
  let arr ← (j.getObjVal? "features").bind Json.getArr?
  let mut out : List StaticTarget := []
  for feat in arr do
    match (feat.getObjVal? "desktopScenes").bind Json.getArr? with
    | .ok scenes =>
        for s in scenes do
          match s.getStr? with
          | .ok name =>
              if !name.isEmpty then
                out := out ++ [{ id := "scene:" ++ name, kind := "scene", pattern := name, sourceFile := "docs/features.map.json" }]
          | .error _ => pure ()
    | .error _ => pure ()
  pure out

/-- Extract static inventory targets from a local source directory in pure Lean 4. -/
def extractStaticInventory (sourceDir : System.FilePath) : IO (List StaticTarget) := do
  let relPaths ← walkRelFiles sourceDir sourceDir ""
  let mut extraTargets : List StaticTarget := []
  let declPath := sourceDir / "flowshot.inventory.json"
  if ← declPath.pathExists then
    let raw ← IO.FS.readFile declPath
    match parseDeclarativeInventoryJson raw with
    | .ok ts => extraTargets := extraTargets ++ ts
    | .error err => throw (IO.userError s!"Invalid flowshot.inventory.json: {err}")
  let fmapPath := sourceDir / "docs" / "features.map.json"
  if ← fmapPath.pathExists then
    let raw ← IO.FS.readFile fmapPath
    match parseFeaturesMapJson raw with
    | .ok ts => extraTargets := extraTargets ++ ts
    | .error _ => pure ()
  let mut filesWithContent : List (String × String) := []
  for rel in relPaths do
    let lowerRel := rel.toLower
    let needsRead :=
      rel.endsWith "/router.tsx" || rel.endsWith "/router.ts" || rel == "router.tsx" || rel == "router.ts" ||
      rel.endsWith "/scenes.rs" || rel == "scenes.rs" ||
      rel.endsWith "Screen.tsx" || rel.endsWith "Screen.jsx" ||
      rel.endsWith ".go" ||
      lowerRel.endsWith "openapi.yaml" || lowerRel.endsWith "openapi.yml" || lowerRel.endsWith "openapi.json" ||
      rel.endsWith "/Mcp.lean" || rel.endsWith "/Server.lean" || rel.endsWith "/mcp.ts" || rel.endsWith "/server.ts" ||
      lowerRel.endsWith "routes.ts" || lowerRel.endsWith "routes.js" ||
      hasSubstr lowerRel "/routes/" && (lowerRel.endsWith ".ts" || lowerRel.endsWith ".js") ||
      rel == "index.html" || rel == "landing/index.html"
    let content ←
      if needsRead then
        try IO.FS.readFile (sourceDir / rel)
        catch _ => pure ""
      else pure ""
    filesWithContent := (rel, content) :: filesWithContent
  let extracted := extractStaticInventoryFromFiles filesWithContent.reverse
  let merged := extraTargets.foldl (fun acc t =>
    if acc.any (fun x => x.id == t.id) then acc else t :: acc) extracted
  pure ((merged.toArray.qsort (fun a b => a.id < b.id)).toList)

/-- Read an optional declarative seed config JSON file (`--seed <file>`). -/
def readSeedConfig (seedPath : System.FilePath) : IO SeedConfig := do
  let raw ← IO.FS.readFile seedPath
  let j ← match Json.parse raw with
    | .ok v => pure v
    | .error e => throw (IO.userError s!"Invalid seed JSON: {e}")
  let formValues : List SeedFieldValue :=
    match (j.getObjVal? "formValues").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap fun item =>
        match (item.getObjVal? "match").bind Json.getStr?, (item.getObjVal? "value").bind Json.getStr? with
        | .ok m, .ok v => some { matchPattern := m, value := v }
        | _, _ => none
    | .error _ => []
  let extraUrls : List String :=
    match (j.getObjVal? "extraUrls").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
    | .error _ => []
  let targets : List StaticTarget :=
    match parseDeclarativeInventoryJson raw with
    | .ok ts => ts
    | .error _ => []
  let destructiveKeywords : Option (List String) :=
    match (j.getObjVal? "destructiveKeywords").bind Json.getArr? with
    | .ok arr => some (arr.toList.filterMap (fun v => v.getStr?.toOption))
    | .error _ => none
  pure { formValues, extraUrls, targets, destructiveKeywords }

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

/-- `formatRouteFromSegments` always produces a route prefixed with `/`. -/
theorem formatRouteFromSegments_starts_slash (segs : List String) :
    ∃ tail, formatRouteFromSegments segs = "/" ++ tail := by
  unfold formatRouteFromSegments
  dsimp only
  split
  · exact ⟨"", rfl⟩
  · exact ⟨_, rfl⟩

/-- Platform filtering never introduces targets outside the input list. -/
theorem filterInventoryForPlatform_mem {targets : List StaticTarget} {platform : String} {t : StaticTarget}
    (h : t ∈ filterInventoryForPlatform targets platform) : t ∈ targets := by
  unfold filterInventoryForPlatform at h
  exact (List.mem_filter.mp h).1

/-- Pure static inventory extraction is deterministic. -/
theorem extractStaticInventoryFromFiles_deterministic {a b : List (String × String)} (h : a = b) :
    extractStaticInventoryFromFiles a = extractStaticInventoryFromFiles b :=
  congrArg extractStaticInventoryFromFiles h

end Flowshot.Inventory
