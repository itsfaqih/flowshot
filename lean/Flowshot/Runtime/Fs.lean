import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Protocol

namespace Flowshot.Runtime.Fs

open Lean (Json FromJson fromJson?)
open Flowshot.Graph

structure GraphBundle where
  states : List DiscoveredState
  transitions : List Transition
  deriving Repr, Inhabited

/-- Strict relative-path guard: rejects empty paths, leading slashes, absolute paths,
    NUL bytes, backslashes, and any empty, `.`, or `..` path segment. -/
def isSafeRelPath (p : String) : Bool :=
  if p.isEmpty || p.startsWith "/" || p.contains '\\' || p.contains '\x00' then false
  else if (System.FilePath.mk p).isAbsolute then false
  else
    let segs := p.splitOn "/"
    segs.all fun seg => !seg.isEmpty && seg != "." && seg != ".."

/-- Strict single-segment filename guard (for screen IDs and artifact filenames). -/
def isSafeFilename (name : String) : Bool :=
  isSafeRelPath name && !name.contains '/'

/-- Resolve `baseDir / relPath` strictly inside `baseDir`:
    verifies `isSafeRelPath`, existence, non-directory (no `EISDIR`), and that
    `IO.FS.realPath` stays strictly inside `realPath baseDir` (blocking symlink escapes). -/
def resolveContainedFile (baseDir : System.FilePath) (relPath : String) : IO (Option System.FilePath) := do
  if !isSafeRelPath relPath then return none
  let cand := baseDir / relPath
  if !(← cand.pathExists) then return none
  let isD ← try cand.isDir catch _ => pure true
  if isD then return none
  try
    let realBase := (← IO.FS.realPath baseDir).toString
    let realCand := (← IO.FS.realPath cand).toString
    let prefixBase := if realBase.endsWith "/" then realBase else realBase ++ "/"
    if realCand.startsWith prefixBase then pure (some cand) else pure none
  catch _ =>
    pure none

/-- Load discovered states and transitions from `qa-report.json` in `outDir`. -/
def loadGraphBundle (outDir : System.FilePath) : IO GraphBundle := do
  let qaPath := outDir / "qa-report.json"
  if !(← qaPath.pathExists) then
    throw (IO.userError s!"No qa-report.json found in {outDir}")
  let raw ← IO.FS.readFile qaPath
  let j ← match Json.parse raw with
    | .ok v => pure v
    | .error e => throw (IO.userError s!"Invalid qa-report.json: {e}")
  let states : List DiscoveredState :=
    match (j.getObjVal? "discovered").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
    | .error _ => []
  let transitions : List Transition :=
    match (j.getObjVal? "transitions").bind Json.getArr? with
    | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
    | .error _ => []
  pure { states, transitions }

end Flowshot.Runtime.Fs
