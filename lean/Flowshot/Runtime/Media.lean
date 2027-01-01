import Flowshot.Runtime.Fs

namespace Flowshot.Runtime.Media

open Flowshot.Runtime.Fs

private def runTool (cmd : String) (args : Array String) : IO (UInt32 × String × String) := do
  try
    let out ← IO.Process.output { cmd, args }
    pure (out.exitCode, out.stdout, out.stderr)
  catch err =>
    pure (127, "", toString err)

/-- Guard filesystem paths passed to `ffmpeg` so leading `-` is never parsed as an option flag. -/
private def safeFfmpegPath (p : System.FilePath) : String :=
  let s := p.toString
  if s.startsWith "-" then "./" ++ s else s

/-- Format milliseconds into `SS.mmm` seconds string suitable for `ffmpeg -ss` / `-to`. -/
def formatMsAsSec (ms : Nat) : String :=
  let secs := ms / 1000
  let rem := ms % 1000
  let pad :=
    if rem < 10 then "00" ++ toString rem
    else if rem < 100 then "0" ++ toString rem
    else toString rem
  s!"{secs}.{pad}"

/-- Check if `ffmpeg` is installed and runnable on `PATH`. -/
def checkFfmpeg : IO Bool := do
  let (code, _, _) ← runTool "ffmpeg" #["-version"]
  pure (code == 0)

/-- Probe media duration in milliseconds via `ffprobe` (returns `none` if unavailable). -/
def probeDurationMs (videoPath : System.FilePath) : IO (Option Nat) := do
  let (code, out, _) ← runTool "ffprobe" #[
    "-v", "error", "-show_entries", "format=duration",
    "-of", "default=noprint_wrappers=1:nokey=1", safeFfmpegPath videoPath
  ]
  if code != 0 then return none
  let trimmed := out.trimAscii.toString
  let parts := trimmed.splitOn "."
  match parts with
  | [whole] => pure (whole.toNat?.map (· * 1000))
  | whole :: frac :: _ =>
      match whole.toNat? with
      | none => pure none
      | some s =>
          let ms3 := ((frac ++ "000").take 3).toString.toNat?.getD 0
          pure (some (s * 1000 + ms3))
  | [] => pure none

/-- Trim `[startMs, endMs]` from `inputVideo` into a clean H.264 `outputClip`. -/
def clipVideo (inputVideo outputClip : System.FilePath) (startMs endMs : Nat) : IO Bool := do
  if !(← inputVideo.pathExists) then return false
  if let some parent := outputClip.parent then IO.FS.createDirAll parent
  let durMs := if endMs > startMs then endMs - startMs else 400
  let (code, _, _) ← runTool "ffmpeg" #[
    "-y", "-hide_banner", "-loglevel", "error",
    "-ss", formatMsAsSec startMs,
    "-i", safeFfmpegPath inputVideo,
    "-t", formatMsAsSec durMs,
    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-movflags", "+faststart",
    safeFfmpegPath outputClip
  ]
  pure (code == 0 && (← outputClip.pathExists))

/-- Export a slow-motion version (`factor` e.g. `"0.25"` -> 4x slower, `"0.5"` -> 2x slower) for animation debugging. -/
def exportSlowMo (inputVideo outputSlowMo : System.FilePath) (factor : String := "0.25") : IO Bool := do
  if !(← inputVideo.pathExists) then return false
  if let some parent := outputSlowMo.parent then IO.FS.createDirAll parent
  let ptsMult :=
    let f := factor.trimAscii.toString
    if f == "0.1" || f == "0.10" then "10.0"
    else if f == "0.2" || f == "0.20" then "5.0"
    else if f == "0.25" then "4.0"
    else if f == "0.5" || f == "0.50" then "2.0"
    else "4.0"
  let (code, _, _) ← runTool "ffmpeg" #[
    "-y", "-hide_banner", "-loglevel", "error",
    "-i", safeFfmpegPath inputVideo,
    "-vf", s!"setpts={ptsMult}*PTS",
    "-an", "-c:v", "libx264", "-pix_fmt", "yuv420p", "-movflags", "+faststart",
    safeFfmpegPath outputSlowMo
  ]
  pure (code == 0 && (← outputSlowMo.pathExists))

/-- Extract a single high-resolution PNG frame at exact timestamp `tMs`. -/
def extractFrameAt (inputVideo outputPng : System.FilePath) (tMs : Nat) : IO Bool := do
  if !(← inputVideo.pathExists) then return false
  if let some parent := outputPng.parent then IO.FS.createDirAll parent
  let (code, _, _) ← runTool "ffmpeg" #[
    "-y", "-hide_banner", "-loglevel", "error",
    "-ss", formatMsAsSec tMs,
    "-i", safeFfmpegPath inputVideo,
    "-frames:v", "1", "-q:v", "2",
    safeFfmpegPath outputPng
  ]
  pure (code == 0 && (← outputPng.pathExists))

/-- Extract a tiled PNG filmstrip / contact sheet across `[startMs?, endMs?]` so vision agents
    can inspect an entire animation transition in a single inline MCP image block. -/
def extractFilmstrip (inputVideo outputPng : System.FilePath)
    (startMs? endMs? : Option Nat := none) (frames : Nat := 6) (cols : Nat := 3) : IO Bool := do
  if !(← inputVideo.pathExists) then return false
  if let some parent := outputPng.parent then IO.FS.createDirAll parent
  let count := max 1 (min frames 16)
  let c := max 1 (min cols count)
  let r := (count + c - 1) / c
  let probedMs := (← probeDurationMs inputVideo).getD 2000
  let sMs := startMs?.getD 0
  let eMs := endMs?.getD probedMs
  let spanMs := max 200 (if eMs > sMs then eMs - sMs else probedMs)
  -- Compute target fps = count / (spanMs / 1000) = (count * 1000) / spanMs
  let fpsTenths := max 1 ((count * 10000) / spanMs)
  let fpsWhole := fpsTenths / 10
  let fpsFrac := fpsTenths % 10
  let fpsExpr := s!"{fpsWhole}.{fpsFrac}"
  let vf := s!"fps={fpsExpr},scale=420:-1:flags=lanczos,tile={c}x{r}:padding=6:margin=6:color=0x18181b"
  let mut args : Array String := #["-y", "-hide_banner", "-loglevel", "error"]
  if let some sm := startMs? then
    args := args ++ #["-ss", formatMsAsSec sm]
  args := args ++ #["-i", safeFfmpegPath inputVideo]
  if endMs?.isSome then
    args := args ++ #["-t", formatMsAsSec spanMs]
  args := args ++ #["-vf", vf, "-frames:v", "1", safeFfmpegPath outputPng]
  let (code, _, _) ← runTool "ffmpeg" args
  if code == 0 && (← outputPng.pathExists) then
    return true
  -- Fallback: single frame if video was too short for multi-frame tiling
  extractFrameAt inputVideo outputPng sMs

/-- Build a synchronized Before/After side-by-side comparison MP4 (`hstack`) aligned on each
    recording's action trigger offset, plus an optional comparison filmstrip PNG. -/
def buildSideBySideDiff (beforeVideo afterVideo outputDiff : System.FilePath)
    (beforeOffsetMs afterOffsetMs : Nat := 0) : IO Bool := do
  if !(← beforeVideo.pathExists) || !(← afterVideo.pathExists) then return false
  if let some parent := outputDiff.parent then IO.FS.createDirAll parent
  let filterGraph :=
    "[0:v]scale=640:-2:flags=lanczos,pad=640:ceil(ih/2)*2[left];" ++
    "[1:v]scale=640:-2:flags=lanczos,pad=640:ceil(ih/2)*2[right];" ++
    "[left][right]hstack=inputs=2:shortest=1[v]"
  let (code, _, _) ← runTool "ffmpeg" #[
    "-y", "-hide_banner", "-loglevel", "error",
    "-ss", formatMsAsSec beforeOffsetMs, "-i", safeFfmpegPath beforeVideo,
    "-ss", formatMsAsSec afterOffsetMs, "-i", safeFfmpegPath afterVideo,
    "-filter_complex", filterGraph,
    "-map", "[v]", "-an",
    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-movflags", "+faststart",
    safeFfmpegPath outputDiff
  ]
  pure (code == 0 && (← outputDiff.pathExists))

/-- Stitch an ordered list of PNG frames (e.g. from Rune desktop or native snapshots) into an MP4 video. -/
def imagesToVideo (framePaths : List System.FilePath) (outputVideo : System.FilePath)
    (fps : Nat := 2) : IO Bool := do
  let existing ← framePaths.filterM (fun p => p.pathExists)
  if existing.isEmpty then return false
  if let some parent := outputVideo.parent then IO.FS.createDirAll parent
  let listPath := outputVideo.withExtension "concat.txt"
  let dur := if fps == 0 then "0.500" else formatMsAsSec (max 100 (1000 / fps))
  let cleanPaths := existing.filterMap fun p =>
    let s := safeFfmpegPath p
    if s.contains '\n' || s.contains '\r' then none else some s
  if cleanPaths.isEmpty then return false
  let lines := cleanPaths.map fun s =>
    let escaped := s.replace "'" "'\\''"
    s!"file '{escaped}'\nduration {dur}"
  let lastClean := (cleanPaths.getLast!).replace "'" "'\\''"
  let content := String.intercalate "\n" (lines ++ [s!"file '{lastClean}'"]) ++ "\n"
  IO.FS.writeFile listPath content
  let (code, _, _) ← runTool "ffmpeg" #[
    "-y", "-hide_banner", "-loglevel", "error",
    "-f", "concat", "-safe", "0", "-i", safeFfmpegPath listPath,
    "-vf", "pad=ceil(iw/2)*2:ceil(ih/2)*2",
    "-fps_mode", "vfr", "-pix_fmt", "yuv420p", "-c:v", "libx264", "-movflags", "+faststart",
    safeFfmpegPath outputVideo
  ]
  try IO.FS.removeFile listPath catch _ => pure ()
  pure (code == 0 && (← outputVideo.pathExists))

/-- Encode timestamped JPEG/PNG screencast frames into an H.264 `yuv420p` `+faststart` MP4 using
    `ffmpeg`'s concat demuxer. Inter-frame durations come from consecutive `tMs` deltas clamped to
    `[33ms, 2000ms]` (a zero delta falls back to the nominal `fallbackFps` frame duration); the
    final frame is held for 250ms, and a lone frame is written twice at 0.5s so ffmpeg always
    emits a valid video of at least 500ms. -/
def screencastFramesToVideo (frames : List (Nat × System.FilePath)) (outputVideo : System.FilePath)
    (fallbackFps : Nat := 15) : IO Bool := do
  let kept := frames.filter fun (_, p) =>
    let s := safeFfmpegPath p
    !s.isEmpty && !(s.contains '\n') && !(s.contains '\r')
  let existing ← kept.filterM fun (_, p) => p.pathExists
  match existing with
  | [] => return false
  | [(_, p)] =>
      -- ffmpeg needs at least two duration entries to emit a non-empty video
      imagesToVideo [p, p] outputVideo 2
  | _ =>
      if let some parent := outputVideo.parent then IO.FS.createDirAll parent
      let listPath := outputVideo.withExtension "concat.txt"
      let nominalMs := min 2000 (max 33 (1000 / max 1 fallbackFps))
      let n := existing.length
      let durs : List Nat :=
        (List.range n).map fun i =>
          if i + 1 == n then 250
          else
            let cur := (existing[i]!).1
            let next := (existing[i + 1]!).1
            let raw := if next > cur then next - cur else 0
            if raw == 0 then nominalMs else min 2000 (max 33 raw)
      let lines := ((existing.map (·.2)).zip durs).filterMap fun (p, d) =>
        let escaped := (safeFfmpegPath p).replace "'" "'\\''"
        s!"file '{escaped}'\nduration {formatMsAsSec d}"
      let lastEscaped := (safeFfmpegPath (existing.getLast!).2).replace "'" "'\\''"
      let content := String.intercalate "\n" (lines ++ [s!"file '{lastEscaped}'"]) ++ "\n"
      IO.FS.writeFile listPath content
      let (code, _, _) ← runTool "ffmpeg" #[
        "-y", "-hide_banner", "-loglevel", "error",
        "-f", "concat", "-safe", "0", "-i", safeFfmpegPath listPath,
        "-vf", "pad=ceil(iw/2)*2:ceil(ih/2)*2",
        "-fps_mode", "vfr", "-pix_fmt", "yuv420p", "-c:v", "libx264", "-movflags", "+faststart",
        safeFfmpegPath outputVideo
      ]
      try IO.FS.removeFile listPath catch _ => pure ()
      pure (code == 0 && (← outputVideo.pathExists))

end Flowshot.Runtime.Media
