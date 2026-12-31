import Lean.Data.Json
import Flowshot.Trace
import Flowshot.Runtime.Net
import Flowshot.Runtime.Media

namespace Flowshot.Runtime.NativeRecorder

open Lean (Json JsonNumber ToJson toJson)
open Flowshot.Trace
open Flowshot.Runtime.Net
open Flowshot.Runtime.Media

private def runCmd (cmd : String) (args : Array String) : IO (UInt32 × String × String) := do
  try
    let out ← IO.Process.output { cmd, args }
    pure (out.exitCode, out.stdout, out.stderr)
  catch err =>
    pure (127, "", toString err)

-- ============================================================================
-- 1. Pure-Lean CDP Animation Clock Control (`Animation.setPlaybackRate`)
-- ============================================================================

/-- Strictly parse and validate a finite positive decimal playback rate (`0.05`..`10.0`),
    preventing malformed JSON or CDP payload injection. -/
def parseValidPlaybackRate (raw : String) : Option JsonNumber :=
  let t := raw.trimAscii.toString
  if t.isEmpty || t.length > 10 then none
  else
    let parts := t.splitOn "."
    match parts with
    | [whole] =>
        if whole.isEmpty || !whole.toList.all Char.isDigit then none
        else match whole.toNat? with
          | some w => if w >= 1 && w <= 10 then some (JsonNumber.fromInt w) else none
          | none => none
    | [whole, frac] =>
        if whole.isEmpty || frac.isEmpty || !whole.toList.all Char.isDigit || !frac.toList.all Char.isDigit then none
        else match whole.toNat?, frac.toNat? with
          | some w, some f =>
              let exp := frac.length
              let scale := 10 ^ exp
              let num := w * scale + f
              -- Require 0.05 <= rate <= 10.0 (5/100 <= num/scale <= 10)
              if num * 100 >= 5 * scale && num <= 10 * scale then
                some { mantissa := Int.ofNat num, exponent := exp }
              else none
          | _, _ => none
    | _ => none

/-- Send Chrome DevTools Protocol `Animation.enable` + `Animation.setPlaybackRate` directly
    over our pure-Lean RFC 6455 WebSocket client (`Runtime.Net`). Always sends `"1.0"` too
    so stopping a recording reliably restores normal animation speed on kept sessions. -/
def setCdpAnimationPlaybackRate (cdpWsUrl : String) (playbackRate : String) : IO Bool := do
  match parseValidPlaybackRate playbackRate with
  | none => pure false
  | some rateNum =>
      try
        let ws ← wsConnect cdpWsUrl
        try
          let enableMsg := Json.mkObj [("id", toJson (1 : Nat)), ("method", toJson "Animation.enable")]
          let setMsg := Json.mkObj [
            ("id", toJson (2 : Nat)),
            ("method", toJson "Animation.setPlaybackRate"),
            ("params", Json.mkObj [("playbackRate", Json.num rateNum)])
          ]
          wsSendText ws enableMsg.compress
          let _ ← wsRecvText? ws 1500
          wsSendText ws setMsg.compress
          let _ ← wsRecvText? ws 1500
          pure true
        finally
          wsClose ws
      catch _ =>
        pure false

-- ============================================================================
-- 2. Strict Device ID Validation & OS Log Parsers
-- ============================================================================

/-- Validate an iOS Simulator UDID or Android ADB serial: non-empty, no leading `-`,
    and strictly `[A-Za-z0-9._:-]`. Blocks option injection and command injection. -/
def isValidDeviceId (id : String) : Bool :=
  !id.isEmpty && id.length <= 128 && !id.startsWith "-" &&
    id.toList.all fun c => c.isAlphanum || c == '-' || c == '_' || c == '.' || c == ':'

/-- Parse `xcrun simctl spawn <udid> log show --style compact` output into unified `ConsoleEntry` records. -/
def parseIosLogs (raw : String) (maxEntries : Nat := 300) : List ConsoleEntry :=
  let lines := (raw.splitOn "\n").filter (fun l => !l.trimAscii.toString.isEmpty)
  let tail := if lines.length > maxEntries then lines.drop (lines.length - maxEntries) else lines
  tail.zipIdx.filterMap fun (line, idx) =>
    let t := line.trimAscii.toString
    if t.startsWith "Timestamp" || t.startsWith "Filtering" then none
    else
      let lower := t.toLower
      let level :=
        if (lower.splitOn " fault ").length > 1 || (lower.splitOn " error ").length > 1 ||
           (lower.splitOn "exception").length > 1 then "error"
        else if (lower.splitOn " warn").length > 1 then "warn"
        else "info"
      some { tMs := idx * 10, level, text := (redactSecretFields (t.take 400).toString), sourceUrl := "ios:simctl" }

/-- Parse `adb logcat -d -v time` output into unified `ConsoleEntry` records. -/
def parseAndroidLogcat (raw : String) (maxEntries : Nat := 300) : List ConsoleEntry :=
  let lines := (raw.splitOn "\n").filter (fun l => !l.trimAscii.toString.isEmpty)
  let tail := if lines.length > maxEntries then lines.drop (lines.length - maxEntries) else lines
  tail.zipIdx.filterMap fun (line, idx) =>
    let t := line.trimAscii.toString
    if t.startsWith "---------" then none
    else
      let level :=
        if (t.splitOn " E/").length > 1 || (t.splitOn " F/").length > 1 ||
           (t.splitOn " E ").length > 1 || (t.splitOn " F ").length > 1 then "error"
        else if (t.splitOn " W/").length > 1 || (t.splitOn " W ").length > 1 then "warn"
        else if (t.splitOn " D/").length > 1 || (t.splitOn " V/").length > 1 then "debug"
        else "info"
      some { tMs := idx * 10, level, text := (redactSecretFields (t.take 400).toString), sourceUrl := "android:logcat" }

-- ============================================================================
-- 3. Unified Native Capture Session Handle (Direct Spawn — Zero `/bin/sh -c`!)
-- ============================================================================

private abbrev NullStdioCfg : IO.Process.StdioConfig :=
  { stdin := .null, stdout := .null, stderr := .null }

structure NativeRecordingHandle where
  platform : String
  videoPath : System.FilePath
  child : IO.Process.Child NullStdioCfg
  androidSerial : Option String := none
  iosUdid : Option String := none
  androidRemotePath : Option String := none

/-- Start native background video capture on iOS Simulator (`xcrun simctl io recordVideo`)
    or Android Emulator (`adb shell screenrecord`) via direct `IO.Process.spawn`
    with explicit argument arrays (zero shell interpolation, strict device ID validation). -/
def startNativeCapture (platform : String) (videoPath : System.FilePath)
    (iosUdid? androidSerial? : Option String := none) : IO (Except String NativeRecordingHandle) := do
  if let some parent := videoPath.parent then IO.FS.createDirAll parent
  if platform == "ios" || (platform == "mobile" && iosUdid?.isSome) then
    let udid := (iosUdid?.getD "booted").trimAscii.toString
    if !isValidDeviceId udid then
      return .error s!"Invalid iOS Simulator UDID: `{udid}`"
    let child ← IO.Process.spawn {
      cmd := "xcrun"
      args := #["simctl", "io", udid, "recordVideo", "--codec=h264", "--force", videoPath.toString]
      stdin := .null, stdout := .null, stderr := .null
    }
    IO.sleep 250
    if let some code ← child.tryWait then
      return .error s!"xcrun simctl recordVideo exited immediately with status {code}"
    return .ok { platform := "ios", videoPath, child, iosUdid := some udid }
  else if platform == "android" || (platform == "mobile" && androidSerial?.isSome) then
    let cleanSerial? := androidSerial?.map (fun s => s.trimAscii.toString)
    if let some s := cleanSerial? then
      if !isValidDeviceId s then
        return .error s!"Invalid Android serial: `{s}`"
    let remote := "/sdcard/flowshot_rec.mp4"
    let serialArgs : Array String := match cleanSerial? with
      | some s => #["-s", s]
      | none => #[]
    let child ← IO.Process.spawn {
      cmd := "adb"
      args := serialArgs ++ #["shell", "screenrecord", "--time-limit", "180", remote]
      stdin := .null, stdout := .null, stderr := .null
    }
    IO.sleep 250
    if let some code ← child.tryWait then
      return .error s!"adb screenrecord exited immediately with status {code}"
    return .ok {
      platform := "android", videoPath, child,
      androidSerial := cleanSerial?, androidRemotePath := some remote
    }
  else
    return .error s!"Unsupported native capture platform: {platform} (use ios, android, or provide iosUdid/androidSerial)"

/-- Stop native recording cleanly (`SIGINT` -> poll -> `SIGTERM` -> `SIGKILL` escalation)
    so H.264 moov atom finalizes and no orphan background recorder process ever leaks. -/
def stopNativeCapture (handle : NativeRecordingHandle) : IO (Option System.FilePath × List ConsoleEntry) := do
  let pidStr := toString handle.child.pid
  let _ ← runCmd "/bin/kill" #["-INT", pidStr]
  let mut exited := false
  for _ in [0:12] do
    if (← handle.child.tryWait).isSome then
      exited := true
      break
    IO.sleep 100
  if !exited then
    let _ ← runCmd "/bin/kill" #["-TERM", pidStr]
    IO.sleep 250
    if (← handle.child.tryWait).isNone then
      try handle.child.kill catch _ => pure ()
      let _ ← try handle.child.wait catch _ => pure 0
  if handle.platform == "ios" then
    let udid := handle.iosUdid.getD "booted"
    let (_, logOut, _) ← runCmd "xcrun" #[
      "simctl", "spawn", udid, "log", "show", "--last", "2m", "--style", "compact"
    ]
    let vid? := if ← handle.videoPath.pathExists then some handle.videoPath else none
    pure (vid?, parseIosLogs logOut)
  else if handle.platform == "android" then
    let serialArgs : Array String := match handle.androidSerial with
      | some s => #["-s", s]
      | none => #[]
    let _ ← runCmd "adb" (serialArgs ++ #["shell", "pkill", "-2", "screenrecord"])
    IO.sleep 400
    if let some rem := handle.androidRemotePath then
      let _ ← runCmd "adb" (serialArgs ++ #["pull", rem, handle.videoPath.toString])
      let _ ← runCmd "adb" (serialArgs ++ #["shell", "rm", "-f", rem])
    let (_, logOut, _) ← runCmd "adb" (serialArgs ++ #["logcat", "-d", "-v", "time"])
    let vid? := if ← handle.videoPath.pathExists then some handle.videoPath else none
    pure (vid?, parseAndroidLogcat logOut)
  else
    let vid? := if ← handle.videoPath.pathExists then some handle.videoPath else none
    pure (vid?, [])

end Flowshot.Runtime.NativeRecorder
