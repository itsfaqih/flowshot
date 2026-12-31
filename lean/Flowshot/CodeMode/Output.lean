import Lean.Data.Json

namespace Flowshot.CodeMode

open Lean (Json)

/-- Maximum characters returned from a Code Mode execution (~6,000 estimated tokens). -/
def maxOutputChars : Nat := 24000

/-- Marker appended when Code Mode output is truncated. -/
def truncationMarker : String := "\n--- TRUNCATED ---"

/-- Pure UTF-8 scalar-safe truncation: returns `s` unchanged when within `maxChars`, otherwise
    keeps the first `maxChars` Unicode scalar values and appends `truncationMarker`. -/
def truncateOutput (s : String) (maxChars : Nat := maxOutputChars) : String :=
  if s.length ≤ maxChars then s
  else String.ofList (s.toList.take maxChars) ++ truncationMarker

/-- Format a Code Mode execution result: optional console lines plus the return value (raw string
    when the return value is a string, JSON otherwise; no console prefix and JSON output stays
    directly parseable), then apply `truncateOutput`. -/
def formatExecText (consoleLines : Array String) (returnValue : Lean.Json)
    (returnIsString : Bool) (returnRawString : String) (returnIsUndefined : Bool) : String :=
  let consoleText := String.intercalate "\n" consoleLines.toList
  let returnText : String :=
    if returnIsUndefined then ""
    else if returnIsString then returnRawString
    else returnValue.compress
  let combined : String :=
    if consoleLines.isEmpty then returnText
    else if returnText.isEmpty then consoleText
    else consoleText ++ "\n" ++ returnText
  truncateOutput combined

end Flowshot.CodeMode
