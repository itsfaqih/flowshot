import Flowshot.Tree
import Flowshot.Graph

namespace Flowshot.Runtime.Ansi

open Flowshot.Tree
open Flowshot.Graph

structure AnsiCell where
  ch : Char := ' '
  bold : Bool := false
  reverse : Bool := false
  deriving Repr, BEq, Inhabited

structure ParsedAnsiScreen where
  rows : Nat
  cols : Nat
  title : String
  lines : List String
  selectedLines : List (Nat × String)
  deriving Repr, BEq, Inhabited

private def parseNatOr (s : String) (d : Nat) : Nat :=
  let t := s.trimAscii.toString
  if t.isEmpty then d else t.toNat?.getD d

/-- Pure Lean 4 VT100/ANSI escape interpreter that renders raw terminal output
    into a deterministic 2D screen grid while tracking reverse-video / selection highlights
    and OSC window titles. -/
def parseAnsiScreen (raw : String) (rows : Nat := 24) (cols : Nat := 80) : ParsedAnsiScreen :=
  Id.run do
    let rows := max rows 1
    let cols := max cols 1
    let blankRow : Array AnsiCell := Array.replicate cols {}
    let mut grid : Array (Array AnsiCell) := Array.replicate rows blankRow
    let mut r : Nat := 0
    let mut c : Nat := 0
    let mut bold := false
    let mut reverse := false
    let mut oscTitle := ""
    let chars := raw.toList.toArray
    let n := chars.size
    let mut i : Nat := 0

    let scrollUp := fun (g : Array (Array AnsiCell)) =>
      if g.size <= 1 then g
      else (g.extract 1 g.size).push blankRow

    while i < n do
      let ch := chars[i]!
      if ch == '\x1b' && i + 1 < n then
        let nxt := chars[i + 1]!
        if nxt == '[' then
          -- CSI sequence: ESC [ params finalByte
          let mut j := i + 2
          let mut paramChars : Array Char := #[]
          while j < n && !((chars[j]!).toNat >= 0x40 && (chars[j]!).toNat <= 0x7E) do
            paramChars := paramChars.push chars[j]!
            j := j + 1
          if j < n then
            let final := chars[j]!
            let paramStr := String.ofList paramChars.toList
            let cleanParam := if paramStr.startsWith "?" then (paramStr.drop 1).toString else paramStr
            let parts := cleanParam.splitOn ";"
            if final == 'H' || final == 'f' then
              let nr := parseNatOr (parts.getD 0 "") 1
              let nc := parseNatOr (parts.getD 1 "") 1
              r := min (rows - 1) (if nr > 0 then nr - 1 else 0)
              c := min (cols - 1) (if nc > 0 then nc - 1 else 0)
            else if final == 'A' then
              let k := parseNatOr cleanParam 1
              r := if r >= k then r - k else 0
            else if final == 'B' then
              let k := parseNatOr cleanParam 1
              r := min (rows - 1) (r + k)
            else if final == 'C' then
              let k := parseNatOr cleanParam 1
              c := min (cols - 1) (c + k)
            else if final == 'D' then
              let k := parseNatOr cleanParam 1
              c := if c >= k then c - k else 0
            else if final == 'G' then
              let nc := parseNatOr cleanParam 1
              c := min (cols - 1) (if nc > 0 then nc - 1 else 0)
            else if final == 'J' then
              let mode := parseNatOr cleanParam 0
              if mode == 2 || mode == 3 then
                grid := Array.replicate rows blankRow
              else if mode == 0 then
                let curRow := grid[r]!
                let mut nr := curRow
                for x in [c:cols] do nr := nr.set! x {}
                grid := grid.set! r nr
                for y in [r + 1 : rows] do grid := grid.set! y blankRow
            else if final == 'K' then
              let mode := parseNatOr cleanParam 0
              let mut nr := grid[r]!
              if mode == 2 then nr := blankRow
              else if mode == 1 then
                for x in [0 : min (c + 1) cols] do nr := nr.set! x {}
              else
                for x in [c:cols] do nr := nr.set! x {}
              grid := grid.set! r nr
            else if final == 'm' then
              for p in parts do
                let code := parseNatOr p 0
                if code == 0 then bold := false; reverse := false
                else if code == 1 then bold := true
                else if code == 7 then reverse := true
                else if code == 22 then bold := false
                else if code == 27 then reverse := false
            i := j + 1
          else i := n
        else if nxt == ']' then
          -- OSC sequence (e.g. window title ESC ] 0 ; title BEL)
          let mut j := i + 2
          let mut buf : Array Char := #[]
          while j < n && chars[j]! != '\x07' do
            if chars[j]! == '\x1b' && j + 1 < n && chars[j + 1]! == '\\' then break
            buf := buf.push chars[j]!
            j := j + 1
          let osc := String.ofList buf.toList
          if osc.startsWith "0;" || osc.startsWith "2;" then
            oscTitle := (osc.drop 2).toString.trimAscii.toString
          i := if j < n && chars[j]! == '\x1b' then j + 2 else j + 1
        else
          i := i + 2
      else if ch == '\r' then
        c := 0; i := i + 1
      else if ch == '\n' then
        c := 0
        if r + 1 < rows then r := r + 1
        else grid := scrollUp grid
        i := i + 1
      else if ch == '\t' then
        c := min (cols - 1) (((c / 8) + 1) * 8); i := i + 1
      else if ch == '\x08' then
        if c > 0 then c := c - 1
        i := i + 1
      else if ch.toNat >= 32 then
        if r < rows && c < cols then
          let row := (grid[r]!).set! c { ch, bold, reverse }
          grid := grid.set! r row
          if c + 1 < cols then c := c + 1
        i := i + 1
      else
        i := i + 1

    let mut lines : Array String := #[]
    let mut selectedLines : Array (Nat × String) := #[]
    for idx in [0:rows] do
      let row := grid[idx]!
      let rawStr := String.ofList (row.toList.map (·.ch))
      let trimmed := rawStr.trimAsciiEnd.toString
      lines := lines.push trimmed
      let hasRev := row.any (fun cell => cell.reverse && cell.ch != ' ')
      let t := trimmed.trimAscii.toString
      let hasCursor :=
        t.startsWith "> " || t.startsWith "▸ " || t.startsWith "▶ " ||
        t.startsWith "→ " || t.startsWith "● " || t.startsWith "[x] " || t.startsWith "[*] "
      if (hasRev || hasCursor) && !t.isEmpty then
        selectedLines := selectedLines.push (idx, t)

    let nonEmpty := lines.toList.filter (fun l => !l.trimAscii.toString.isEmpty)
    let derivedTitle :=
      if !oscTitle.isEmpty then oscTitle
      else (nonEmpty.headD "TUI").trimAscii.toString |>.take 60 |>.toString
    { rows, cols, title := derivedTitle, lines := lines.toList, selectedLines := selectedLines.toList }

theorem parseAnsiScreen_deterministic (raw : String) (rows cols : Nat) :
    parseAnsiScreen raw rows cols = parseAnsiScreen raw rows cols := rfl

private def normalizeKeyHint (rawKey : String) : Option (String × String) :=
  let k := rawKey.trimAscii.toString
  let kl := k.toLower
  if kl == "enter" || kl == "return" || kl == "ret" || kl == "cr" then some ("Enter", "\r")
  else if kl == "tab" then some ("Tab", "\t")
  else if kl == "esc" || kl == "escape" then some ("Escape", "\x1b")
  else if kl == "up" || kl == "↑" then some ("ArrowUp", "\x1b[A")
  else if kl == "down" || kl == "↓" then some ("ArrowDown", "\x1b[B")
  else if kl == "right" || kl == "→" then some ("ArrowRight", "\x1b[C")
  else if kl == "left" || kl == "←" then some ("ArrowLeft", "\x1b[D")
  else if kl == "space" || kl == "spc" then some ("Space", " ")
  else if k.length == 1 then
    let c := k.toList.head!
    if c.isAlphanum || c == '?' || c == '/' || c == '+' || c == '-' then
      some (k, k)
    else none
  else none

private def isTuiDisclosureKey (keyName : String) : Bool :=
  let kl := keyName.toLower
  kl == "tab" || kl == "enter" || kl == "space" || kl == "escape" ||
  kl == "arrowright" || kl == "arrowleft" || kl == "?" || kl == "/" ||
  (kl.length == 1 && kl != "j" && kl != "k" && kl != "q")

/-- Extract keybinding hints from TUI lines supporting `[k] Label`, `<k> Label`,
    and status-bar `k: Label` conventions (e.g. `[s] Settings`, `<Tab> Switch`, `?: help`). -/
def extractKeyHintActions (lines : List String) : List Action :=
  Id.run do
    let mut actions : Array Action := #[]
    let mut seen : List String := []
    let pushHint := fun (keyName payload lbl : String) (acts : Array Action) (sn : List String) =>
      let tgt := "key:" ++ payload
      if sn.contains tgt || keyName.toLower == "q" then (acts, sn)
      else
        let actionName := if lbl.isEmpty then keyName else s!"{lbl} [{keyName}]"
        let actKind := if isTuiDisclosureKey keyName then "disclose" else "key"
        (acts.push { kind := actKind, role := "keybinding", name := actionName, target := tgt }, tgt :: sn)

    for line in lines do
      let chars := line.toList.toArray
      let n := chars.size
      let mut i : Nat := 0
      -- 1. Bracketed `[k] Label` and angle-bracketed `<k> Label`
      while i < n do
        if chars[i]! == '[' || chars[i]! == '<' then
          let closeCh := if chars[i]! == '[' then ']' else '>'
          let mut j := i + 1
          while j < n && chars[j]! != closeCh && j - i <= 12 do j := j + 1
          if j < n && chars[j]! == closeCh then
            let keyText := String.ofList ((chars.extract (i + 1) j).toList)
            if let some (keyName, payload) := normalizeKeyHint keyText then
              let mut k := j + 1
              while k < n && chars[k]! == ' ' do k := k + 1
              let mut lblChars : Array Char := #[]
              while k < n && chars[k]! != '[' && chars[k]! != '<' && chars[k]! != '|' && chars[k]! != '│' && chars[k]! != '•' do
                if chars[k]! == ' ' && k + 1 < n && chars[k + 1]! == ' ' then break
                lblChars := lblChars.push chars[k]!
                k := k + 1
              let lbl := (String.ofList lblChars.toList).trimAscii.toString
              let (a', s') := pushHint keyName payload lbl actions seen
              actions := a'; seen := s'
            i := j + 1
          else i := i + 1
        else i := i + 1

      -- 2. Status-bar `k: Label` pairs separated by `│`, `|`, `•`, or two+ spaces
      let parts := (line.replace "│" "|").replace "•" "|" |>.splitOn "|"
      for seg in parts do
        let st := seg.trimAscii.toString
        if let [kPart, lblPart] := st.splitOn ":" then
          let kt := kPart.trimAscii.toString
          let lt := lblPart.trimAscii.toString
          if !lt.isEmpty && lt.length <= 28 then
            if let some (keyName, payload) := normalizeKeyHint kt then
              let (a', s') := pushHint keyName payload lt actions seen
              actions := a'; seen := s'
    actions.toList

/-- Project a parsed ANSI terminal screen into a canonical `List A11yNode` (compatible with
    Lean 4 `structureOf`) + extracted safe interactive TUI `Action`s.
    Retains header/mode/tab bar labels (`idx <= 3`), selected items, box titles,
    and expand/collapse/checkbox states so distinct TUI views never collapse. -/
def ansiScreenToTreeAndActions (screen : ParsedAnsiScreen) : List A11yNode × List Action :=
  let nonEmpty := screen.lines.zipIdx.filter (fun (ln, _) => !ln.trimAscii.toString.isEmpty)
  let selIndices := screen.selectedLines.map (·.1)
  let hasExpandable := nonEmpty.any fun (ln, _) =>
    let t := ln.trimAscii.toString
    t.startsWith "▸ " || t.startsWith "▶ " || t.startsWith "▾ " || t.startsWith "▼ " ||
    (t.splitOn "[+]").length > 1 || (t.splitOn "[-]").length > 1
  let hasCheckbox := nonEmpty.any fun (ln, _) =>
    let t := ln.trimAscii.toString
    (t.splitOn "[ ]").length > 1 || (t.splitOn "[x]").length > 1 || (t.splitOn "[*]").length > 1

  let nodes := nonEmpty.map fun (ln, idx) =>
    let t := ln.trimAscii.toString
    let isSel := selIndices.contains idx
    let isBox := t.startsWith "┌" || t.startsWith "╭" || t.startsWith "╔" || t.startsWith "+-"
    let isDivider := t.startsWith "─" || t.startsWith "═" || t.startsWith "──" || t.startsWith "├"
    let isExpanded := t.startsWith "▾ " || t.startsWith "▼ " || (t.splitOn "[-]").length > 1
    let isChecked := (t.splitOn "[x]").length > 1 || (t.splitOn "[*]").length > 1
    let isOption :=
      t.startsWith "> " || t.startsWith "▸ " || t.startsWith "▶ " ||
      t.startsWith "▾ " || t.startsWith "▼ " ||
      t.startsWith "• " || t.startsWith "- " || t.startsWith "[ ]" || t.startsWith "[x]" ||
      t.startsWith "[*]" || t.startsWith "[+]" || t.startsWith "[-]" || t.startsWith "  "
    let role :=
      if idx == 0 then "banner"
      else if idx <= 3 && !isDivider then "heading"
      else if isBox then "region"
      else if isDivider then "separator"
      else if isOption || isSel then "option"
      else "listitem"
    let states :=
      (if isSel then ["selected"] else []) ++
      (if isExpanded then ["expanded"] else []) ++
      (if isChecked then ["checked"] else [])
    -- Retain structural labels on top mode/tab bars (`idx <= 3`), selected items, box headers,
    -- and expanded/checked toggles so distinct views/modes/accordions never collapse.
    let labelNode :=
      if idx <= 3 || isSel || isBox || isExpanded || isChecked then
        if isDivider then []
        else [A11yNode.node ("label:" ++ (t.take 48).toString) none [] []]
      else []
    A11yNode.node role none states labelNode

  let hintActions := extractKeyHintActions screen.lines
  let hasList := !screen.selectedLines.isEmpty || nonEmpty.any (fun (ln, _) =>
    let t := ln.trimAscii.toString
    t.startsWith "> " || t.startsWith "▸ " || t.startsWith "[ ]")
  let baseNav : List Action :=
    if hasList then
      [ { kind := "disclose", role := "navigation", name := "Tab", target := "key:\t" }
      , { kind := "disclose", role := "navigation", name := "Enter", target := "key:\r" }
      , { kind := "disclose", role := "navigation", name := "Escape", target := "key:\x1b" }
      , { kind := "key", role := "navigation", name := "ArrowDown", target := "key:\x1b[B" } ]
    else
      [ { kind := "disclose", role := "navigation", name := "Tab", target := "key:\t" }
      , { kind := "disclose", role := "navigation", name := "Enter", target := "key:\r" } ]
  let navDefaults :=
    baseNav ++
    (if hasCheckbox then [{ kind := "disclose", role := "navigation", name := "Space", target := "key: " }] else []) ++
    (if hasExpandable then
      [ { kind := "disclose", role := "navigation", name := "ArrowRight", target := "key:\x1b[C" }
      , { kind := "disclose", role := "navigation", name := "ArrowLeft", target := "key:\x1b[D" } ]
     else [])
  let existingTargets := hintActions.map (·.target)
  let merged := hintActions ++ navDefaults.filter (fun a => !existingTargets.contains a.target)
  ([A11yNode.node "terminal" none [] nodes], merged)

end Flowshot.Runtime.Ansi
