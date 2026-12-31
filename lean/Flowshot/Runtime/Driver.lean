import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.UrlPattern
import Flowshot.Inventory
import Flowshot.Protocol

namespace Flowshot.Runtime.Driver

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.UrlPattern
open Flowshot.Inventory
open Flowshot.Protocol (parseA11yTree)

structure DriverSnapshot where
  location : String
  url : String
  title : String
  tree : List A11yNode
  actions : List Action
  errors : List String := []
  httpStatus : Nat := 200
  deriving Repr, BEq, Inhabited

structure AppDriver where
  platform : String
  startTarget : String
  viewportWidth : Nat := 1280
  viewportHeight : Nat := 800
  reset : IO Unit
  snapshot : IO DriverSnapshot
  perform : Action → IO Unit
  screenshot : System.FilePath → IO Unit
  close : IO Unit
  runPath : Option (List Action → Action → IO DriverSnapshot) := none

private def runCmd (cmd : String) (args : Array String) (stdinData : Option String := none) :
    IO (UInt32 × String × String) := do
  match stdinData with
  | none =>
      let out ← IO.Process.output { cmd, args }
      pure (out.exitCode, out.stdout, out.stderr)
  | some input =>
      let child ← IO.Process.spawn {
        cmd, args
        stdin := .piped
        stdout := .piped
        stderr := .piped
      }
      child.stdin.putStr input
      child.stdin.flush
      let (_, child) ← child.takeStdin
      let stdout ← child.stdout.readToEnd
      let stderr ← child.stderr.readToEnd
      let code ← child.wait
      pure (code, stdout, stderr)

private def disambiguateTarget (base : String) (counts : Std.HashMap String Nat) :
    String × Std.HashMap String Nat :=
  let seen := counts.getD base 0
  let out := if seen == 0 then base else base ++ "#" ++ toString seen
  (out, counts.insert base (seen + 1))

-- ============================================================================
-- 1. Web & Electron Driver via native `agent-browser` CLI / CDP (Zero Node!)
-- ============================================================================

/-- Self-contained JS snippet evaluated inside the page via `agent-browser eval` to capture
    the current URL, title, semantic ARIA accessibility tree, and visible unoccluded interactive controls. -/
private def domCollectJs : String :=
  "(function(){" ++
  "const isVis=(el)=>{if(!(el instanceof HTMLElement))return false;" ++
  "if(el.closest('[inert],[aria-hidden=\"true\"],dialog:not([open])'))return false;" ++
  "let a=el;while(a){const s=getComputedStyle(a);if(s.display==='none'||s.visibility==='hidden'||s.opacity==='0')return false;a=a.parentElement;}" ++
  "if(getComputedStyle(el).pointerEvents==='none')return false;" ++
  "const r=el.getBoundingClientRect();return r.width>1&&r.height>1;};" ++
  "const unocc=(el)=>{const r=el.getBoundingClientRect();" ++
  "const l=Math.max(0,r.left),t=Math.max(0,r.top),ri=Math.min(innerWidth,r.right),b=Math.min(innerHeight,r.bottom);" ++
  "if(ri-l<=1||b-t<=1)return true;" ++
  "const h=document.elementFromPoint((l+ri)/2,(t+b)/2);" ++
  "return !h||el.contains(h)||h.contains(el);};" ++
  "const modals=[...document.querySelectorAll('dialog[open],[role=\"dialog\"][aria-modal=\"true\"],[role=\"alertdialog\"][aria-modal=\"true\"]')].filter(isVis);" ++
  "const activeModal=modals.length?modals[modals.length-1]:null;" ++
  "const roleOf=(el)=>{const r=el.getAttribute('role');if(r)return r;" ++
  "const tag=el.tagName.toLowerCase();" ++
  "if(tag==='a'&&el.hasAttribute('href'))return 'link';" ++
  "if(tag==='button'||tag==='summary')return 'button';" ++
  "if(tag==='main')return 'main';if(tag==='article')return 'article';if(tag==='nav')return 'navigation';" ++
  "if(tag==='header')return 'banner';if(tag==='footer')return 'contentinfo';" ++
  "if(tag==='aside')return 'complementary';if(tag==='dialog')return 'dialog';" ++
  "if(tag==='ul'||tag==='ol')return 'list';if(tag==='li')return 'listitem';" ++
  "if(tag==='table')return 'table';if(tag==='tr')return 'row';if(tag==='td')return 'cell';if(tag==='th')return 'columnheader';" ++
  "if(tag==='form')return 'form';if(tag==='fieldset')return 'group';if(tag==='svg')return 'graphics-document';if(tag==='canvas')return 'canvas';" ++
  "if(tag==='select')return 'combobox';if(tag==='textarea')return 'textbox';" ++
  "if(tag==='input'){const t=(el.type||'text').toLowerCase();if(t==='checkbox')return 'checkbox';if(t==='radio')return 'radio';if(t==='password')return 'passwordbox';if(t==='submit'||t==='button')return 'button';return 'textbox';}" ++
  "if(/^h[1-6]$/.test(tag))return 'heading';return 'generic';};" ++
  "const buildTree=(el,depth)=>{if(!el||depth>14)return null;" ++
  "if(el instanceof HTMLElement&&!isVis(el))return null;" ++
  "const role=roleOf(el);const kids=[];" ++
  "if(role!=='graphics-document'){for(const c of el.children){const k=buildTree(c,depth+1);if(k)kids.push(k);}}" ++
  "if(role==='generic'&&kids.length===1)return kids[0];" ++
  "if(role==='generic'&&kids.length===0)return null;" ++
  "const out={role};" ++
  "if(role==='heading'){const lv=parseInt(el.tagName.slice(1),10);if(!isNaN(lv))out.level=lv;}" ++
  "if(el.getAttribute('aria-pressed')==='true')out.pressed=true;" ++
  "if(el.getAttribute('aria-selected')==='true')out.selected=true;" ++
  "if(el.getAttribute('aria-expanded')==='true')out.expanded=true;" ++
  "if(el.getAttribute('aria-checked')==='true'||(el instanceof HTMLInputElement&&el.checked))out.checked=true;" ++
  "if(el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true')out.disabled=true;" ++
  "if(role==='status'||role==='alert'||role==='log'){const tx=(el.innerText||'').trim().slice(0,80);if(tx)out.text=tx;}" ++
  "if(role==='group'||role==='radiogroup'||role==='dialog'||role==='region'){const al=(el.getAttribute('aria-label')||'').trim().slice(0,40);if(al)out.text=al;}" ++
  "if(kids.length)out.children=kids;return out;};" ++
  "const nameOf=(el)=>{const lb=el.getAttribute('aria-labelledby');" ++
  "if(lb){const t=lb.split(/\\s+/).map(id=>{const n=document.getElementById(id);return n?((n instanceof HTMLElement?n.innerText:n.textContent)||''):'';}).join(' ').trim().replace(/\\s+/g,' ');if(t)return t.slice(0,80);}" ++
  "const al=el.getAttribute('aria-label');if(al&&al.trim())return al.trim().replace(/\\s+/g,' ').slice(0,80);" ++
  "if(el.tagName.toLowerCase()==='a'){const h=el.querySelector('h1,h2,h3,h4,h5,h6');if(h){const ht=((h instanceof HTMLElement?h.innerText:h.textContent)||'').trim().replace(/\\s+/g,' ');if(ht)return ht.slice(0,80);}}" ++
  "return ((el instanceof HTMLElement?el.innerText:el.textContent)||'').trim().replace(/\\s+/g,' ').slice(0,80);};" ++
  "const sel='a[href],button,[role=\"button\"],[role=\"tab\"],[role=\"link\"],[role=\"menuitem\"],[role=\"option\"],[role=\"switch\"],[role=\"checkbox\"],[role=\"radio\"],[aria-haspopup]:not([aria-haspopup=\"false\"]),[aria-expanded],button[popovertarget],details>summary,input[type=\"radio\"],input[type=\"checkbox\"],select';" ++
  "const els=[...document.querySelectorAll(sel)];const ctrls=[];" ++
  "els.forEach((el,idx)=>{if(!isVis(el))return;if(activeModal&&!activeModal.contains(el))return;if(!unocc(el))return;" ++
  "const dis=el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true'||!!el.disabled;if(dis)return;" ++
  "const tag=el.tagName.toLowerCase();const role=roleOf(el);const href=el.getAttribute('href')||'';" ++
  "if(el instanceof HTMLInputElement&&el.type==='radio'&&el.checked)return;" ++
  "if(role==='radio'&&el.getAttribute('aria-checked')==='true')return;" ++
  "if(role==='tab'&&el.getAttribute('aria-selected')==='true')return;" ++
  "if(el.getAttribute('aria-pressed')==='true'){const grp=el.closest('[role=\"group\"]');if(grp&&grp.querySelector('[aria-pressed=\"false\"]'))return;}" ++
  "const name=nameOf(el);" ++
  "if(tag==='a'&&href){ctrls.push({idx,kind:'navigate',role:'link',name,href});}" ++
  "else if(name){ctrls.push({idx,kind:'click',role,name,href:''});}});" ++
  "const nav=performance.getEntriesByType('navigation')[0];" ++
  "const status=(nav&&typeof nav.responseStatus==='number'&&nav.responseStatus>0)?nav.responseStatus:200;" ++
  "const root=document.body?buildTree(document.body,0):null;" ++
  "const isDark=document.documentElement.classList.contains('dark')||document.documentElement.dataset.theme==='dark';" ++
  "if(root&&isDark){root.text=(root.text?root.text+' ':'')+'theme:dark';}" ++
  "return JSON.stringify({url:location.href,title:document.title||'',status,tree:root?[root]:[],controls:ctrls});" ++
  "})()"

private def clickControlJs (targetIdx : Nat) : String :=
  "(function(){" ++
  "const sel='a[href],button,[role=\"button\"],[role=\"tab\"],[role=\"link\"],[role=\"menuitem\"],[role=\"option\"],[role=\"switch\"],[role=\"checkbox\"],[role=\"radio\"],[aria-haspopup]:not([aria-haspopup=\"false\"]),[aria-expanded],button[popovertarget],details>summary,input[type=\"radio\"],input[type=\"checkbox\"],select';" ++
  "const els=[...document.querySelectorAll(sel)];" ++
  s!"const el=els[{targetIdx}];if(!el)return 'ERR:not_found';el.click();return 'OK';" ++
  "})()"

private def parseEvalJsonOutput (raw : String) : Except String Json := do
  let trimmed := raw.trimAscii.toString
  match Json.parse trimmed with
  | .ok (.str inner) => Json.parse inner
  | .ok obj => pure obj
  | .error e => Except.error s!"eval JSON parse failed: {e}"

private def runAgentBrowser (session? cdp? : Option String) (subArgs : Array String) :
    IO (UInt32 × String × String) := do
  let mut args : Array String := #[]
  if let some s := session? then args := args ++ #["--session", s]
  if let some c := cdp? then args := args ++ #["--cdp", c]
  args := args ++ subArgs
  runCmd "agent-browser" args

/-- Create a Zero-Node Web / Electron driver backed by native `agent-browser` (or `--cdp`). -/
def createAgentBrowserDriver (startTarget : String) (platform : String := "web")
    (sessionName? cdpUrl? : Option String := none) (seed? : Option SeedConfig := none)
    (keepSessionOpen : Bool := false) : IO AppDriver := do
  let session := sessionName?.orElse (fun _ => some "flowshot-lean")
  let lastControlsRef ← IO.mkRef (Std.HashMap.emptyWithCapacity : Std.HashMap String Nat)

  let reset : IO Unit := do
    lastControlsRef.set {}
    let (code, _, err) ← runAgentBrowser session cdpUrl? #["open", startTarget]
    if code != 0 then
      throw (IO.userError s!"agent-browser open failed ({code}): {err.trimAscii}")
    let _ ← runAgentBrowser session cdpUrl? #["wait", "150"]
    pure ()

  let snapshot : IO DriverSnapshot := do
    let (code, out, err) ← runAgentBrowser session cdpUrl? #["eval", domCollectJs]
    if code != 0 then
      throw (IO.userError s!"agent-browser eval failed ({code}): {err.trimAscii}")
    let j ← match parseEvalJsonOutput out with
      | .ok v => pure v
      | .error e => throw (IO.userError e)
    let curUrl := (j.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD startTarget
    let title := ((j.getObjVal? "title").bind Json.getStr? |>.toOption |>.getD "").trimAscii.toString
    let httpStatus := (j.getObjVal? "status").bind Json.getNat? |>.toOption |>.getD 200
    let location := locationPatternOf curUrl
    let tree : List A11yNode :=
      match j.getObjVal? "tree" with
      | .ok tj => (parseA11yTree tj).toOption.getD []
      | .error _ => []
    let startOrigin := (parseHref startTarget startTarget).map (·.origin)
    let curCanon := canonicalNavHref curUrl curUrl
    let mut actions : Array Action := #[]
    let mut counts : Std.HashMap String Nat := {}
    let mut targetToDomIdx : Std.HashMap String Nat := {}
    if let .ok (.arr ctrls) := j.getObjVal? "controls" then
      for c in ctrls do
        let kind := (c.getObjVal? "kind").bind Json.getStr? |>.toOption |>.getD "click"
        let role := (c.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "button"
        let name := (c.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
        let href := (c.getObjVal? "href").bind Json.getStr? |>.toOption |>.getD ""
        let idx := (c.getObjVal? "idx").bind Json.getNat? |>.toOption |>.getD 0
        if kind == "navigate" then
          if let some parsed := parseHref href curUrl then
            let sameOrigin := match startOrigin with | some o => parsed.origin == o | none => true
            if sameOrigin then
              if let some navHref := canonicalNavHref href curUrl then
                if some navHref != curCanon then
                  let lbl := if name.isEmpty then parsed.pathname else name
                  actions := actions.push { kind := "navigate", role := "link", name := lbl, target := navHref }
        else if !name.isEmpty then
          let (tgt, c') := disambiguateTarget (role ++ ":" ++ name) counts
          counts := c'
          targetToDomIdx := targetToDomIdx.insert tgt idx
          actions := actions.push { kind := "click", role, name, target := tgt }
    if let some seed := seed? then
      for extra in seed.extraUrls do
        if let some navHref := canonicalNavHref extra curUrl then
          actions := actions.push { kind := "navigate", role := "link", name := extra, target := navHref }
    lastControlsRef.set targetToDomIdx
    let (_, errOut, _) ← runAgentBrowser session cdpUrl? #["errors"]
    let errLines := (errOut.splitOn "\n").filterMap fun ln =>
      let t := ln.trimAscii.toString
      if t.isEmpty || t.startsWith "No " || t.startsWith "✓" then none else some t
    pure {
      location, url := curUrl, title := if title.isEmpty then location else title,
      tree, actions := actions.toList, errors := errLines, httpStatus
    }

  let perform (action : Action) : IO Unit := do
    if action.kind == "navigate" then
      lastControlsRef.set {}
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["open", action.target]
      if code != 0 then throw (IO.userError s!"navigate failed: {err.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "150"]
      pure ()
    else
      let domMap ← lastControlsRef.get
      let targetIdx? := domMap.get? action.target
      let idx ← match targetIdx? with
        | some i => pure i
        | none =>
            -- Refresh DOM snapshot once if replay navigated directly
            let _ ← snapshot
            let refreshed ← lastControlsRef.get
            match refreshed.get? action.target with
            | some i => pure i
            | none => throw (IO.userError s!"Control not found: {action.target}")
      let (code, out, err) ← runAgentBrowser session cdpUrl? #["eval", clickControlJs idx]
      if code != 0 || (out.splitOn "ERR:").length > 1 then
        throw (IO.userError s!"click failed for {action.target}: {err.trimAscii} {out.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "80"]
      pure ()

  let screenshot (filePath : System.FilePath) : IO Unit := do
    let (code, _, err) ← runAgentBrowser session cdpUrl? #["screenshot", filePath.toString]
    if code != 0 then
      throw (IO.userError s!"screenshot failed: {err.trimAscii}")

  let close : IO Unit := do
    if !keepSessionOpen then
      let _ ← runAgentBrowser session cdpUrl? #["close"]
      pure ()

  pure { platform, startTarget, reset, snapshot, perform, screenshot, close }

-- ============================================================================
-- 2. Native Anomaly Rune Desktop Driver (`--rune-bin`) in Pure Lean 4
-- ============================================================================

private def runeInteractiveRoles : List String :=
  ["button", "tab", "link", "checkbox", "radio", "switch", "menuitem", "combobox", "option"]

private def parseRuneTreeJson (raw : String) (sceneName : String) : Except String DriverSnapshot := do
  let j ← Json.parse raw
  let elems ← (j.getObjVal? "elements").bind Json.getArr?
  let mut treeNodes : Array A11yNode := #[]
  let mut actions : Array Action := #[]
  let mut counts : Std.HashMap String Nat := {}
  for el in elems do
    let inert := (el.getObjVal? "inert").bind Json.getBool? |>.toOption |>.getD false
    if inert then continue
    let role := (el.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "generic"
    let key := (el.getObjVal? "key").bind Json.getStr? |>.toOption |>.getD ""
    let label := (el.getObjVal? "label").bind Json.getStr? |>.toOption |>.getD ""
    let text := (el.getObjVal? "text").bind Json.getStr? |>.toOption |>.getD ""
    let disabled := (el.getObjVal? "disabled").bind Json.getBool? |>.toOption |>.getD false
    let mut states : List String := []
    if ((el.getObjVal? "pressed").bind Json.getBool? |>.toOption |>.getD false) then states := states ++ ["pressed"]
    if ((el.getObjVal? "selected").bind Json.getBool? |>.toOption |>.getD false) then states := states ++ ["selected"]
    if ((el.getObjVal? "checked").bind Json.getBool? |>.toOption |>.getD false) then states := states ++ ["checked"]
    if ((el.getObjVal? "expanded").bind Json.getBool? |>.toOption |>.getD false) then states := states ++ ["expanded"]
    if disabled then states := states ++ ["disabled"]
    treeNodes := treeNodes.push (.node role none states [])
    if !disabled && runeInteractiveRoles.contains role && !key.isEmpty then
      let displayName := if !label.isEmpty then label else if !text.isEmpty then text else key
      let (tgt, c') := disambiguateTarget key counts
      counts := c'
      actions := actions.push { kind := "click", role, name := displayName, target := tgt }
  pure {
    location := sceneName, url := "rune://" ++ sceneName, title := sceneName,
    tree := treeNodes.toList, actions := actions.toList
  }

/-- Create a native Anomaly Rune desktop driver (`--rune-bin`) in pure Lean 4. -/
def createRuneDesktopDriver (runeBin sceneName : String) (theme : String := "dark")
    (size : String := "1280x800") : IO AppDriver := do
  let currentPathRef ← IO.mkRef ([] : List Action)

  let buildScript (acts : List Action) : String :=
    let steps := acts.map fun a =>
      Json.mkObj [("op", toJson "click"), ("key", toJson ((a.target.splitOn "#").headD a.target))]
    (Json.arr steps.toArray).compress

  let runRune (acts : List Action) (snapPath? : Option System.FilePath) : IO DriverSnapshot := do
    let mut args : Array String := #["--scene", sceneName, "--theme", theme, "--size", size, "--tree"]
    if !acts.isEmpty then
      args := args ++ #["--script", buildScript acts]
    if let some sp := snapPath? then
      args := args ++ #["--snap", sp.toString]
    let (code, out, err) ← runCmd runeBin args
    if code != 0 then
      throw (IO.userError s!"rune binary exited {code}: {err.trimAscii}")
    match parseRuneTreeJson out sceneName with
    | .ok snap => pure snap
    | .error e => throw (IO.userError e)

  pure {
    platform := "desktop"
    startTarget := sceneName
    reset := currentPathRef.set []
    snapshot := do
      let p ← currentPathRef.get
      runRune p none
    perform := fun act => do
      let p ← currentPathRef.get
      currentPathRef.set (p ++ [act])
    screenshot := fun filePath => do
      let p ← currentPathRef.get
      let _ ← runRune p (some filePath)
      pure ()
    close := pure ()
    runPath := some fun replay act => do
      let next := replay ++ [act]
      currentPathRef.set next
      runRune next none
  }

-- ============================================================================
-- 3. External `--driver-cmd` JSON Stdio Bridge (Mobile / Native Desktop)
-- ============================================================================

/-- Create an external JSON-over-stdio driver (`--driver-cmd <bin> [--driver-arg <arg>]...`). -/
def createExternalCmdDriver (cmd : String) (args : Array String) (platform startTarget : String) :
    IO AppDriver := do
  let child ← IO.Process.spawn {
    cmd, args, stdin := .piped, stdout := .piped, stderr := .inherit
  }

  let sendReq (req : Json) : IO Json := do
    child.stdin.putStrLn req.compress
    child.stdin.flush
    let line ← child.stdout.getLine
    if line.isEmpty then
      throw (IO.userError s!"External driver {cmd} closed stdout unexpectedly")
    match Json.parse line.trimAscii.toString with
    | .ok j =>
        let ok := (j.getObjVal? "ok").bind Json.getBool? |>.toOption |>.getD false
        if !ok then
          let msg := (j.getObjVal? "error").bind Json.getStr? |>.toOption |>.getD "driver error"
          throw (IO.userError msg)
        pure j
    | .error e => throw (IO.userError s!"External driver JSON error: {e}")

  pure {
    platform
    startTarget
    reset := do
      let _ ← sendReq (Json.mkObj [("op", toJson "reset"), ("target", toJson startTarget)])
      pure ()
    snapshot := do
      let j ← sendReq (Json.mkObj [("op", toJson "snapshot")])
      let location := (j.getObjVal? "location").bind Json.getStr? |>.toOption |>.getD startTarget
      let title := (j.getObjVal? "title").bind Json.getStr? |>.toOption |>.getD location
      let tree := match j.getObjVal? "tree" with | .ok tj => (parseA11yTree tj).toOption.getD [] | .error _ => []
      let actions : List Action :=
        match (j.getObjVal? "actions").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap fun a => (fromJson? a).toOption
        | .error _ => []
      pure { location, url := location, title, tree, actions }
    perform := fun act => do
      let _ ← sendReq (Json.mkObj [("op", toJson "perform"), ("action", toJson act)])
      pure ()
    screenshot := fun filePath => do
      let _ ← sendReq (Json.mkObj [("op", toJson "screenshot"), ("path", toJson filePath.toString)])
      pure ()
    close := do
      let _ ←
        try
          let _ ← sendReq (Json.mkObj [("op", toJson "quit")])
          pure ()
        catch _ => pure ()
      let _ ← child.wait
      pure ()
  }

end Flowshot.Runtime.Driver
