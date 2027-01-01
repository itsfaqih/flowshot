import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Trace
import Flowshot.UrlPattern
import Flowshot.Inventory
import Flowshot.Persona
import Flowshot.Protocol
import Flowshot.Runtime.Cdp
import Flowshot.Runtime.NativeRecorder

namespace Flowshot.Runtime.Driver

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Trace
open Flowshot.UrlPattern
open Flowshot.Inventory
open Flowshot.Runtime.Cdp
open Flowshot.Protocol (parseA11yTree)

structure DriverSnapshot where
  location : String
  url : String
  title : String
  tree : List A11yNode
  actions : List Action
  errors : List String := []
  consoleEntries : List ConsoleEntry := []
  networkEntries : List NetworkEntry := []
  motionSamples : List MotionSample := []
  httpStatus : Nat := 200
  /-- Controls left out of `actions` because only `opacity: 0` hides them, as `role:name`. -/
  transparentControls : List String := []
  /-- Visible text, to tell a press that changed only text from one that changed nothing. -/
  text : String := ""
  /-- Hash of the page's markup, for changes that are neither text nor structure, like a drawing. -/
  markup : String := ""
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

def runCmd (cmd : String) (args : Array String) (stdinData : Option String := none) :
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

/-- Current UTC ISO-8601 timestamp (falls back gracefully if `date` is unavailable). -/
def nowIsoUtc : IO String := do
  try
    let (code, out, _) ← runCmd "date" #["-u", "+%Y-%m-%dT%H:%M:%SZ"]
    let s := out.trimAscii.toString
    if code == 0 && !s.isEmpty then pure s else pure "1970-01-01T00:00:00Z"
  catch _ =>
    pure "1970-01-01T00:00:00Z"

private def disambiguateTarget (base : String) (counts : Std.HashMap String Nat) :
    String × Std.HashMap String Nat :=
  let seen := counts.getD base 0
  let out := if seen == 0 then base else base ++ "#" ++ toString seen
  (out, counts.insert base (seen + 1))

-- ============================================================================
-- 1. Web & Electron Driver over the Pure-Lean CDP Client (Zero Node, Zero CLI!)
-- ============================================================================

private def sharedDomHelpersJs : String :=
  "const isVisWith=(el,allowTransparent)=>{if(!(el instanceof Element))return false;" ++
  "if(el.closest('[inert],[aria-hidden=\"true\"],dialog:not([open])'))return false;" ++
  "const csEl=getComputedStyle(el);if(csEl.pointerEvents==='none')return false;" ++
  "const r=el.getBoundingClientRect();if(r.width<=1||r.height<=1)return false;" ++
  "const inVp=r.bottom>0&&r.top<innerHeight&&r.right>0&&r.left<innerWidth;" ++
  "let a=el;while(a&&a instanceof Element){const s=getComputedStyle(a);" ++
  "if(s.display==='none'||s.visibility==='hidden')return false;" ++
  "if(parseFloat(s.opacity||'1')===0){" ++
  "const tl=s.animationTimeline||'auto';const hasScrollTl=(tl!=='auto'&&tl!=='none');" ++
  "if(inVp&&!hasScrollTl&&!allowTransparent)return false;}" ++
  "a=a.parentElement;}" ++
  "return true;};" ++
  "const isVis=(el)=>isVisWith(el,false);" ++
  "const isTransparent=(el)=>!isVis(el)&&isVisWith(el,true);" ++
  "const exSel=window.__flowshotExclude||'';const excluded=(el)=>!!(exSel&&el.closest(exSel));" ++
  -- How a node takes part in the tree: 0 left out with its subtree, 1 only its children, 2 kept.
  -- A wrapper without a box of its own (`display:contents`, a zero-size overlay root) and one that
  -- ignores the pointer still show their children.
  "const treeMode=(el)=>{if(el.matches('[inert],[aria-hidden=\"true\"],dialog:not([open])'))return 0;" ++
  "const s=getComputedStyle(el);if(s.display==='none')return 0;if(s.display==='contents')return 2;" ++
  "const r=el.getBoundingClientRect();" ++
  "if(parseFloat(s.opacity||'1')===0){const tl=s.animationTimeline||'auto';" ++
  "if(r.bottom>0&&r.top<innerHeight&&r.right>0&&r.left<innerWidth&&(tl==='auto'||tl==='none'))return 0;}" ++
  "if(s.visibility!=='visible')return 1;" ++
  "if(r.width<=1||r.height<=1)return s.overflowX!=='visible'||s.overflowY!=='visible'?0:1;" ++
  "return 2;};" ++
  -- The part of the page that scrolls: the document, or the largest pane that fills half the view.
  "const mainScroller=()=>{const d=document.scrollingElement||document.documentElement;" ++
  "const hid=[document.documentElement,document.body].some(e=>e&&getComputedStyle(e).overflowY==='hidden');" ++
  "if(!hid&&d.scrollHeight>innerHeight*1.25)return d;let best=null,area=0;" ++
  "for(const e of document.querySelectorAll('main,div,section,article,ul')){" ++
  "if(e.clientHeight<innerHeight*.5||e.scrollHeight<=e.clientHeight*1.25)continue;" ++
  "const o=getComputedStyle(e).overflowY;if(o!=='auto'&&o!=='scroll')continue;" ++
  "const a=e.clientWidth*e.clientHeight;if(a>area){area=a;best=e;}}return best;};" ++
  "const press=(el)=>{if(typeof el.click==='function'){el.click();return;}" ++
  "const r=el.getBoundingClientRect();const o={bubbles:true,cancelable:true,view:window,clientX:r.left+r.width/2,clientY:r.top+r.height/2};" ++
  "for(const t of ['pointerdown','mousedown','pointerup','mouseup','click'])" ++
  "el.dispatchEvent(t.startsWith('pointer')?new PointerEvent(t,o):new MouseEvent(t,o));};" ++
  "const unocc=(el)=>{const r=el.getBoundingClientRect();" ++
  "const l=Math.max(0,r.left),t=Math.max(0,r.top),ri=Math.min(innerWidth,r.right),b=Math.min(innerHeight,r.bottom);" ++
  "if(ri-l<=1||b-t<=1)return true;" ++
  "const h=document.elementFromPoint((l+ri)/2,(t+b)/2);" ++
  "return !h||el.contains(h)||h.contains(el);};" ++
  "const roleOf=(el)=>{const r=el.getAttribute('role');if(r)return r;" ++
  "const tag=el.tagName.toLowerCase();" ++
  "if(tag==='a'&&el.hasAttribute('href'))return 'link';" ++
  "if(tag==='button'||tag==='summary')return 'button';" ++
  "if(tag==='main')return 'main';if(tag==='article')return 'article';if(tag==='nav')return 'navigation';" ++
  "if(tag==='header')return 'banner';if(tag==='footer')return 'contentinfo';" ++
  "if(tag==='aside')return 'complementary';if(tag==='dialog')return 'dialog';" ++
  "if(tag==='ul'||tag==='ol')return 'list';if(tag==='li')return 'listitem';" ++
  "if(tag==='table')return 'table';if(tag==='tr')return 'row';if(tag==='td')return 'cell';if(tag==='th')return 'columnheader';" ++
  "if(tag==='form')return 'form';if(tag==='fieldset'||tag==='details')return 'group';if(tag==='svg')return 'graphics-document';if(tag==='canvas')return 'canvas';" ++
  "if(tag==='select')return 'combobox';if(tag==='textarea')return 'textbox';" ++
  "if(tag==='input'){const t=(el.type||'text').toLowerCase();if(t==='checkbox')return 'checkbox';if(t==='radio')return 'radio';if(t==='password')return 'passwordbox';if(t==='submit'||t==='button')return 'button';return 'textbox';}" ++
  "if(/^h[1-6]$/.test(tag))return 'heading';return 'generic';};" ++
  "const normTx=(s)=>(s||'').trim().replace(/\\s+/g,' ').slice(0,80);" ++
  "const sel='a[href],button,[role=\"button\"],[role=\"tab\"],[role=\"link\"],[role=\"menuitem\"],[role=\"menuitemcheckbox\"],[role=\"menuitemradio\"],[role=\"option\"],[role=\"switch\"],[role=\"checkbox\"],[role=\"radio\"],[role=\"combobox\"],[role=\"treeitem\"],[aria-haspopup]:not([aria-haspopup=\"false\"]),[aria-expanded],[aria-controls],button[popovertarget],details>summary,input[type=\"radio\"],input[type=\"checkbox\"],select';" ++
  "const nameOf=(el)=>{const lb=el.getAttribute('aria-labelledby');" ++
  "if(lb){const t=normTx(lb.split(/\\s+/).map(id=>{const n=document.getElementById(id);return n?((n instanceof HTMLElement?n.innerText:n.textContent)||''):'';}).join(' '));if(t)return t;}" ++
  "const al=el.getAttribute('aria-label');if(al&&al.trim())return normTx(al);" ++
  "if('labels' in el&&el.labels&&el.labels.length){const lt=normTx([...el.labels].map(x=>x.innerText||x.textContent||'').join(' '));if(lt)return lt;}" ++
  "const cl=el.closest('label');if(cl&&cl!==el){const lt=normTx(cl.innerText||cl.textContent||'');if(lt)return lt;}" ++
  "if(el.tagName.toLowerCase()==='a'){const h=el.querySelector('h1,h2,h3,h4,h5,h6');if(h){const ht=normTx((h instanceof HTMLElement?h.innerText:h.textContent)||'');if(ht)return ht;}}" ++
  "const tx=normTx((el instanceof HTMLElement?el.innerText:el.textContent)||'');if(tx)return tx;" ++
  "const ti=el.getAttribute('title');if(ti&&ti.trim())return normTx(ti);" ++
  "const ph=el.getAttribute('placeholder');if(ph&&ph.trim())return normTx(ph);" ++
  "const ro=roleOf(el);" ++
  "if((ro==='switch'||ro==='checkbox'||ro==='radio'||ro==='combobox')&&el.parentElement){" ++
  "const p=el.parentElement;if(p.querySelectorAll(sel).length===1){const pt=normTx(p.innerText||p.textContent||'');if(pt)return pt;}}" ++
  "return '';};" ++
  "const isDisclose=(el,role,name)=>{" ++
  "const hp=el.getAttribute('aria-haspopup');if(hp&&hp!=='false')return true;" ++
  "if(el.hasAttribute('aria-expanded')||el.hasAttribute('aria-controls')||el.hasAttribute('popovertarget'))return true;" ++
  "if(el.tagName.toLowerCase()==='summary')return true;" ++
  "if(role==='combobox'||role==='tab'||role==='switch'||role==='treeitem')return true;" ++
  "if(el.getAttribute('aria-pressed')!==null)return true;" ++
  "const nl=(name||'').toLowerCase();" ++
  "if(nl==='close'||nl.startsWith('close '))return true;" ++
  "return false;};" ++
  "const getActiveScope=()=>{" ++
  "const modals=[...document.querySelectorAll('dialog[open],[role=\"dialog\"][aria-modal=\"true\"],[role=\"alertdialog\"][aria-modal=\"true\"]')].filter(isVis);" ++
  "if(modals.length)return modals[modals.length-1];" ++
  "const popups=[...document.querySelectorAll('[role=\"menu\"],[role=\"listbox\"]')].filter(e=>{if(!isVis(e))return false;if(e.closest('nav'))return false;return e.querySelectorAll(sel).length>0;});" ++
  "if(popups.length)return popups[popups.length-1];" ++
  "const dialogs=[...document.querySelectorAll('[role=\"dialog\"]:not([aria-modal=\"true\"])')].filter(e=>{if(!isVis(e))return false;const r=e.getBoundingClientRect();return (r.width<innerWidth*0.88||r.height<innerHeight*0.88)&&e.querySelectorAll(sel).length>0;});" ++
  "if(dialogs.length)return dialogs[dialogs.length-1];" ++
  "return null;};"

/-- Self-contained JS snippet evaluated inside the page over CDP to capture
    the current URL, title, semantic ARIA accessibility tree, and visible unoccluded interactive controls. -/
def domCollectJs : String :=
  "(function(){" ++ sharedDomHelpersJs ++
  "const activeScope=getActiveScope();" ++
  "const buildTree=(el,depth)=>{if(!el||depth>200)return null;" ++
  "const mode=treeMode(el);if(mode===0)return null;" ++
  "const role=mode===1?'generic':roleOf(el);const kids=[];" ++
  "if(role!=='graphics-document'){for(const c of el.children){const k=buildTree(c,depth+1);if(k)kids.push(k);}}" ++
  "if(mode===1)return kids.length===0?null:kids.length===1?kids[0]:{role,children:kids};" ++
  "const isPop=(()=>{try{return el.matches(':popover-open');}catch(_){return false;}})();" ++
  "const isExp=el.getAttribute('aria-expanded')==='true'||(el.tagName.toLowerCase()==='details'&&el.hasAttribute('open'))||isPop;" ++
  "if(role==='generic'&&!isExp&&kids.length===1)return kids[0];" ++
  "if(role==='generic'&&!isExp&&kids.length===0)return null;" ++
  "const out={role};const st=[];" ++
  "if(role==='heading'){const lv=parseInt(el.tagName.slice(1),10);if(!isNaN(lv))out.level=lv;}" ++
  "if(el.getAttribute('aria-pressed')==='true')out.pressed=true;" ++
  "if(el.getAttribute('aria-selected')==='true')out.selected=true;" ++
  "if(isExp){out.expanded=true;const nm=normTx(nameOf(el)).slice(0,24).toLowerCase();if(nm)st.push('exp:'+nm);}" ++
  "if(el.getAttribute('aria-checked')==='true'||(el instanceof HTMLInputElement&&el.checked))out.checked=true;" ++
  "if(el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true')out.disabled=true;" ++
  "if(role==='status'||role==='alert'||role==='log'){const tx=(el.innerText||'').trim().slice(0,80);if(tx)out.text=tx;}" ++
  "if(role==='dialog'||role==='alertdialog'||role==='menu'||role==='listbox'||role==='tooltip'){" ++
  "const h=el.querySelector('h1,h2,h3,h4');const lbl=normTx(el.getAttribute('aria-label')||(h?h.innerText:'')||(el.innerText||'')).slice(0,32).toLowerCase();" ++
  "if(lbl){out.text=lbl;st.push('ov:'+lbl);}}" ++
  "if(role==='group'||role==='radiogroup'||role==='region'){const al=(el.getAttribute('aria-label')||'').trim().slice(0,40);if(al)out.text=al;}" ++
  "if(role==='button'||role==='switch'){const nm=nameOf(el).toLowerCase();" ++
  "const m=nm.match(/^(play|pause|show|hide|mute|unmute|expand|collapse|open|close|dark|light|enable|disable)\\b/);" ++
  "if(m)st.push('tog:'+m[1]);}" ++
  "if(st.length)out.states=st;" ++
  "if(kids.length)out.children=kids;return out;};" ++
  "const els=[...document.querySelectorAll(sel)];const ctrls=[];" ++
  "const bulkMap=new Map();" ++
  "const heads=[...document.querySelectorAll('h1,h2,h3,h4,h5,h6,legend')].filter(isVis);" ++
  "const headOf=(el)=>{let t='';for(const h of heads){if(!(h.compareDocumentPosition(el)&4))break;t=normTx(h.innerText||h.textContent||'').slice(0,40)||t;}return t;};" ++
  "els.forEach((el)=>{if(!isVis(el)||excluded(el))return;if(activeScope&&!activeScope.contains(el))return;if(!unocc(el))return;" ++
  "const dis=el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true'||!!el.disabled;if(dis)return;" ++
  "const tag=el.tagName.toLowerCase();const role=roleOf(el);const href=el.getAttribute('href')||'';" ++
  "if(role==='separator'||role==='presentation'||role==='none'||role==='scrollbar'||role==='slider'||role==='region'||role==='tabpanel')return;" ++
  "if(el instanceof HTMLInputElement&&el.type==='radio'&&el.checked)return;" ++
  "if(role==='radio'&&el.getAttribute('aria-checked')==='true')return;" ++
  "if(role==='tab'&&el.getAttribute('aria-selected')==='true')return;" ++
  "if(el.getAttribute('aria-pressed')==='true'){const grp=el.closest('[role=\"group\"]');if(grp&&grp.querySelector('[aria-pressed=\"false\"]'))return;}" ++
  "const name=nameOf(el);" ++
  "if(tag==='a'&&href){if(el.hasAttribute('download'))return;ctrls.push({kind:'navigate',role:'link',name,href});}" ++
  "else if(name){" ++
  "let kind='click';" ++
  "if(isDisclose(el,role,name)){kind='disclose';}" ++
  "else if(role==='button'){" ++
  "const grp=el.closest('[role=\"region\"],section,nav,ul')||el.parentElement;" ++
  "if(grp){const sibs=[...grp.querySelectorAll('button,[role=\"button\"]')].filter(s=>isVis(s)&&!isDisclose(s,roleOf(s),nameOf(s)));" ++
  "if(sibs.length>=5){const cur=bulkMap.get(grp)||0;bulkMap.set(grp,cur+1);if(cur>=2)kind='bulk_click';}}}" ++
  "ctrls.push({kind,role,name,href:'',context:headOf(el)});}});" ++
  "const forms=[...document.querySelectorAll('form')].filter(f=>isVis(f)&&!excluded(f)&&(!activeScope||activeScope.contains(f)));" ++
  "const formScopes=forms.length?forms:(document.querySelector('main')?[document.querySelector('main')]:[]);" ++
  "formScopes.forEach((fm)=>{" ++
  "if(!isVis(fm)||(activeScope&&!activeScope.contains(fm)))return;" ++
  "const inps=[...fm.querySelectorAll('input:not([type=\"hidden\"]):not([type=\"submit\"]):not([type=\"button\"]):not([type=\"radio\"]):not([disabled]),textarea:not([disabled])')].filter(isVis);" ++
  "const needsFill=inps.some(i=>(i.type==='checkbox'&&!i.checked)||(i.type!=='checkbox'&&(i.required||i.type==='email'||i.type==='password')&&!(i.value||'').trim()));" ++
  "if(!needsFill)return;" ++
  "const btns=[...fm.querySelectorAll('button[type=\"submit\"],button:not([type]),input[type=\"submit\"]')].filter(b=>isVis(b)&&!b.disabled&&!b.hasAttribute('disabled')&&!isDisclose(b,roleOf(b),nameOf(b)));" ++
  "const sub=btns[0];if(!sub)return;" ++
  "const bName=nameOf(sub);if(!bName)return;" ++
  "ctrls.push({kind:'submit_form',role:'form',name:'Fill & '+bName,href:''});});" ++
  "const nav=performance.getEntriesByType('navigation')[0];" ++
  "const status=(nav&&typeof nav.responseStatus==='number'&&nav.responseStatus>0)?nav.responseStatus:200;" ++
  "const root=document.body?buildTree(document.body,0):null;" ++
  "const dt=(document.documentElement.dataset&&document.documentElement.dataset.theme)||(document.body&&document.body.dataset&&document.body.dataset.theme)||'';" ++
  "const isDark=document.documentElement.classList.contains('dark')||dt.toLowerCase()==='dark';" ++
  "if(root){const rs=root.states||[];if(dt)rs.push('theme:'+dt.toLowerCase());else if(isDark)rs.push('theme:dark');if(rs.length)root.states=rs;}" ++
  "const transparent=els.filter(el=>isTransparent(el)&&(!activeScope||activeScope.contains(el))).map(el=>roleOf(el)+':'+(nameOf(el)||'(unnamed)'));" ++
  -- A page that draws itself (canvas) can describe its state and controls to flowshot.
  "const call=(k)=>{try{const f=window[k];return typeof f==='function'?f():null;}catch(_){return null;}};" ++
  "const own=call('__flowshotState');" ++
  "const ownKids=own===null||own===undefined?[]:[{role:'app',states:['app:'+(typeof own==='string'?own:JSON.stringify(own))]}];" ++
  "for(const c of call('__flowshotControls')||[])if(c&&c.name&&typeof c.press==='function')ctrls.push({kind:'click',role:'app',name:normTx(String(c.name)),href:''});" ++
  "const sc=activeScope?null:mainScroller();" ++
  "const text=(document.body?document.body.innerText:'').replace(/\\s+/g,' ').trim().slice(0,20000);" ++
  "const html=document.body?document.body.innerHTML:'';let hash=5381;for(let i=0;i<html.length;i++)hash=(hash*33^html.charCodeAt(i))|0;" ++
  "return JSON.stringify({url:location.href,title:document.title||'',status,tree:[...(root?[root]:[]),...ownKids],controls:ctrls,transparent,text,markup:String(hash),canScroll:!!sc&&sc.scrollTop<50});" ++
  "})()"

/-- Stable semantic control locator: finds the exact control by `(role, name, occurrence)` at click time,
    eliminating DOM-index ref-shift bugs after reloads or dynamic banners. Handles scroll-reveal,
    `<select>`, `treeitem` expansion, and standard clicks. -/
def clickByTargetJs (target : String) : String :=
  let (base, occIdx) :=
    match target.splitOn "#" with
    | [b, nStr] => (b, nStr.toNat?.getD 0)
    | _ => (target, 0)
  let (wantRole, wantName) :=
    match base.splitOn ":" with
    | r :: rest => (r, String.intercalate ":" rest)
    | [] => ("button", base)
  let roleJson := (toJson wantRole).compress
  let nameJson := (toJson wantName).compress
  "(function(){" ++ sharedDomHelpersJs ++
  "const activeScope=getActiveScope();" ++
  s!"const wantRole={roleJson};const wantName={nameJson};const wantOcc={occIdx};" ++
  "if(wantRole==='app'){const c=(window.__flowshotControls?window.__flowshotControls():[]).filter(c=>normTx(String(c.name))===wantName)[wantOcc];" ++
  "if(!c)return 'ERR:not_found:app:'+wantName;c.press();return 'OK:'+location.href;}" ++
  -- Plain links come second: `explore` opens them by URL, so its numbering counts the rest only.
  "const els=[...document.querySelectorAll(sel)];" ++
  "for(const links of [false,true]){let seen=0;" ++
  "for(const el of els){if(!isVis(el)||excluded(el))continue;if(activeScope&&!activeScope.contains(el))continue;if(!unocc(el))continue;" ++
  "const dis=el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true'||!!el.disabled;if(dis)continue;" ++
  "const tag=el.tagName.toLowerCase();const role=roleOf(el);const href=el.getAttribute('href')||'';" ++
  "if(role==='separator'||role==='presentation'||role==='none'||role==='scrollbar'||role==='slider'||role==='region'||role==='tabpanel')continue;" ++
  "if((tag==='a'&&!!href)!==links)continue;" ++
  "if(el instanceof HTMLInputElement&&el.type==='radio'&&el.checked)continue;" ++
  "if(role==='radio'&&el.getAttribute('aria-checked')==='true')continue;" ++
  "if(role==='tab'&&el.getAttribute('aria-selected')==='true')continue;" ++
  "if(el.getAttribute('aria-pressed')==='true'){const grp=el.closest('[role=\"group\"]');if(grp&&grp.querySelector('[aria-pressed=\"false\"]'))continue;}" ++
  "const name=nameOf(el);" ++
  "if(role===wantRole&&name===wantName){if(seen===wantOcc){" ++
  "const u0=location.href;" ++
  "try{el.scrollIntoView({block:'center',inline:'nearest'});}catch(_){}" ++
  "if(tag==='select'&&el.options&&el.options.length>1){" ++
  "el.selectedIndex=(el.selectedIndex+1)%el.options.length;" ++
  "el.dispatchEvent(new Event('input',{bubbles:true}));" ++
  "el.dispatchEvent(new Event('change',{bubbles:true}));" ++
  "return 'OK:'+u0;}" ++
  "try{el.focus({preventScroll:true});}catch(_){}" ++
  "if(role==='treeitem'&&el.hasAttribute('aria-expanded')){" ++
  "const before=el.getAttribute('aria-expanded');" ++
  "const tog=el.querySelector('button,[data-toggle]');" ++
  "press(tog||el);" ++
  "if(el.getAttribute('aria-expanded')===before){el.dispatchEvent(new KeyboardEvent('keydown',{key:before==='true'?'ArrowLeft':'ArrowRight',bubbles:true}));}" ++
  "return 'OK:'+u0;}" ++
  -- A recording follows the page it shows, so the link opens there and not in another tab.
  "if(links)el.removeAttribute('target');" ++
  "press(el);return 'OK:'+u0;}seen++;}}}" ++
  "return 'ERR:not_found:' + wantRole + ':' + wantName + '#' + wantOcc;" ++
  "})()"

/-- Scroll the page to its end in steps, so lazy lists load and scroll-revealed parts appear, then
    rest one view below the top, where sticky bars and "back to top" buttons show. -/
def scrollRevealJs : String :=
  "(async function(){" ++ sharedDomHelpersJs ++
  "const s=mainScroller();if(!s)return 'OK:'+location.href;" ++
  "const vh=s.clientHeight||innerHeight;const wait=(ms)=>new Promise(r=>setTimeout(r,ms));" ++
  "const to=async(top,ms)=>{s.scrollTo({top,behavior:'instant'});await wait(ms);};" ++
  "for(let i=0,y=0;i<14&&y+vh<s.scrollHeight-2;i++){y+=vh*.8;await to(y,110);}" ++
  "await to(s.scrollHeight,250);await to(vh,100);return 'OK:'+location.href;" ++
  "})()"

/-- Fill the visible field whose label, placeholder or `name` attribute is `label`. -/
private def fillByLabelJs (label value : String) : String :=
  "(function(){" ++ sharedDomHelpersJs ++
  s!"const want={(toJson label).compress}.trim().toLowerCase();const val={(toJson value).compress};" ++
  "const norm=(t)=>(t||'').trim().toLowerCase().replace(/\\s*[*:]+$/,'');" ++
  "const fields=[...document.querySelectorAll('input:not([type=\"hidden\"]),textarea')].filter(isVis);" ++
  "const keys=(el)=>[nameOf(el),el.placeholder,el.name,el.id].map(norm);" ++
  "const el=fields.find(f=>keys(f).includes(want))||fields.find(f=>keys(f).some(k=>k.startsWith(want)));" ++
  "if(!el)return 'ERR:no visible field labelled '+want+'; fields: '+(fields.map(f=>norm(nameOf(f))||f.name||f.type).join(', ')||'none');" ++
  "el.focus();const proto=el.tagName==='TEXTAREA'?HTMLTextAreaElement.prototype:HTMLInputElement.prototype;" ++
  "Object.getOwnPropertyDescriptor(proto,'value').set.call(el,val);" ++
  "el.dispatchEvent(new Event('input',{bubbles:true}));el.dispatchEvent(new Event('change',{bubbles:true}));" ++
  "return 'OK:'+location.href;})()"

/-- Safely fill visible empty required inputs and consent checkboxes in a form and submit it
    using React-compatible value setters + synthetic input/change events. -/
def submitFormByTargetJs (target : String) (seedValuesJson : String := "{}") : String :=
  let (base, occIdx) :=
    match target.splitOn "#" with
    | [b, nStr] => (b, nStr.toNat?.getD 0)
    | _ => (target, 0)
  let rawName :=
    match base.splitOn ":" with
    | _ :: rest => String.intercalate ":" rest
    | [] => base
  let wantBtn :=
    if rawName.startsWith "Fill & " then (rawName.drop 7).toString else rawName
  let btnJson := (toJson wantBtn).compress
  "(function(){" ++ sharedDomHelpersJs ++
  "const activeScope=getActiveScope();" ++
  s!"const wantBtn={btnJson};const wantOcc={occIdx};const seedVals={seedValuesJson};" ++
  "const setVal=(el,val)=>{try{const proto=el.tagName==='TEXTAREA'?HTMLTextAreaElement.prototype:HTMLInputElement.prototype;" ++
  "const d=Object.getOwnPropertyDescriptor(proto,'value');if(d&&d.set)d.set.call(el,val);else el.value=val;}catch(_){el.value=val;}" ++
  "el.dispatchEvent(new Event('input',{bubbles:true}));el.dispatchEvent(new Event('change',{bubbles:true}));};" ++
  "const forms=[...document.querySelectorAll('form')].filter(f=>isVis(f)&&!excluded(f)&&(!activeScope||activeScope.contains(f)));" ++
  "const scopes=forms.length?forms:(document.querySelector('main')?[document.querySelector('main')]:[]);" ++
  "let seen=0;" ++
  "for(const fm of scopes){" ++
  "if(!isVis(fm)||(activeScope&&!activeScope.contains(fm)))continue;" ++
  "const inps=[...fm.querySelectorAll('input:not([type=\"hidden\"]):not([type=\"submit\"]):not([type=\"button\"]):not([type=\"radio\"]):not([disabled]),textarea:not([disabled])')].filter(isVis);" ++
  "const needsFill=inps.some(i=>(i.type==='checkbox'&&!i.checked)||(i.type!=='checkbox'&&(i.required||i.type==='email'||i.type==='password')&&!(i.value||'').trim()));" ++
  "if(!needsFill)continue;" ++
  "const btns=[...fm.querySelectorAll('button[type=\"submit\"],button:not([type]),input[type=\"submit\"]')].filter(b=>isVis(b)&&!b.disabled&&!b.hasAttribute('disabled')&&!isDisclose(b,roleOf(b),nameOf(b)));" ++
  "const sub=btns[0];if(!sub||nameOf(sub)!==wantBtn)continue;" ++
  "if(seen!==wantOcc){seen++;continue;}" ++
  "const u0=location.href;" ++
  "for(const i of inps){" ++
  "if(i.type==='checkbox'){if(!i.checked)i.click();continue;}" ++
  "if((i.value||'').trim())continue;" ++
  "const nm=(i.name||i.id||i.type||'').toLowerCase();" ++
  "const lbl=(nameOf(i)||i.placeholder||'').toLowerCase();" ++
  "const fromSeed=seedVals[i.name]||seedVals[i.id]||seedVals[i.type];" ++
  "let v=fromSeed||'';" ++
  "if(!v){if(i.type==='email'||nm.includes('email')||lbl.includes('email'))v='qa@example.test';" ++
  "else if(i.type==='password'||nm.includes('pass'))v='FlowshotQA!2026';" ++
  "else if(i.type==='number')v='42';" ++
  "else if(i.type==='url')v='https://example.test';" ++
  "else v='QA Learner';}" ++
  "setVal(i,v);}" ++
  "try{sub.scrollIntoView({block:'center',inline:'nearest'});}catch(_){}" ++
  "press(sub);return 'OK:'+u0;}" ++
  "return 'ERR:form_not_found:' + wantBtn + '#' + wantOcc;" ++
  "})()"

/-- Check whether the current page has settled past SPA loading skeletons, chunk fetches, `aria-busy`,
    and entrance animations. `anim` counts finite animations ending within 5 s that change whether a
    control can be seen or hit; `vis` and `hid` count the controls that are shown and the ones only
    `opacity: 0` keeps from being shown. -/
private def pageSettleProbeJs : String :=
  "(function(){" ++ sharedDomHelpersJs ++
  "const revealProps=['opacity','visibility','display','transform','translate','scale','clipPath'];" ++
  "const anim=document.getAnimations?document.getAnimations().filter(a=>{" ++
  "if(a.playState!=='running'||!a.effect||!a.effect.getKeyframes)return false;" ++
  "if(a.timeline&&!(a.timeline instanceof DocumentTimeline))return false;" ++
  "const end=Number(a.effect.getComputedTiming().endTime);if(!isFinite(end))return false;" ++
  "const left=(end-Number(a.currentTime||0))/(Math.abs(a.playbackRate)||1);if(left<=0||left>5000)return false;" ++
  "return a.effect.getKeyframes().some(k=>revealProps.some(p=>p in k));}).length:0;" ++
  "const all=[...document.querySelectorAll(sel)];" ++
  "const vis=all.filter(isVis).length;const hid=all.filter(isTransparent).length;" ++
  "const busy=!!document.querySelector('[aria-busy=\"true\"],.skeleton,[data-skeleton=\"true\"]');" ++
  "const ready=document.readyState==='complete';" ++
  "const a=document.querySelectorAll('a[href]').length;" ++
  "const tx=(document.body&&document.body.innerText?document.body.innerText:'').trim();" ++
  "const media=[...document.querySelectorAll('canvas,iframe,video,embed,object')].some(e=>{const r=e.getBoundingClientRect();return r.width>100&&r.height>100;});" ++
  "const blank=!media&&vis===0&&(!tx||(tx.length<60&&/^\\W*(loading|please wait|initiali[sz]ing|starting)/i.test(tx)));" ++
  "const btn=document.querySelectorAll('button,[role=\"button\"],[role=\"tab\"],[role=\"switch\"],[role=\"combobox\"],[role=\"radio\"],[role=\"checkbox\"],input,select').length;" ++
  "const res=(performance.getEntriesByType?performance.getEntriesByType('resource').length:0);" ++
  "return JSON.stringify({ready,busy,blank,anim,vis,hid,a,btn,res,url:location.href,title:document.title||'',len:tx.length});" ++
  "})()"

-- The sockets are wrapped in a `Proxy`, so that an app still reads `WebSocket.OPEN` and `instanceof`.
/-- Inject non-intrusive Motion (WAAPI/CSS animations, CLS, LoAF) + WebSocket/SSE telemetry probe. -/
def motionAndWsProbeInitJs : String :=
  "(function(){" ++
  "if(window.__flowshotTrace)return 'ALREADY';" ++
  "const t0=performance.now();" ++
  "const st={t0,motion:[],ws:[]};" ++
  "const relMs=()=>Math.max(0,Math.round(performance.now()-t0));" ++
  "const layoutProps=new Set(['width','height','top','left','right','bottom','margin','margin-top','margin-left','margin-right','margin-bottom','padding','padding-top','padding-left','padding-right','padding-bottom','border-width','font-size','line-height','grid-template-columns','grid-template-rows']);" ++
  "const descEl=(el)=>{if(!el||!(el instanceof Element))return '';const id=el.id?'#'+el.id:'';const cls=typeof el.className==='string'&&el.className.trim()?'.'+el.className.trim().split(/\\s+/).slice(0,2).join('.'):'';return (el.tagName.toLowerCase()+id+cls).slice(0,80);};" ++
  "try{const poCls=new PerformanceObserver((list)=>{for(const e of list.getEntries()){if(!e.hadRecentInput&&typeof e.value==='number'&&e.value>0.001){const src=(e.sources&&e.sources[0]&&e.sources[0].node)?descEl(e.sources[0].node):'document';st.motion.push({tMs:relMs(),kind:'layout_shift',target:src,property:'layout',durationMs:0,value:e.value.toFixed(3),layoutThrashing:true});}}});poCls.observe({type:'layout-shift',buffered:true});}catch(_){}" ++
  "try{const poLong=new PerformanceObserver((list)=>{for(const e of list.getEntries()){if(e.duration>=50){st.motion.push({tMs:relMs(),kind:'long_frame',target:e.name||'frame',property:'main-thread',durationMs:Math.round(e.duration),value:e.entryType||'longtask',layoutThrashing:false});}}});try{poLong.observe({type:'long-animation-frame',buffered:true});}catch(_){poLong.observe({type:'longtask',buffered:true});}}catch(_){}" ++
  "const parseDurMs=(el)=>{try{const raw=(getComputedStyle(el).transitionDuration||'0s').split(',')[0].trim();if(raw.endsWith('ms'))return Math.round(parseFloat(raw)||0);if(raw.endsWith('s'))return Math.round((parseFloat(raw)||0)*1000);}catch(_){}return 0;};" ++
  "document.addEventListener('transitionstart',(ev)=>{const prop=(ev.propertyName||'').toLowerCase();const dur=parseDurMs(ev.target);st.motion.push({tMs:relMs(),kind:'transition',target:descEl(ev.target),property:prop,durationMs:dur,value:prop,layoutThrashing:layoutProps.has(prop)});},true);" ++
  "document.addEventListener('animationstart',(ev)=>{st.motion.push({tMs:relMs(),kind:'animation',target:descEl(ev.target),property:ev.animationName||'css-animation',durationMs:0,value:ev.animationName||'',layoutThrashing:false});},true);" ++
  "try{const OrigWS=window.WebSocket;if(OrigWS){window.WebSocket=new Proxy(OrigWS,{construct(T,args,nt){const ws=Reflect.construct(T,args,nt);const rec={tStartMs:relMs(),url:String(args[0]),resourceType:'websocket',frames:[]};st.ws.push(rec);const origSend=ws.send.bind(ws);ws.send=function(d){try{rec.frames.push('>> '+String(d).slice(0,200));}catch(_){}return origSend(d);};ws.addEventListener('message',(m)=>{try{rec.frames.push('<< '+String(m.data).slice(0,200));}catch(_){}});return ws;}});}}catch(_){}" ++
  "try{const OrigES=window.EventSource;if(OrigES){window.EventSource=new Proxy(OrigES,{construct(T,args,nt){const es=Reflect.construct(T,args,nt);const rec={tStartMs:relMs(),url:String(args[0]),resourceType:'eventsource',frames:[]};st.ws.push(rec);es.addEventListener('message',(m)=>{try{rec.frames.push('<< '+String(m.data).slice(0,200));}catch(_){}});return es;}});}}catch(_){}" ++
  "window.__flowshotTrace=st;return 'OK';" ++
  "})()"

/-- Harvest collected Motion/WAAPI/CLS/LoAF samples and WS/SSE frame logs from the page. -/
def motionAndWsProbeHarvestJs : String :=
  "(function(){" ++
  "const st=window.__flowshotTrace||{t0:0,motion:[],ws:[]};" ++
  "const relMs=()=>Math.max(0,Math.round(performance.now()-(st.t0||0)));" ++
  "const layoutProps=new Set(['width','height','top','left','right','bottom','margin','margin-top','margin-left','margin-right','margin-bottom','padding','padding-top','padding-left','padding-right','padding-bottom','border-width','font-size','line-height','grid-template-columns','grid-template-rows']);" ++
  "try{if(document.getAnimations){for(const a of document.getAnimations()){const eff=a.effect;const timing=eff&&eff.getTiming?eff.getTiming():{};const dur=typeof timing.duration==='number'&&isFinite(timing.duration)?Math.round(timing.duration):0;const kf=eff&&eff.getKeyframes?eff.getKeyframes():[];const props=new Set();for(const f of kf){for(const k of Object.keys(f)){if(k!=='offset'&&k!=='easing'&&k!=='composite'&&k!=='computedOffset')props.add(k);}}const pStr=[...props].join(',')||(a.animationName||'waapi');const thrash=[...props].some(p=>layoutProps.has(p.replace(/[A-Z]/g,m=>'-'+m.toLowerCase())));const tgt=(eff&&eff.target&&eff.target.tagName)?eff.target.tagName.toLowerCase():'element';st.motion.push({tMs:relMs(),kind:'animation',target:tgt,property:pStr,durationMs:dur,value:a.playState||'running',layoutThrashing:thrash});}}}catch(_){}" ++
  "return JSON.stringify({motion:st.motion,ws:st.ws});" ++
  "})()"

def parseEvalJsonOutput (raw : String) : Except String Json := do
  let trimmed := raw.trimAscii.toString
  match Json.parse trimmed with
  | .ok (.str inner) => Json.parse inner
  | .ok obj => pure obj
  | .error e => Except.error s!"eval JSON parse failed: {e}"

/-- Evaluate an in-page probe that returns a `JSON.stringify` payload over CDP and decode it
    into `Json` (`evalString` already unwraps the single `Runtime.evaluate` string value). -/
def evalProbeJson (cdp : CdpSession) (expr : String) : IO Json := do
  let raw ← cdp.evalString expr
  match parseEvalJsonOutput raw with
  | .ok j => pure j
  | .error e => throw (IO.userError e)

private def probeNat (j : Json) (k : String) : Nat :=
  (j.getObjVal? k).bind Json.getNat? |>.toOption |>.getD 0

private def probeBool (j : Json) (k : String) : Bool :=
  (j.getObjVal? k).bind Json.getBool? |>.toOption |>.getD false

private def probeStr (j : Json) (k : String) : String :=
  (j.getObjVal? k).bind Json.getStr? |>.toOption |>.getD ""

/-- Ticks of 160 ms that `waitForSettle` allows a page that still loads, shows a skeleton, or has
    nothing on it yet: about 10 s. -/
def defaultSlowTicks : Nat := 62

/-- Wait for SPA hydration, lazy route chunks, and loading skeletons to settle by watching the
    in-page settle probe until its UI signature is stable. `slowTicks` is the extra budget for a
    page that still loads or is blank; once a page used it up, later waits get a short one, so a
    page that never settles costs it once. With `quick`, one unchanged probe is enough. -/
def waitForSettle (cdp : CdpSession) (slowTicks : IO.Ref Nat) (maxTicks : Nat := 14)
    (quick : Bool := false) : IO Unit := do
  let mut prevSig := ""
  let mut stableTicks : Nat := 0
  let mut animTicks : Nat := 36
  let mut hiddenTicks : Nat := 18
  let mut slowLeft : Nat ← slowTicks.get
  let mut ticks : Nat := 0
  while ticks < maxTicks do
    let mut waiting := false
    let j? ← try some <$> evalProbeJson cdp pageSettleProbeJs catch _ => pure none
    if let some j := j? then
      let aCnt := probeNat j "a"
      let btnCnt := probeNat j "btn"
      let resCnt := probeNat j "res"
      let len := probeNat j "len"
      let vis := probeNat j "vis"
      let sig := s!"{probeStr j "url"}:{resCnt}:{aCnt}:{btnCnt}:{vis}:{len}:{probeStr j "title"}"
      -- Entrance animations get their own bounded budget (about 6 s), and so do a page whose every
      -- control is still transparent (about 3 s, for fades driven by script timers).
      if (probeBool j "blank" || probeBool j "busy" || !probeBool j "ready") && slowLeft > 0 then
        waiting := true
        slowLeft := slowLeft - 1
        if slowLeft == 0 then slowTicks.modify (min 12)
      else if probeNat j "anim" > 0 && animTicks > 0 then
        waiting := true
        animTicks := animTicks - 1
      else if vis == 0 && probeNat j "hid" > 0 && hiddenTicks > 0 then
        waiting := true
        hiddenTicks := hiddenTicks - 1
      -- A press can ask the server and then leave the page: until the answer and the next page
      -- are there, the old page is still shown. A request that never ends uses the budget up once.
      else if slowLeft > 0 && (← cdp.inflightRequests) > 0 then
        waiting := true
        slowLeft := slowLeft - 1
        if slowLeft == 0 then slowTicks.modify (min 12)
      let needTicks : Nat := if quick then 1 else if btnCnt == 0 && len < 140 then 4 else 3
      if !waiting && sig == prevSig then
        stableTicks := stableTicks + 1
        if stableTicks >= needTicks then break
      else
        stableTicks := 0
        prevSig := sig
    if !waiting then ticks := ticks + 1
    IO.sleep 160

/-- `waitForSettle` with its own slow-page budget, for one-off waits. -/
def waitForPageSettleCdp (cdp : CdpSession) (maxTicks : Nat := 14) : IO Unit := do
  waitForSettle cdp (← IO.mkRef defaultSlowTicks) maxTicks

/-- Evaluate a click or submit script that answers `OK:<url>` or `ERR:<reason>`, retrying for about
    3 s while it answers `ERR`, because a control found at discovery can render or fade in later on
    a replay. Returns the last answer. -/
def evalActionWithRetry (cdp : CdpSession) (script : String) : IO String := do
  let attempt : IO String :=
    try cdp.evalString script catch e => pure s!"ERR:eval_failed:{e}"
  let mut out ← attempt
  for _ in [0:12] do
    if !out.startsWith "ERR:" then break
    IO.sleep 250
    out ← attempt
  pure out

/-- Whether a click target is flowshot's `role:name` form rather than a CSS selector. -/
def isSemanticTarget (target : String) : Bool :=
  target.contains ':' && !["http", "#", ".", "[", "input", "@"].any (fun (p : String) => target.startsWith p) &&
    !target.contains '>' && !target.contains '['

/-- Fill a field given as `label:<label>` or as a CSS selector, retrying while it is not there. -/
def fillByTarget (cdp : CdpSession) (target value : String) : IO Unit := do
  if target.startsWith "label:" then
    let out ← evalActionWithRetry cdp (fillByLabelJs (target.drop 6).toString value)
    if out.startsWith "ERR:" then
      throw (IO.userError s!"fill failed for {target}: {(out.drop 4).toString}")
  else
    for _ in [0:12] do
      if (← try cdp.fillSelector target value; pure true catch _ => pure false) then return ()
      IO.sleep 250
    cdp.fillSelector target value

/-- Click a control given as `role:name` or as a CSS selector, retrying while it is not there. -/
def clickByTarget (cdp : CdpSession) (target : String) : IO Unit := do
  if isSemanticTarget target then
    let out ← evalActionWithRetry cdp (clickByTargetJs target)
    if out.startsWith "ERR:" then
      throw (IO.userError s!"click failed for {target}: {out.trimAscii}")
  else
    for _ in [0:12] do
      if (← try cdp.clickSelector target; pure true catch _ => pure false) then return ()
      IO.sleep 250
    cdp.clickSelector target

/-- Harvest motion samples and WS/SSE frame logs from the in-page `__flowshotTrace` probe. -/
def harvestMotionAndWsProbeCdp (cdp : CdpSession) : IO (List MotionSample × List NetworkEntry) := do
  let j? ← try some <$> evalProbeJson cdp motionAndWsProbeHarvestJs catch _ => pure none
  match j? with
  | none => pure ([], [])
  | some j =>
      let motion : List MotionSample := match (j.getObjVal? "motion").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap fun item => (fromJson? item).toOption
        | .error _ => []
      let wsEntries : List NetworkEntry := match (j.getObjVal? "ws").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap fun item =>
            let url := (item.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD ""
            if url.isEmpty then none
            else
              let tStart := (item.getObjVal? "tStartMs").bind Json.getNat? |>.toOption |>.getD 0
              let rtype := (item.getObjVal? "resourceType").bind Json.getStr? |>.toOption |>.getD "websocket"
              let frames := match (item.getObjVal? "frames").bind Json.getArr? with
                | .ok fa => fa.toList.filterMap (fun v => v.getStr?.toOption)
                | .error _ => []
              some { tStartMs := tStart, tEndMs := tStart, durationMs := 0, method := "WS", url,
                     status := 101, resourceType := rtype, wsFrames := frames }
        | .error _ => []
      pure (motion, wsEntries)

/-- IndexedDB helpers. A copy is made inside the browser with structured clones, so blobs and
    crypto keys survive; `shadow` is the name a database's baseline copy is kept under. -/
private def idbHelpersJs : String :=
  "const shadow='__flowshot_backup__:';" ++
  "const done=(q,what)=>new Promise((res,rej)=>{const t=setTimeout(()=>rej(new Error('IndexedDB '+what+' timed out')),5000);" ++
  "q.onsuccess=()=>{clearTimeout(t);res(q.result);};q.onerror=()=>{clearTimeout(t);rej(q.error);};});" ++
  "const names=async()=>(await indexedDB.databases()).map(d=>d.name).filter(Boolean);" ++
  "const drop=(n)=>done(indexedDB.deleteDatabase(n),'delete of '+n);" ++
  "const copyDb=async(from,to)=>{await drop(to);const a=await done(indexedDB.open(from),'open of '+from);" ++
  "const stores=[...a.objectStoreNames];const rows=[];" ++
  "if(stores.length){const tx=a.transaction(stores,'readonly');for(const s of stores){const o=tx.objectStore(s);" ++
  "const ix=[...o.indexNames].map(i=>{const x=o.index(i);return [i,x.keyPath,{unique:x.unique,multiEntry:x.multiEntry}];});" ++
  "const keys=done(o.getAllKeys(),'read');const vals=done(o.getAll(),'read');" ++
  "rows.push({s,kp:o.keyPath,ai:o.autoIncrement,ix,keys:await keys,vals:await vals});}}" ++
  "const q=indexedDB.open(to,a.version);q.onupgradeneeded=()=>{for(const r of rows){" ++
  "const o=q.result.createObjectStore(r.s,{keyPath:r.kp,autoIncrement:r.ai});for(const i of r.ix)o.createIndex(...i);}};" ++
  "const b=await done(q,'open of '+to);" ++
  "if(stores.length){const tx=b.transaction(stores,'readwrite');for(const r of rows){const o=tx.objectStore(r.s);" ++
  "r.vals.forEach((v,i)=>r.kp===null?o.put(v,r.keys[i]):o.put(v));}" ++
  "await new Promise((res,rej)=>{tx.oncomplete=res;tx.onabort=tx.onerror=()=>rej(tx.error);});}" ++
  "a.close();b.close();};"

private def captureOriginStorageJs (expectedOrigin : String) : String :=
  let origJson := (toJson expectedOrigin).compress
  "(async function(){" ++ idbHelpersJs ++
  s!"const exp={origJson};" ++
  "if(exp&&location.origin!==exp)return JSON.stringify({matched:false});" ++
  "const ls={};try{for(let i=0;i<localStorage.length;i++){const k=localStorage.key(i);if(k!==null)ls[k]=localStorage.getItem(k);}}catch(_){}" ++
  "const ss={};try{for(let i=0;i<sessionStorage.length;i++){const k=sessionStorage.key(i);if(k!==null)ss[k]=sessionStorage.getItem(k);}}catch(_){}" ++
  "const idbs=[];let all=[];try{all=await names();}catch(_){}" ++
  "for(const n of all){if(n.startsWith(shadow))continue;await copyDb(n,shadow+n);idbs.push(n);}" ++
  "return JSON.stringify({matched:true,ls,ss,idbs});" ++
  "})()"

private def restoreOriginStorageJs (expectedOrigin lsJson ssJson idbsJson : String) : String :=
  let origJson := (toJson expectedOrigin).compress
  "(async function(){" ++ idbHelpersJs ++
  s!"const exp={origJson};const initLs={lsJson};const initSs={ssJson};const base={idbsJson};" ++
  "if(exp&&location.origin!==exp)return 'SKIP';" ++
  "try{localStorage.clear();for(const [k,v] of Object.entries(initLs)){if(typeof v==='string')localStorage.setItem(k,v);}}catch(_){}" ++
  "try{sessionStorage.clear();for(const [k,v] of Object.entries(initSs)){if(typeof v==='string')sessionStorage.setItem(k,v);}}catch(_){}" ++
  "let all=[];try{all=await names();}catch(_){return 'OK';}" ++
  "for(const n of all)if(!n.startsWith(shadow)&&!base.includes(n))await drop(n);" ++
  "for(const n of base)await copyDb(shadow+n,n);" ++
  "return 'OK';" ++
  "})()"

private def dropShadowDatabasesJs : String :=
  "(async function(){" ++ idbHelpersJs ++
  "for(const n of await names())if(n.startsWith(shadow))await drop(n);return 'OK';})()"

private def navQueryGroupKey (href curUrl : String) : Option String :=
  match parseHref href curUrl with
  | none => none
  | some p =>
      let qPart := (href.splitOn "?").drop 1 |>.headD ""
      let qClean := (qPart.splitOn "#").headD ""
      if qClean.isEmpty then none
      else
        let keys := (qClean.splitOn "&").filterMap fun kv =>
          let k := (kv.splitOn "=").headD ""
          if k.isEmpty then none else some k
        let sortedKeys := dedupSorted keys
        some (p.pathname ++ "?" ++ String.intercalate "&" sortedKeys)

/-- One-time bootstrap applied to a fresh CDP session before the first snapshot: extra HTTP
    headers, cookies, a Playwright-style `storageState` JSON file, and login steps executed
    against `loginTarget?`. Built once by `PersonaRunner` so resolved secrets stay in memory. -/
structure WebBootstrapConfig where
  extraHeaders : List (String × String) := []
  cookies : List (String × String) := []
  storageStatePath? : Option System.FilePath := none
  loginSteps : List Action := []
  loginTarget? : Option String := none
  /-- Where the browser must be once the login steps ran, as a location pattern like `/home`. -/
  expectLocation? : Option String := none
  /-- Text the page must show once the login steps ran. -/
  expectText? : Option String := none
  deriving Repr, Inhabited

/-- Settings of a web run that the person picks: what the browser pretends to be, what it loads
    before the page's own scripts, and what is left unexplored. -/
structure WebOptions where
  reducedMotion : Bool := false
  colorScheme? : Option String := none
  viewportWidth : Nat := 1280
  viewportHeight : Nat := 800
  initScript? : Option System.FilePath := none
  storageState? : Option System.FilePath := none
  settleTimeoutMs : Nat := 10000
  /-- CSS selector of a region whose links and controls are not explored. -/
  excludeWithin? : Option String := none
  deriving Repr, Inhabited

/-- `1280x800` as (width, height). -/
def parseSize (s : String) : Option (Nat × Nat) :=
  match s.toLower.splitOn "x" with
  | [w, h] => match w.trimAscii.toString.toNat?, h.trimAscii.toString.toNat? with
    | some w, some h => if w > 0 && h > 0 then some (w, h) else none
    | _, _ => none
  | _ => none

/-- Web options from the values of the command line or of a tool call. A value that cannot be read is
    an error, so a typo never runs with the default instead. -/
def readWebOptions (reducedMotion : Bool) (theme? size? initScript? storageState? excludeWithin? : Option String)
    (settleTimeoutMs? : Option Nat) : IO WebOptions := do
  if let some t := theme? then
    if t != "light" && t != "dark" then
      throw (IO.userError s!"theme must be `light` or `dark`, not `{t}`")
  let (w, h) ← match size? with
    | none => pure (1280, 800)
    | some s => match parseSize s with
      | some wh => pure wh
      | none => throw (IO.userError s!"size must look like 1280x800, not `{s}`")
  for f? in [initScript?, storageState?] do
    if let some f := f? then
      if !(← System.FilePath.pathExists f) then throw (IO.userError s!"file not found: {f}")
  pure {
    reducedMotion, colorScheme? := theme?, viewportWidth := w, viewportHeight := h
    initScript? := initScript?.map System.FilePath.mk, storageState? := storageState?.map System.FilePath.mk
    settleTimeoutMs := settleTimeoutMs?.getD ({} : WebOptions).settleTimeoutMs, excludeWithin? }

/-- Wait up to 5 s for the page to show that the login worked, and throw when it does not. Without
    an expectation, a password field that is still on screen counts as a failed login. -/
private def checkLogin (cdp : CdpSession) (boot : WebBootstrapConfig) : IO Unit := do
  let probe := "(function(){" ++ sharedDomHelpersJs ++
    "return JSON.stringify({url:location.href,path:location.pathname,hashed:location.pathname+location.hash,text:document.body?document.body.innerText:''," ++
    "pw:[...document.querySelectorAll('input[type=\"password\"]')].some(isVis)});})()"
  let mut problem := ""
  for _ in [0:20] do
    let j ← try evalProbeJson cdp probe catch _ => pure (Json.mkObj [])
    let url := probeStr j "url"
    let atLocation (want : String) : Bool :=
      [probeStr j "path", probeStr j "hashed", locationPatternOf url].any
        (Flowshot.Persona.locationMatchesAccessPattern · want)
    problem :=
      match boot.expectLocation?, boot.expectText? with
      | none, none => if probeBool j "pw" then s!"a password field is still shown at {url}" else ""
      | loc?, txt? =>
          if !(loc?.all atLocation) then s!"expected to be at {loc?.getD ""} but the page is {url}"
          else if !(txt?.all fun t => (probeStr j "text").contains t) then
            s!"expected the text \"{txt?.getD ""}\" at {url}"
          else ""
    if problem.isEmpty && !url.isEmpty then return ()
    IO.sleep 250
  throw (IO.userError s!"login did not work: {if problem.isEmpty then "the page did not answer" else problem}")

def applyWebBootstrap (cdp : CdpSession) (startTarget : String)
    (boot : WebBootstrapConfig) : IO Unit := do
  if let some stPath := boot.storageStatePath? then
    cdp.loadStorageState stPath
  if !boot.extraHeaders.isEmpty then
    cdp.setExtraHeaders boot.extraHeaders
  for (name, value) in boot.cookies do
    cdp.setCookie name value startTarget
  if !boot.loginSteps.isEmpty then
    cdp.navigate (boot.loginTarget?.getD startTarget)
    waitForPageSettleCdp cdp
    for step in boot.loginSteps do
      if step.kind == "navigate" then
        cdp.navigate step.target
        waitForPageSettleCdp cdp
      else if step.kind == "fill" then
        fillByTarget cdp step.target (step.value.getD "")
      else if step.kind == "press" then
        cdp.pressKey step.target
        IO.sleep 80
      else if step.kind == "wait" then
        IO.sleep (step.target.toNat?.getD 300).toUInt32
      else if step.kind == "submit_form" then
        let out ← evalActionWithRetry cdp (submitFormByTargetJs step.target "{}")
        if out.startsWith "ERR:" then
          throw (IO.userError s!"login submit_form failed for {step.target}: {out.trimAscii}")
        waitForPageSettleCdp cdp 8
      else
        clickByTarget cdp step.target
        waitForPageSettleCdp cdp 4
    checkLogin cdp boot

/-- Apply the person's web settings to a fresh session, before the first page is opened. -/
def applyWebOptions (cdp : CdpSession) (opts : WebOptions) : IO Unit := do
  if opts.reducedMotion || opts.colorScheme?.isSome then
    cdp.setMediaPreferences opts.reducedMotion opts.colorScheme?
  if let some css := opts.excludeWithin? then
    let quoted := (toJson css).compress
    let _ ← try cdp.evalJson s!"document.querySelector({quoted})"
      catch _ => throw (IO.userError s!"Not a valid CSS selector to exclude: {css}")
    cdp.addInitScript s!"window.__flowshotExclude={quoted};"
  if let some path := opts.initScript? then
    cdp.addInitScript (← IO.FS.readFile path)
  if let some path := opts.storageState? then
    cdp.loadStorageState path

/-- Create a Zero-Node Web / Electron driver over one persistent native CDP session.
    The same session backs `reset`, `snapshot`, `perform`, and `screenshot`. `close` always
    tears the session down: when flowshot launched Chrome it is terminated so no orphan
    processes leak (persistent `--session` profiles keep cookies and storage on disk, so
    nothing is lost), while an external `--cdp` browser is only disconnected. -/
def createCdpWebDriver (startTarget : String) (platform : String := "web")
    (sessionName? cdpUrl? : Option String := none) (seedForm? : Option Json := none)
    (keepSessionOpen : Bool := false) (bootstrap? : Option WebBootstrapConfig := none)
    (opts : WebOptions := {}) : IO AppDriver := do
  let startOriginStr := (parseHref startTarget startTarget).map (·.origin) |>.getD ""
  let startHost := ((startOriginStr.splitOn "://").getLast?.getD "" |>.splitOn ":").headD ""
  -- Storage and cookies as they were before the application first ran: (ls, ss, IndexedDB, cookies)
  let baselineRef ← IO.mkRef (none : Option (String × String × String × Array Json))
  let slowTicks ← IO.mkRef (max 1 (opts.settleTimeoutMs / 160))
  let seedFormJson : String := (seedForm?.getD (Json.mkObj [])).compress
  let cdp ← CdpSession.open sessionName? cdpUrl? opts.viewportWidth opts.viewportHeight
  let settle (maxTicks : Nat := 14) (quick : Bool := false) : IO Unit :=
    waitForSettle cdp slowTicks maxTicks quick
  try
    -- Persist the Motion/WS telemetry probe across full page navigations
    cdp.addInitScript motionAndWsProbeInitJs
    applyWebOptions cdp opts
    applyWebBootstrap cdp startTarget (bootstrap?.getD {})
  catch e =>
    try cdp.close catch _ => pure ()
    throw e

  let ensureProbe : IO Unit := do
    -- Idempotent: the probe returns 'ALREADY' if `window.__flowshotTrace` exists
    let _ ← try cdp.evalString motionAndWsProbeInitJs catch _ => pure ""
    pure ()

  -- Storage is captured and restored on an empty page of the start origin, so the application never
  -- runs with half-restored data and holds no database open. Other schemes use the start page.
  let openStoragePage : IO Bool := do
    if startOriginStr.startsWith "http" then cdp.openBlankPage startOriginStr else pure false

  let reset : IO Unit := do
    let onBlank ← openStoragePage
    if !onBlank then
      cdp.navigate startTarget
      settle
    match ← baselineRef.get with
    | none =>
        let cookies ← try cdp.allCookies catch _ => pure #[]
        let j ← evalProbeJson cdp (captureOriginStorageJs startOriginStr)
        let part (k fallback : String) := ((j.getObjVal? k).toOption.map Json.compress).getD fallback
        baselineRef.set (some (part "ls" "{}", part "ss" "{}", part "idbs" "[]", cookies))
    | some (ls, ss, idbs, cookies) =>
        let _ ← cdp.evalString (restoreOriginStorageJs startOriginStr ls ss idbs)
        try cdp.restoreCookies cookies startHost catch _ => pure ()
    cdp.clearBuffers
    cdp.navigate startTarget
    settle
    ensureProbe

  let snapshot : IO DriverSnapshot := do
    let j ← evalProbeJson cdp domCollectJs
    let curUrl := (j.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD startTarget
    let title := probeStr j "title" |>.trimAscii.toString
    let httpStatus := probeNat j "status"
    let startOrigin := (parseHref startTarget startTarget).map (·.origin)
    let curOrigin := (parseHref curUrl curUrl).map (·.origin)
    let isCrossOrigin := match startOrigin, curOrigin with
      | some o1, some o2 => o1 != o2
      | _, _ => false
    let baseLocation := locationPatternOf curUrl
    let location := if isCrossOrigin then s!"external:{curOrigin.getD ""}{baseLocation}" else baseLocation
    let tree : List A11yNode :=
      match j.getObjVal? "tree" with
      | .ok tj => (parseA11yTree tj).toOption.getD []
      | .error _ => []
    let curCanon := canonicalNavHref curUrl curUrl
    let mut actions : Array Action := #[]
    let mut counts : Std.HashMap String Nat := {}
    let mut totals : Std.HashMap String Nat := {}
    if let .ok (.arr ctrls) := j.getObjVal? "controls" then
      for c in ctrls do
        totals := totals.alter (probeStr c "role" ++ ":" ++ probeStr c "name") fun n? => some (n?.getD 0 + 1)
    let mut queryGroupCounts : Std.HashMap String Nat := {}
    if let .ok (.arr ctrls) := j.getObjVal? "controls" then
      for c in ctrls do
        let kind := (c.getObjVal? "kind").bind Json.getStr? |>.toOption |>.getD "click"
        let role := (c.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "button"
        let name := (c.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
        let href := (c.getObjVal? "href").bind Json.getStr? |>.toOption |>.getD ""
        if kind == "navigate" then
          if let some parsed := parseHref href curUrl then
            let sameOrigin := match startOrigin with | some o => parsed.origin == o | none => true
            if sameOrigin then
              if let some navHref := canonicalNavHref href curUrl then
                if some navHref != curCanon then
                  let mut allowByQuery := true
                  if let some qk := navQueryGroupKey navHref curUrl then
                    let seenQ := queryGroupCounts.getD qk 0
                    if seenQ < 2 then
                      queryGroupCounts := queryGroupCounts.insert qk (seenQ + 1)
                    else
                      allowByQuery := false
                  if allowByQuery then
                    let lbl := if name.isEmpty then parsed.pathname else name
                    actions := actions.push { kind := "navigate", role := "link", name := lbl, target := navHref }
        else if !name.isEmpty then
          let (tgt, c') := disambiguateTarget (role ++ ":" ++ name) counts
          counts := c'
          let actKind :=
            if kind == "disclose" || kind == "submit_form" || kind == "bulk_click" then kind
            else "click"
          -- Controls that share a role and name are told apart by the heading above them
          let heading := probeStr c "context"
          let context := if totals.getD (role ++ ":" ++ name) 0 > 1 && !heading.isEmpty then some heading else none
          actions := actions.push { kind := actKind, role, name, target := tgt, context }
    if probeBool j "canScroll" then
      actions := actions.push { kind := "scroll_reveal", role := "page", name := "Scroll down the page", target := "page" }
    let consoleEntries ← cdp.drainConsole true
    let networkEntries ← cdp.drainNetwork true false
    let (motionSamples, wsEntries) ← harvestMotionAndWsProbeCdp cdp
    let errLines := consoleEntries.filterMap fun c =>
      let lv := c.level.toLower
      if lv == "pageerror" then some c.text else none
    pure {
      location, url := curUrl, title := if title.isEmpty then location else title,
      tree, actions := actions.toList, errors := errLines,
      consoleEntries, networkEntries := networkEntries ++ wsEntries, motionSamples, httpStatus,
      transparentControls := match (j.getObjVal? "transparent").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap (·.getStr?.toOption)
        | .error _ => []
      text := probeStr j "text"
      markup := probeStr j "markup"
    }

  let settleAfterClick : IO Unit := do
    IO.sleep 120
    settle 12 true
    ensureProbe

  let perform (action : Action) : IO Unit := do
    if action.kind == "navigate" then
      cdp.navigate action.target
      settle
      ensureProbe
    else if action.kind == "wait" then
      let ms := action.target.toNat?.getD (action.value.bind String.toNat? |>.getD 250)
      IO.sleep ms.toUInt32
    else if action.kind == "press" then
      cdp.pressKey action.target
      IO.sleep 80
    else if action.kind == "fill" then
      fillByTarget cdp action.target (action.value.getD "")
      IO.sleep 80
    else if action.kind == "hover" then
      cdp.hoverSelector action.target
      IO.sleep 80
    else if action.kind == "scroll" then
      let dir := if action.target.isEmpty then "down" else action.target
      let px := (action.value.getD "400").toNat?.getD 400
      cdp.scroll dir px
      IO.sleep 120
    else if action.kind == "submit_form" then
      let out ← evalActionWithRetry cdp (submitFormByTargetJs action.target seedFormJson)
      if out.startsWith "ERR:" then
        throw (IO.userError s!"submit_form failed for {action.target}: {out.trimAscii}")
      settleAfterClick
    else if action.kind == "scroll_reveal" then
      let _ ← cdp.evalString scrollRevealJs
      settleAfterClick
    else
      -- Stable semantic control lookup eliminates DOM-index ref-shift across reloads
      let out ← evalActionWithRetry cdp (clickByTargetJs action.target)
      if out.startsWith "ERR:" then
        throw (IO.userError s!"click failed for {action.target}: {out.trimAscii}")
      settleAfterClick

  let screenshot (filePath : System.FilePath) : IO Unit := do
    cdp.screenshot filePath

  let close : IO Unit := do
    -- flowshot-owned Chrome is always terminated here so no orphan processes can leak
    -- (persistent `--session` profiles keep cookies/storage on disk, so nothing is lost);
    -- `keepSessionOpen` only ever relaxed teardown for external `--cdp` browsers, which
    -- `CdpSession.close` never kills anyway.
    let _ := keepSessionOpen
    -- A profile that outlives the run must not keep the database copies.
    if (cdpUrl?.isSome || sessionName?.isSome) && (← baselineRef.get).any (·.2.2.1 != "[]") then
      if ← openStoragePage then
        let _ ← try cdp.evalString dropShadowDatabasesJs catch _ => pure ""
    try cdp.close catch _ => pure ()

  pure { platform, startTarget, reset, snapshot, perform, screenshot, close,
         viewportWidth := opts.viewportWidth, viewportHeight := opts.viewportHeight }

-- ============================================================================
-- 2. Native Anomaly Rune Desktop Driver (`--rune-bin`) in Pure Lean 4
-- ============================================================================

private def runeInteractiveRoles : List String :=
  ["button", "tab", "link", "checkbox", "radio", "switch", "menuitem", "combobox", "option", "treeitem", "disclosure"]

private def runeDisclosureRoles : List String :=
  ["tab", "switch", "menuitem", "combobox", "treeitem", "disclosure"]

private def jsonToFloat (j : Json) : Option Float :=
  match j with
  | .num n => some n.toFloat
  | _ => none

private def runeKeyGroupPrefix (key : String) : String :=
  let parts := key.splitOn "-"
  match parts with
  | a :: b :: _ :: _ => a ++ "-" ++ b ++ "-"
  | _ => ""

private def isRuneDisclosureKey (key label : String) : Bool :=
  let kl := key.toLower
  let ll := label.toLower
  (kl.splitOn "menu").length > 1 || (kl.splitOn "picker").length > 1 ||
  (kl.splitOn "dropdown").length > 1 || (kl.splitOn "tab-").length > 1 ||
  (kl.splitOn "toggle").length > 1 || (kl.splitOn "collapse").length > 1 ||
  (kl.splitOn "expand").length > 1 || (kl.splitOn "close").length > 1 ||
  (kl.splitOn "fold").length > 1 || ll.startsWith "collapse" || ll.startsWith "expand" ||
  ll.startsWith "close" || ll.startsWith "open "

private def flattenRuneElements (j : Json) : List Json :=
  let rec go (fuel : Nat) (node : Json) : List Json :=
    match fuel with
    | 0 => []
    | f + 1 =>
        let kids := match (node.getObjVal? "children").bind Json.getArr? with
          | .ok arr => arr.toList.flatMap (go f)
          | .error _ => []
        node :: kids
  match (j.getObjVal? "elements").bind Json.getArr? with
  | .ok arr => arr.toList.flatMap (go 24)
  | .error _ =>
      match j.getObjVal? "root" with
      | .ok r => go 24 r
      | .error _ => go 24 j

/-- Parse an Anomaly Rune `--tree` JSON snapshot into a canonical `DriverSnapshot`,
    filtering out off-viewport / zero-opacity elements that cannot be tapped,
    prioritizing disclosure controls (`combobox`, `tab`, `switch`, menus, accordions)
    before regular buttons and bulk sibling lists, and emitting explicit state markers. -/
def parseRuneTreeJson (raw : String) (sceneName : String) : Except String DriverSnapshot := do
  let j ← Json.parse raw
  let (vpW, vpH) : Float × Float :=
    match (j.getObjVal? "viewport").bind Json.getArr? with
    | .ok arr =>
        if h : arr.size >= 2 then
          ((jsonToFloat arr[0]).getD 1280.0, (jsonToFloat arr[1]).getD 800.0)
        else (1280.0, 800.0)
    | .error _ => (1280.0, 800.0)
  let elems := flattenRuneElements j
  -- Collect bounding rects of scroll containers by path prefix so children clipped outside
  -- an inner scroll viewport are not emitted as untappable actions.
  let mut scrollClips : Array (String × Float × Float × Float × Float) := #[]
  for el in elems do
    let p := (el.getObjVal? "path").bind Json.getStr? |>.toOption |>.getD ""
    let pl := p.toLower
    if !p.isEmpty && (pl.endsWith "scroll" || (pl.splitOn "-scroll").length > 1) then
      if let .ok arr := (el.getObjVal? "rect").bind Json.getArr? then
        if h : arr.size >= 4 then
          let sx := (jsonToFloat arr[0]).getD 0.0
          let sy := (jsonToFloat arr[1]).getD 0.0
          let sw := (jsonToFloat arr[2]).getD 0.0
          let sh := (jsonToFloat arr[3]).getD 0.0
          if sw > 1.0 && sh > 1.0 then
            scrollClips := scrollClips.push (p ++ "/", sx, sy, sw, sh)
  let mut treeNodes : Array A11yNode := #[]
  let mut actions : Array Action := #[]
  let mut counts : Std.HashMap String Nat := {}
  let mut prefixCounts : Std.HashMap String Nat := {}
  for el in elems do
    let inert := (el.getObjVal? "inert").bind Json.getBool? |>.toOption |>.getD false
    if inert then continue
    let opacity := (el.getObjVal? "opacity").toOption.bind jsonToFloat |>.getD 1.0
    let layerOpacity := (el.getObjVal? "layerOpacity").toOption.bind jsonToFloat |>.getD 1.0
    if opacity <= 0.01 || layerOpacity <= 0.01 then continue
    let elPath := (el.getObjVal? "path").bind Json.getStr? |>.toOption |>.getD ""
    let inViewport : Bool :=
      match (el.getObjVal? "rect").bind Json.getArr? with
      | .ok arr =>
          if h : arr.size >= 4 then
            let x := (jsonToFloat arr[0]).getD 0.0
            let y := (jsonToFloat arr[1]).getD 0.0
            let w := (jsonToFloat arr[2]).getD 0.0
            let hRect := (jsonToFloat arr[3]).getD 0.0
            let inRoot := w > 1.0 && hRect > 1.0 && x + w > 0.0 && y + hRect > 0.0 && x < vpW && y < vpH
            let inClips := scrollClips.all fun (pref, sx, sy, sw, sh) =>
              if elPath.startsWith pref then
                x + w > sx && y + hRect > sy && x < sx + sw && y < sy + sh
              else true
            inRoot && inClips
          else true
      | .error _ => true
    let role := (el.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "generic"
    let key := (el.getObjVal? "key").bind Json.getStr? |>.toOption |>.getD ""
    let label := (el.getObjVal? "label").bind Json.getStr? |>.toOption |>.getD ""
    let text := (el.getObjVal? "text").bind Json.getStr? |>.toOption |>.getD ""
    let disabled := (el.getObjVal? "disabled").bind Json.getBool? |>.toOption |>.getD false
    let hasExpandedAttr := (el.getObjVal? "expanded").isOk
    let isPressed := (el.getObjVal? "pressed").bind Json.getBool? |>.toOption |>.getD false
    let isSelected := (el.getObjVal? "selected").bind Json.getBool? |>.toOption |>.getD false
    let isChecked := (el.getObjVal? "checked").bind Json.getBool? |>.toOption |>.getD false
    let isExpanded := (el.getObjVal? "expanded").bind Json.getBool? |>.toOption |>.getD false
    let mut states : List String := []
    if isPressed then states := states ++ ["pressed"]
    if isSelected then states := states ++ ["selected", "sel:" ++ (key.take 28).toString]
    if isChecked then states := states ++ ["checked", "chk:" ++ (key.take 28).toString]
    if isExpanded then states := states ++ ["expanded", "exp:" ++ (key.take 28).toString]
    if disabled then states := states ++ ["disabled"]
    if (role == "menu" || role == "dialog" || role == "listbox" || role == "popover") && !key.isEmpty then
      states := states ++ ["ov:" ++ (key.take 28).toString]
    if inViewport then
      treeNodes := treeNodes.push (.node role none states [])
    if inViewport && !disabled && runeInteractiveRoles.contains role && !key.isEmpty then
      -- Skip already-selected tabs or external URL keys that cannot be tapped in headless Rune
      if role == "tab" && isSelected then continue
      if key.startsWith "http://" || key.startsWith "https://" then continue
      let displayName := if !label.isEmpty then label else if !text.isEmpty then text else key
      let (tgt, c') := disambiguateTarget key counts
      counts := c'
      let isDisc := runeDisclosureRoles.contains role || hasExpandedAttr || isRuneDisclosureKey key displayName
      let mut actKind := if isDisc then "disclose" else "click"
      if !isDisc then
        let pref := runeKeyGroupPrefix key
        if !pref.isEmpty then
          let seenP := prefixCounts.getD pref 0
          prefixCounts := prefixCounts.insert pref (seenP + 1)
          if seenP >= 2 then actKind := "bulk_click"
      actions := actions.push { kind := actKind, role, name := displayName, target := tgt }
  pure {
    location := sceneName, url := "rune://" ++ sceneName, title := sceneName,
    tree := treeNodes.toList, actions := actions.toList
  }

/-- Build an Anomaly Rune headless JSON script (`[{"t": 0.05, "type": "tap", "key": "..."}]`). -/
def buildRuneScriptJson (acts : List Action) : String × String :=
  let steps := acts.zipIdx.map fun (a, idx) =>
    let tHundredths := 5 + idx * 18
    let tNum : Lean.JsonNumber := { mantissa := Int.ofNat tHundredths, exponent := 2 }
    let key := (a.target.splitOn "#").headD a.target
    Json.mkObj [("t", Json.num tNum), ("type", toJson "tap"), ("key", toJson key)]
  let endHundredths := 25 + acts.length * 18
  let endSec := s!"{endHundredths / 100}.{if endHundredths % 100 < 10 then "0" else ""}{endHundredths % 100}"
  ((Json.arr steps.toArray).compress, endSec)

/-- Create a native Anomaly Rune desktop driver (`--rune-bin`) in pure Lean 4,
    passing `--tree OUT.json` and `--script FILE.json` via temporary files per Rune CLI contract.
    Supports single-scene exploration (`--scene board`) and multi-scene discovery (`--scene all`). -/
def createRuneDesktopDriver (runeBin sceneName : String) (theme : String := "dark")
    (size : String := "1280x800") : IO AppDriver := do
  let currentPathRef ← IO.mkRef ([] : List Action)
  let counterRef ← IO.mkRef (0 : Nat)
  let runStamp ← IO.monoMsNow
  let multiSceneMode := sceneName.isEmpty || sceneName == "all" || sceneName == "*"

  let listScenes : IO (List String) := do
    let (code, out, _) ← runCmd runeBin #["--list-scenes"]
    if code != 0 then pure []
    else pure ((out.splitOn "\n").filterMap fun l =>
      let t := l.trimAscii.toString
      if t.isEmpty || t.startsWith "rune:" then none else some t)

  let runRuneForScene (targetScene : String) (acts : List Action) (snapPath? : Option System.FilePath) : IO DriverSnapshot := do
    let seq ← counterRef.modifyGet fun n => (n, n + 1)
    let tmpDir := System.FilePath.mk s!"/tmp/flowshot-rune-{runStamp}-{seq}"
    IO.FS.createDirAll tmpDir
    let treePath := tmpDir / "tree.json"
    let scriptPath := tmpDir / "script.json"
    try
      let mut args : Array String := #["--scene", targetScene, "--theme", theme, "--size", size, "--settle", "--tree", treePath.toString]
      if !acts.isEmpty then
        let (scriptJson, atSec) := buildRuneScriptJson acts
        IO.FS.writeFile scriptPath scriptJson
        args := args ++ #["--script", scriptPath.toString, "--at", atSec]
      if let some sp := snapPath? then
        args := args ++ #["--snap", sp.toString]
      let (code, stdoutOut, err) ← runCmd runeBin args
      if code != 0 then
        throw (IO.userError s!"rune binary exited {code}: {err.trimAscii}")
      let rawTree ←
        if ← treePath.pathExists then IO.FS.readFile treePath
        else pure stdoutOut
      match parseRuneTreeJson rawTree targetScene with
      | .ok snap =>
          let stderrEntries : List ConsoleEntry :=
            (err.splitOn "\n").filterMap fun ln =>
              let t := ln.trimAscii.toString
              if t.isEmpty then none
              else
                let lv := if (t.toLower.splitOn "error").length > 1 then "error"
                  else if (t.toLower.splitOn "warn").length > 1 then "warn"
                  else "info"
                some { tMs := 0, level := lv, text := t, sourceUrl := "rune:stderr" }
          pure { snap with consoleEntries := stderrEntries }
      | .error e => throw (IO.userError e)
    finally
      try IO.FS.removeFile treePath catch _ => pure ()
      try IO.FS.removeFile scriptPath catch _ => pure ()
      try IO.FS.removeDir tmpDir catch _ => pure ()

  let runRune (acts : List Action) (snapPath? : Option System.FilePath) : IO DriverSnapshot := do
    if multiSceneMode then
      match acts with
      | [] =>
          let scenes ← listScenes
          let sceneActions := (scenes.take 40).map fun sc =>
            { kind := "navigate", role := "scene", name := sc, target := "scene:" ++ sc : Action }
          let sceneNodes := (scenes.take 40).map fun sc => A11yNode.node ("scene:" ++ sc) none [] []
          pure {
            location := "rune:/scenes", url := "rune://scenes", title := "Rune Scenes",
            tree := [.node "scenes" none [] sceneNodes], actions := sceneActions
          }
      | first :: rest =>
          let sc := if first.target.startsWith "scene:" then (first.target.drop 6).toString else first.name
          runRuneForScene sc rest snapPath?
    else
      runRuneForScene sceneName acts snapPath?

  pure {
    platform := "desktop"
    startTarget := if multiSceneMode then "all" else sceneName
    reset := currentPathRef.set []
    snapshot := do
      let p ← currentPathRef.get
      runRune p none
    perform := fun act => do
      let p ← currentPathRef.get
      currentPathRef.set (p ++ [act])
    screenshot := fun filePath => do
      let p ← currentPathRef.get
      if multiSceneMode && p.isEmpty then pure ()
      else
        let _ ← runRune p (some filePath)
        pure ()
    close := pure ()
    runPath := some fun replay act => do
      let next := replay ++ [act]
      currentPathRef.set next
      runRune next none
  }

-- ============================================================================
-- 3. Built-In Native macOS Accessibility Desktop Driver (`--platform desktop`)
-- ============================================================================

private def macOsAxSnapshotJxa (appName : String) : String :=
  let appJson := (toJson appName).compress
  "const se = Application('System Events');" ++
  s!"const appName = {appJson};" ++
  "const app = Application(appName); app.activate(); delay(0.2);" ++
  "const proc = se.processes.byName(appName);" ++
  "const win = proc.windows.length > 0 ? proc.windows[0] : null;" ++
  "const title = win ? String(win.name() || appName) : appName;" ++
  "const interactiveRoles = new Set(['AXButton','AXPopUpButton','AXMenuButton','AXDisclosureTriangle','AXCheckBox','AXRadioButton','AXTab','AXMenuItem','AXComboBox','AXOutlineRow']);" ++
  "const nodes = []; const ctrls = []; let count = 0;" ++
  "function walk(el, depth) {" ++
  "  if (!el || depth > 6 || count > 220) return null;" ++
  "  count++;" ++
  "  let role = 'AXUnknown', name = '', enabled = true, val = null;" ++
  "  try { role = String(el.role() || 'AXUnknown'); } catch(_) {}" ++
  "  try { name = String(el.title() || el.description() || el.name() || '').trim().slice(0, 60); } catch(_) {}" ++
  "  try { enabled = Boolean(el.enabled()); } catch(_) {}" ++
  "  try { val = el.value(); } catch(_) {}" ++
  "  const kids = [];" ++
  "  try { const ch = el.uiElements(); for (let i = 0; i < Math.min(ch.length, 40); i++) { const k = walk(ch[i], depth + 1); if (k) kids.push(k); } } catch(_) {}" ++
  "  const st = [];" ++
  "  if (!enabled) st.push('disabled');" ++
  "  if (role === 'AXCheckBox' || role === 'AXRadioButton' || role === 'AXDisclosureTriangle') { if (val === 1 || val === true) st.push(role === 'AXDisclosureTriangle' ? 'expanded' : 'checked'); }" ++
  "  if (enabled && interactiveRoles.has(role) && name) {" ++
  "    const isDisc = role === 'AXPopUpButton' || role === 'AXMenuButton' || role === 'AXDisclosureTriangle' || role === 'AXTab' || role === 'AXComboBox';" ++
  "    ctrls.push({ kind: isDisc ? 'disclose' : 'click', role: role.replace(/^AX/, '').toLowerCase(), name });" ++
  "  }" ++
  "  return { role: role.replace(/^AX/, '').toLowerCase(), states: st, children: kids };" ++
  "}" ++
  "const root = win ? walk(win, 0) : null;" ++
  "JSON.stringify({ title, tree: root ? [root] : [], controls: ctrls });"

private def macOsAxClickJxa (appName wantRole wantName : String) (wantOcc : Nat) : String :=
  let appJson := (toJson appName).compress
  let roleJson := (toJson wantRole).compress
  let nameJson := (toJson wantName).compress
  "const se = Application('System Events');" ++
  s!"const appName = {appJson}; const wantRole = {roleJson}; const wantName = {nameJson}; const wantOcc = {wantOcc};" ++
  "const proc = se.processes.byName(appName);" ++
  "const win = proc.windows.length > 0 ? proc.windows[0] : null;" ++
  "let seen = 0; let done = false;" ++
  "function walk(el, depth) {" ++
  "  if (!el || depth > 6 || done) return;" ++
  "  let role = '', name = '', enabled = true;" ++
  "  try { role = String(el.role() || '').replace(/^AX/, '').toLowerCase(); } catch(_) {}" ++
  "  try { name = String(el.title() || el.description() || el.name() || '').trim().slice(0, 60); } catch(_) {}" ++
  "  try { enabled = Boolean(el.enabled()); } catch(_) {}" ++
  "  if (enabled && role === wantRole && name === wantName) {" ++
  "    if (seen === wantOcc) { try { el.click(); } catch(_) { el.actions.byName('AXPress').perform(); } done = true; return; }" ++
  "    seen++;" ++
  "  }" ++
  "  try { const ch = el.uiElements(); for (let i = 0; i < Math.min(ch.length, 40); i++) walk(ch[i], depth + 1); } catch(_) {}" ++
  "}" ++
  "if (win) walk(win, 0);" ++
  "done ? 'OK' : 'ERR:not_found';"

/-- Built-in native macOS Desktop driver using System Events Accessibility (JXA `osascript`). -/
def createMacOsDesktopDriver (appName : String) : IO AppDriver := do
  let snapshot : IO DriverSnapshot := do
    let (code, out, err) ← runCmd "osascript" #["-l", "JavaScript", "-e", macOsAxSnapshotJxa appName]
    if code != 0 then
      throw (IO.userError s!"macOS Accessibility snapshot failed for `{appName}` (grant Accessibility permission or pass --rune-bin / --driver-cmd): {err.trimAscii}")
    let j ← match Json.parse out.trimAscii.toString with
      | .ok v => pure v
      | .error e => throw (IO.userError s!"macOS AX JSON parse error: {e}")
    let title := (j.getObjVal? "title").bind Json.getStr? |>.toOption |>.getD appName
    let tree := match j.getObjVal? "tree" with | .ok tj => (parseA11yTree tj).toOption.getD [] | .error _ => []
    let mut actions : Array Action := #[]
    let mut counts : Std.HashMap String Nat := {}
    if let .ok (.arr ctrls) := j.getObjVal? "controls" then
      for c in ctrls do
        let kind := (c.getObjVal? "kind").bind Json.getStr? |>.toOption |>.getD "click"
        let role := (c.getObjVal? "role").bind Json.getStr? |>.toOption |>.getD "button"
        let name := (c.getObjVal? "name").bind Json.getStr? |>.toOption |>.getD ""
        if !name.isEmpty then
          let (tgt, c') := disambiguateTarget (role ++ ":" ++ name) counts
          counts := c'
          actions := actions.push { kind, role, name, target := tgt }
    pure {
      location := "desktop:/" ++ (title.replace " " "-").toLower
      url := "macos://" ++ appName
      title, tree, actions := actions.toList
    }

  pure {
    platform := "desktop"
    startTarget := appName
    reset := do
      let _ ← runCmd "osascript" #["-l", "JavaScript", "-e", s!"Application({(toJson appName).compress}).activate();"]
      IO.sleep 250
    snapshot
    perform := fun act => do
      let (base, occIdx) := match act.target.splitOn "#" with | [b, nStr] => (b, nStr.toNat?.getD 0) | _ => (act.target, 0)
      let (wantRole, wantName) := match base.splitOn ":" with | r :: rest => (r, String.intercalate ":" rest) | [] => ("button", base)
      let (code, out, err) ← runCmd "osascript" #["-l", "JavaScript", "-e", macOsAxClickJxa appName wantRole wantName occIdx]
      if code != 0 || (out.splitOn "ERR:").length > 1 then
        throw (IO.userError s!"macOS AX click failed for {act.target}: {err.trimAscii} {out.trimAscii}")
      IO.sleep 200
    screenshot := fun filePath => do
      let _ ← runCmd "screencapture" #["-x", filePath.toString]
      pure ()
    close := pure ()
  }

-- ============================================================================
-- 4. Built-In Native Mobile Drivers (Official SDKs Only: adb + xcrun simctl)
-- ============================================================================

private def androidDisclosureRoles : List String :=
  ["switch", "checkbox", "toggle", "combobox", "tab"]

private def iosDisclosureRoles : List String :=
  ["switch", "checkbox", "radio", "radiobutton", "toggle", "tab", "combobox",
   "popupbutton", "menubutton", "disclosuretriangle", "picker", "menu", "menuitem", "option"]

private def iosFillRoles : List String :=
  ["textbox", "textfield", "textarea", "searchfield", "securetextfield", "textinput"]

private def mobileSlugOf (label : String) : String :=
  let clean := label.toLower.toList.filter fun c => c.isAlphanum || c == ' ' || c == '-'
  let parts := ((String.ofList clean).splitOn " ").filter (!·.isEmpty)
  if parts.isEmpty then "screen" else String.intercalate "-" (parts.take 5)

private def unescapeXml (s : String) : String :=
  let rec go : List Char → List Char
    | [] => []
    | '&' :: 'a' :: 'm' :: 'p' :: ';' :: rest => '&' :: go rest
    | '&' :: 'l' :: 't' :: ';' :: rest => '<' :: go rest
    | '&' :: 'g' :: 't' :: ';' :: rest => '>' :: go rest
    | '&' :: 'q' :: 'u' :: 'o' :: 't' :: ';' :: rest => '"' :: go rest
    | '&' :: 'a' :: 'p' :: 'o' :: 's' :: ';' :: rest => '\'' :: go rest
    | c :: rest => c :: go rest
  String.ofList (go s.toList)

private def skipXmlWs : List Char → List Char
  | c :: cs => if c.isWhitespace || c == '/' then skipXmlWs cs else c :: cs
  | [] => []

private def readXmlWhile (p : Char → Bool) : List Char → List Char × List Char
  | [] => ([], [])
  | c :: cs =>
      if p c then
        let (taken, rest) := readXmlWhile p cs
        (c :: taken, rest)
      else ([], c :: cs)

private partial def parseXmlAttrsAux : List Char → List (String × String)
  | cs =>
    let cs := skipXmlWs cs
    match cs with
    | [] => []
    | _ =>
      let (keyCs, rest1) := readXmlWhile (fun c => c != '=' && !c.isWhitespace) cs
      let rest2 := skipXmlWs rest1
      match rest2 with
      | '=' :: rest3 =>
          let rest4 := skipXmlWs rest3
          match rest4 with
          | q :: rest5 =>
              let (valCs, rest6) := readXmlWhile (fun c => c != q) rest5
              let rest7 := match rest6 with | _ :: r => r | [] => []
              let key := String.ofList keyCs
              if key.isEmpty then parseXmlAttrsAux rest7
              else (key, unescapeXml (String.ofList valCs)) :: parseXmlAttrsAux rest7
          | [] => []
      | _ => parseXmlAttrsAux rest1

private def parseXmlAttrs (s : String) : List (String × String) :=
  parseXmlAttrsAux s.toList

private def tagBodyOf (s : String) : String :=
  let rec go : List Char → List Char
    | [] => []
    | '>' :: _ => []
    | c :: cs => c :: go cs
  String.ofList (go s.toList)

private def extractNodeTagBodies (rawXml : String) : List String :=
  match rawXml.splitOn "<node" with
  | _ :: rest => rest.map tagBodyOf
  | [] => []

private def extractDigitRuns (s : String) : List String :=
  let rec go (cs : List Char) (cur : List Char) (acc : List String) : List String :=
    match cs with
    | [] => if cur.isEmpty then acc else acc ++ [String.ofList cur.reverse]
    | c :: rest =>
        if c.isDigit then go rest (c :: cur) acc
        else if cur.isEmpty then go rest [] acc
        else go rest [] (acc ++ [String.ofList cur.reverse])
  go s.toList [] []

private def parseBoundsCenter (s : String) : Option (Nat × Nat) :=
  match (extractDigitRuns s).filterMap String.toNat? with
  | [x1, y1, x2, y2] => some ((x1 + x2) / 2, (y1 + y2) / 2)
  | _ => none

private def androidRoleOf (cls : String) (clickable : Bool) : String :=
  let l := cls.toLower
  if (l.splitOn "switch").length > 1 then "switch"
  else if (l.splitOn "checkbox").length > 1 || (l.splitOn "checkedtextview").length > 1 then "checkbox"
  else if (l.splitOn "radiobutton").length > 1 then "radio"
  else if (l.splitOn "togglebutton").length > 1 then "toggle"
  else if (l.splitOn "spinner").length > 1 then "combobox"
  else if (l.splitOn "tabwidget").length > 1 || (l.splitOn "tablayout").length > 1 then "tab"
  else if (l.splitOn "edittext").length > 1 || (l.splitOn "textinput").length > 1 ||
          (l.splitOn "autocompletetextview").length > 1 then "textbox"
  else if (l.splitOn "imagebutton").length > 1 || (l.splitOn "button").length > 1 then "button"
  else if (l.splitOn "textview").length > 1 then "text"
  else if (l.splitOn "imageview").length > 1 then "img"
  else if (l.splitOn "seekbar").length > 1 then "slider"
  else if (l.splitOn "recyclerview").length > 1 || (l.splitOn "listview").length > 1 ||
          (l.splitOn "scrollview").length > 1 then "list"
  else if (l.splitOn "layout").length > 1 || (l.splitOn "viewgroup").length > 1 then "group"
  else if clickable then "button"
  else "generic"

/-- Parse Android `uiautomator dump` XML into a canonical `DriverSnapshot` plus a map from
    stable semantic target `(role:key#occ)` to screen-center tap coordinates `(cx, cy)`. -/
def parseAndroidUiAutomatorXml (rawXml : String) (pkgId : String) :
    Except String (DriverSnapshot × List (String × (Nat × Nat))) := do
  if (rawXml.splitOn "<hierarchy").length <= 1 then
    throw "Android UI hierarchy XML missing <hierarchy> element"
  let mut treeNodes : Array A11yNode := #[]
  let mut actions : Array Action := #[]
  let mut coords : Array (String × (Nat × Nat)) := #[]
  let mut counts : Std.HashMap String Nat := {}
  let mut headingTexts : Array String := #[]
  let mut scrollableAny := false

  for body in extractNodeTagBodies rawXml do
    let attrs := parseXmlAttrs body
    let get (k : String) : String := (attrs.lookup k).getD ""
    let cls := get "class"
    let text := (get "text").trimAscii.toString
    let desc := (get "content-desc").trimAscii.toString
    let rid := (get "resource-id").trimAscii.toString
    let enabled := (attrs.lookup "enabled") != some "false"
    let clickable := (attrs.lookup "clickable") == some "true"
    let checked := (attrs.lookup "checked") == some "true"
    let selected := (attrs.lookup "selected") == some "true"
    if (attrs.lookup "scrollable") == some "true" then scrollableAny := true
    let role := androidRoleOf cls clickable
    let label := if !desc.isEmpty then desc else if !text.isEmpty then text else rid
    if role == "text" && !text.isEmpty && headingTexts.size < 3 then
      headingTexts := headingTexts.push (text.take 40).toString

    let mut states : List String := []
    if !enabled then states := states ++ ["disabled"]
    if checked then states := states ++ ["checked"]
    if selected then states := states ++ ["selected"]
    if role == "textbox" && !text.isEmpty then states := states ++ ["nonempty"]
    if role == "text" && !label.isEmpty then
      states := states ++ ["txt:" ++ (label.take 32).toString.toLower]
    if (role == "button" || role == "switch" || role == "checkbox" || role == "radio" ||
        role == "toggle" || role == "tab" || role == "combobox" || role == "textbox") &&
        !label.isEmpty then
      states := states ++ ["lbl:" ++ (label.take 24).toString.toLower]
    treeNodes := treeNodes.push (.node role none states [])

    if enabled && (clickable || role == "textbox") && !label.isEmpty then
      let stableKey := if !rid.isEmpty then rid else label
      let (tgt, c') := disambiguateTarget (role ++ ":" ++ stableKey) counts
      counts := c'
      let kind :=
        if androidDisclosureRoles.contains role then "disclose"
        else if role == "textbox" then "fill"
        else "click"
      actions := actions.push { kind, role, name := label, target := tgt }
      if let some b := attrs.lookup "bounds" then
        if let some center := parseBoundsCenter b then
          coords := coords.push (tgt, center)

  if scrollableAny then
    actions := actions.push { kind := "bulk_click", role := "scroll", name := "Scroll down", target := "scroll:down" }

  let screenLabel := headingTexts.toList.headD pkgId
  let slug := mobileSlugOf screenLabel
  let snap : DriverSnapshot := {
    location := s!"mobile:/{pkgId}/{slug}"
    url := s!"mobile://{pkgId}/{slug}"
    title := screenLabel
    tree := [.node "screen" none [] treeNodes.toList]
    actions := actions.toList
  }
  pure (snap, coords.toList)

/-- Parsing Android UI hierarchy XML is purely deterministic. -/
theorem parseAndroidUiAutomatorXml_deterministic (rawXml pkgId : String) :
    parseAndroidUiAutomatorXml rawXml pkgId = parseAndroidUiAutomatorXml rawXml pkgId := rfl

private def iosActionKindOf (role : String) (states : List String) : String :=
  if iosDisclosureRoles.contains role || states.contains "expanded" then "disclose"
  else if iosFillRoles.contains role then "fill"
  else "click"

private partial def treeHasScrollable : A11yNode → Bool
  | .node role _ _ children =>
      role == "scrollarea" || role == "scrollview" || role == "scrollbar" ||
      children.any treeHasScrollable

/-- Parse macOS Simulator Accessibility JSON (`title`, `tree`, `controls`) into a canonical
    `DriverSnapshot`, preserving control state flags and ranking disclosure/fill/click actions. -/
def parseIosSimulatorAxJson (rawJson : String) (bundleId : String) : Except String DriverSnapshot := do
  let j ← Json.parse rawJson
  if let some e := ((j.getObjVal? "error").bind Json.getStr?).toOption then
    throw s!"Simulator accessibility error: {e}"
  let rawTitle := ((j.getObjVal? "title").bind Json.getStr?).toOption.getD bundleId
  let title :=
    let t := rawTitle.trimAscii.toString
    if t.isEmpty then bundleId else t
  let tree : List A11yNode :=
    match j.getObjVal? "tree" with
    | .ok tj => (parseA11yTree tj).toOption.getD []
    | .error _ => []
  let mut actions : Array Action := #[]
  let mut counts : Std.HashMap String Nat := {}
  if let .ok (.arr ctrls) := j.getObjVal? "controls" then
    for c in ctrls do
      let role := (((c.getObjVal? "role").bind Json.getStr?).toOption.getD "button")
        |>.trimAscii.toString.toLower
      let name := ((((c.getObjVal? "name").bind Json.getStr?).toOption
        |>.orElse (fun _ => ((c.getObjVal? "title").bind Json.getStr?).toOption)
        |>.orElse (fun _ => ((c.getObjVal? "label").bind Json.getStr?).toOption)
        |>.getD "")).trimAscii.toString
      let explicitStates : List String :=
        match (c.getObjVal? "states").bind Json.getArr? with
        | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
        | .error _ => []
      let flag (k : String) : Bool := ((c.getObjVal? k).bind Json.getBool?).toOption.getD false
      let enabled := ((c.getObjVal? "enabled").bind Json.getBool?).toOption.getD true
      let mut states := explicitStates
      if flag "checked" then states := states ++ ["checked"]
      if flag "selected" then states := states ++ ["selected"]
      if flag "expanded" then states := states ++ ["expanded"]
      if flag "disabled" || !enabled then states := states ++ ["disabled"]
      if !name.isEmpty && !(states.contains "disabled") then
        let (tgt, c') := disambiguateTarget (role ++ ":" ++ name) counts
        counts := c'
        actions := actions.push {
          kind := iosActionKindOf role states, role, name, target := tgt
        }
  if tree.any treeHasScrollable then
    actions := actions.push { kind := "bulk_click", role := "scroll", name := "Scroll down", target := "scroll:down" }
  let slug := mobileSlugOf title
  pure {
    location := s!"mobile:/{bundleId}/{slug}"
    url := s!"mobile://{bundleId}/{slug}"
    title
    tree := if tree.isEmpty then [.node "screen" none [] []] else tree
    actions := actions.toList
  }

private def parseAdbDevices (raw : String) : List (String × String) :=
  (raw.splitOn "\n").filterMap fun line =>
    let t := line.trimAscii.toString
    if t.isEmpty || t.startsWith "List of devices" || t.startsWith "*" then none
    else
      let toks := ((t.splitOn "\t").flatMap (·.splitOn " ")).filter (!·.isEmpty)
      match toks with
      | serial :: state :: _ => some (serial, state)
      | _ => none

private def sanitizeAdbInputText (s : String) : String :=
  String.join ((s.toList.map fun c =>
    if c.isWhitespace then "%s"
    else if c.isAlphanum || c == '@' || c == '.' || c == '_' || c == '-' ||
            c == '+' || c == ':' || c == '/' || c == ',' then String.singleton c
    else ""))

/-- Native Android explorer driver (`--platform android|mobile`) using only Google's
    official Android SDK `adb` + `uiautomator`. -/
def createAndroidAdbDriver (pkgId : String) (androidSerial? : Option String := none) : IO AppDriver := do
  -- `adb shell` concatenates arguments through the device shell, so reject non-identifier package names.
  if !Flowshot.Runtime.NativeRecorder.isValidDeviceId pkgId then
    throw (IO.userError s!"Invalid Android package ID: `{pkgId}`")
  let cleanSerial? := androidSerial?.map (fun s => s.trimAscii.toString) |>.filter (!·.isEmpty)
  if let some s := cleanSerial? then
    if !Flowshot.Runtime.NativeRecorder.isValidDeviceId s then
      throw (IO.userError s!"Invalid Android serial: `{s}` (expected [A-Za-z0-9._:-], no leading '-')")
  let (code, devOut, devErr) ←
    try runCmd "adb" #["devices"]
    catch err =>
      throw (IO.userError s!"Android SDK `adb` not found — install Android platform-tools and ensure `adb` is on PATH: {err}")
  if code != 0 then
    throw (IO.userError s!"`adb devices` failed ({code}): {devErr.trimAscii}")
  let devices := parseAdbDevices devOut
  let activeSerial ← match cleanSerial? with
    | some s =>
        match devices.find? (fun p => p.1 == s) with
        | some (_, st) =>
            if st == "device" then pure s
            else throw (IO.userError s!"Android device `{s}` is connected but not ready (state: {st}).")
        | none =>
            throw (IO.userError s!"Android device/emulator `{s}` not found in `adb devices` — start an emulator or pass --android-serial <serial>.")
    | none =>
        match devices.find? (fun p => p.2 == "device") with
        | some (serial, _) => pure serial
        | none =>
            throw (IO.userError "No Android emulator/device connected — start an Android Emulator (`emulator -avd <name>`) or connect a device (`adb devices`), or use --driver-cmd for a custom driver.")
  let serialArgs : Array String := #["-s", activeSerial]
  let runAd (args : Array String) : IO (UInt32 × String × String) := do
    try runCmd "adb" (serialArgs ++ args)
    catch err =>
      throw (IO.userError s!"Android SDK `adb` failed — install platform-tools and ensure `adb` is on PATH: {err}")
  let coordsRef ← IO.mkRef ([] : List (String × (Nat × Nat)))

  let snapshot : IO DriverSnapshot := do
    let (code, out, _) ← runAd #["exec-out", "uiautomator", "dump", "/dev/tty"]
    let raw ←
      if code == 0 && (out.splitOn "<hierarchy").length > 1 then pure out
      else
        let (c1, _, e1) ← runAd #["shell", "uiautomator", "dump", "/sdcard/flowshot_ui.xml"]
        if c1 != 0 then
          throw (IO.userError s!"Android `uiautomator dump` failed ({c1}): {e1.trimAscii}")
        let (c2, out2, e2) ← runAd #["exec-out", "cat", "/sdcard/flowshot_ui.xml"]
        let _ ← runAd #["shell", "rm", "-f", "/sdcard/flowshot_ui.xml"]
        if c2 != 0 then
          throw (IO.userError s!"Android UI XML read failed ({c2}): {e2.trimAscii}")
        pure out2
    match parseAndroidUiAutomatorXml raw pkgId with
    | .ok (snap, coords) =>
        coordsRef.set coords
        pure snap
    | .error e => throw (IO.userError s!"Android UI hierarchy parse error: {e}")

  pure {
    platform := "android"
    startTarget := pkgId
    viewportWidth := 1080
    viewportHeight := 2400
    reset := do
      let _ ← runAd #["shell", "am", "force-stop", pkgId]
      let (code, _, err) ← runAd #["shell", "monkey", "-p", pkgId, "-c", "android.intent.category.LAUNCHER", "1"]
      if code != 0 then
        throw (IO.userError s!"Android launch `{pkgId}` failed ({code}): {err.trimAscii}")
      IO.sleep 900
    snapshot
    perform := fun act => do
      if act.target == "scroll:down" then
        let (code, _, err) ← runAd #["shell", "input", "swipe", "500", "1400", "500", "500", "300"]
        if code != 0 then throw (IO.userError s!"Android scroll failed: {err.trimAscii}")
        IO.sleep 400
      else
        -- Refresh snapshot so coordinates resolve against the live screen.
        let _ ← snapshot
        let coords ← coordsRef.get
        let (cx, cy) ← match coords.lookup act.target with
          | some c => pure c
          | none => throw (IO.userError s!"Android control not found on current screen: {act.target}")
        if act.kind == "fill" then
          let (c1, _, e1) ← runAd #["shell", "input", "tap", toString cx, toString cy]
          if c1 != 0 then throw (IO.userError s!"Android tap failed: {e1.trimAscii}")
          let text := sanitizeAdbInputText (act.value.getD "qa@example.test")
          let (c2, _, e2) ← runAd #["shell", "input", "text", text]
          if c2 != 0 then throw (IO.userError s!"Android input text failed: {e2.trimAscii}")
        else
          let (code, _, err) ← runAd #["shell", "input", "tap", toString cx, toString cy]
          if code != 0 then throw (IO.userError s!"Android tap failed: {err.trimAscii}")
        IO.sleep 450
    screenshot := fun filePath => do
      if let some parent := filePath.parent then IO.FS.createDirAll parent
      let remote := "/sdcard/flowshot_shot.png"
      let (c1, _, e1) ← runAd #["shell", "screencap", "-p", remote]
      if c1 != 0 then throw (IO.userError s!"Android screencap failed: {e1.trimAscii}")
      let (c2, _, e2) ← runAd #["pull", remote, filePath.toString]
      let _ ← runAd #["shell", "rm", "-f", remote]
      if c2 != 0 then throw (IO.userError s!"Android screenshot pull failed: {e2.trimAscii}")
    close := pure ()
  }

/-- Booted devices as (UDID, name) from `simctl list devices booted`. -/
def parseBootedSimulators (listing : String) : List (String × String) :=
  (listing.splitOn "\n").filterMap fun line =>
    match line.splitOn " (Booted)" with
    | before :: _ :: _ =>
        match before.splitOn " (" |>.reverse with
        | udid :: nameParts =>
            some ((udid.splitOn ")").headD "", (String.intercalate " (" nameParts.reverse).trimAscii.toString)
        | [] => none
    | _ => none

/-- Find the Simulator window of one device. Its title is the device's name, with or without the iOS
    version after a dash, so `iPhone 17 Pro` must not pick the window of `iPhone 17 Pro Max`. -/
private def iosPickWindowJs (deviceName : String) : String :=
  s!"const wantDevice = {(toJson deviceName).compress};" ++
  "const wins = []; for (let i = 0; i < proc.windows.length; i++) wins.push(proc.windows[i]);" ++
  "const win = wins.find(w => { let t = ''; try { t = String(w.name() || ''); } catch(_) {}" ++
  " return t === wantDevice || (t.startsWith(wantDevice) && /^\\s*[-\u2013\u2014]/.test(t.slice(wantDevice.length))); }) || null;"

private def iosSimAxSnapshotJxa (deviceName : String) : String :=
  "(function(){" ++
  "const se = Application('System Events');" ++
  "const proc = se.processes.byName('Simulator');" ++
  "if (!proc.exists()) return JSON.stringify({ error: 'Simulator is not running' });" ++
  iosPickWindowJs deviceName ++
  "if (!win) return JSON.stringify({ error: 'Simulator has no open window for ' + wantDevice });" ++
  "const title = String(win.name() || 'Simulator');" ++
  "const interactiveRoles = new Set(['AXButton','AXPopUpButton','AXMenuButton','AXDisclosureTriangle','AXCheckBox','AXRadioButton','AXTab','AXMenuItem','AXComboBox','AXTextField','AXTextArea','AXSearchField','AXSwitch','AXSlider','AXLink']);" ++
  "const ctrls = []; let count = 0;" ++
  "function walk(el, depth) {" ++
  "  if (!el || depth > 8 || count > 240) return null;" ++
  "  count++;" ++
  "  let role = 'AXUnknown', name = '', enabled = true, val = null, selected = false;" ++
  "  try { role = String(el.role() || 'AXUnknown'); } catch(_) {}" ++
  "  try { name = String(el.title() || el.description() || el.name() || '').trim().slice(0, 60); } catch(_) {}" ++
  "  try { enabled = Boolean(el.enabled()); } catch(_) {}" ++
  "  try { val = el.value(); } catch(_) {}" ++
  "  try { selected = Boolean(el.selected()); } catch(_) {}" ++
  "  const kids = [];" ++
  "  try { const ch = el.uiElements(); for (let i = 0; i < Math.min(ch.length, 60); i++) { const k = walk(ch[i], depth + 1); if (k) kids.push(k); } } catch(_) {}" ++
  "  const st = [];" ++
  "  if (!enabled) st.push('disabled');" ++
  "  if (role === 'AXCheckBox' || role === 'AXRadioButton') { if (val === 1 || val === true || String(val) === '1') st.push('checked'); }" ++
  "  if (role === 'AXDisclosureTriangle' || role === 'AXSwitch') { if (val === 1 || val === true || String(val) === '1') st.push(role === 'AXDisclosureTriangle' ? 'expanded' : 'checked'); }" ++
  "  if (selected) st.push('selected');" ++
  "  const normRole = role.replace(/^AX/, '').toLowerCase();" ++
  "  if (enabled && interactiveRoles.has(role) && name) {" ++
  "    ctrls.push({ role: normRole, name, states: st });" ++
  "  }" ++
  "  return { role: normRole, states: st, children: kids };" ++
  "}" ++
  "const root = walk(win, 0);" ++
  "return JSON.stringify({ title, tree: root ? [root] : [], controls: ctrls });" ++
  "})()"

private def iosSimAxPerformJxa (deviceName kind role name : String) (occ : Nat) (value : String) : String :=
  let kindJson := (toJson kind).compress
  let roleJson := (toJson role).compress
  let nameJson := (toJson name).compress
  let valJson := (toJson value).compress
  "(function(){" ++
  "const se = Application('System Events');" ++
  "const proc = se.processes.byName('Simulator');" ++
  "if (!proc.exists()) return 'ERR:simulator_not_running';" ++
  iosPickWindowJs deviceName ++
  "if (!win) return 'ERR:no_window';" ++
  s!"const wantKind = {kindJson}; const wantRole = {roleJson}; const wantName = {nameJson}; const wantOcc = {occ}; const wantValue = {valJson};" ++
  "if (wantKind === 'scroll') {" ++
  "  try { win.actions.byName('AXScrollDown').perform(); return 'OK'; } catch(_) {}" ++
  "  try { se.keyCode(125); return 'OK'; } catch(_) {}" ++
  "  return 'ERR:scroll_failed';" ++
  "}" ++
  "let seen = 0; let done = false; let result = 'ERR:not_found';" ++
  "function walk(el, depth) {" ++
  "  if (!el || depth > 8 || done) return;" ++
  "  let role = '', name = '';" ++
  "  try { role = String(el.role() || '').replace(/^AX/, '').toLowerCase(); } catch(_) {}" ++
  "  try { name = String(el.title() || el.description() || el.name() || '').trim().slice(0, 60); } catch(_) {}" ++
  "  if (role === wantRole && name === wantName) {" ++
  "    if (seen === wantOcc) {" ++
  "      try {" ++
  "        if (wantKind === 'fill') { el.value = wantValue; } else { try { el.click(); } catch(_) { el.actions.byName('AXPress').perform(); } }" ++
  "        result = 'OK';" ++
  "      } catch(err) { result = 'ERR:' + String(err); }" ++
  "      done = true; return;" ++
  "    }" ++
  "    seen++;" ++
  "  }" ++
  "  try { const ch = el.uiElements(); for (let i = 0; i < Math.min(ch.length, 60); i++) walk(ch[i], depth + 1); } catch(_) {}" ++
  "}" ++
  "walk(win, 0);" ++
  "return result;" ++
  "})()"

/-- Native iOS Simulator explorer driver (`--platform ios|mobile`) using only Apple's
    official `xcrun simctl` plus macOS `System Events` Accessibility on `Simulator`. -/
def createIosSimctlDriver (bundleId : String) (iosUdid? : Option String := none) : IO AppDriver := do
  let wanted := (iosUdid?.getD "booted").trimAscii.toString
  let udid := wanted
  if !Flowshot.Runtime.NativeRecorder.isValidDeviceId udid then
    throw (IO.userError s!"Invalid iOS Simulator UDID: `{udid}`")
  let (code, out, err) ←
    try runCmd "xcrun" #["simctl", "list", "devices", "booted"]
    catch e =>
      throw (IO.userError s!"Apple `xcrun simctl` not found — install Xcode / Command Line Tools and ensure `xcrun` is on PATH: {e}")
  if code != 0 then
    throw (IO.userError s!"`xcrun simctl list devices booted` failed ({code}): {err.trimAscii}")
  if udid == "booted" then
    if (out.splitOn "Booted").length <= 1 then
      throw (IO.userError "No iOS Simulator is booted — boot one in Xcode or run `xcrun simctl boot <device>`, or pass --ios-udid <udid>, or use --driver-cmd for a custom XCUITest driver.")
  else
    if (out.splitOn udid).length <= 1 then
      throw (IO.userError s!"iOS Simulator `{udid}` is not booted — run `xcrun simctl boot {udid}`, or use --driver-cmd for a custom XCUITest driver.")
  let booted := parseBootedSimulators out
  let (udid, deviceName) ← match booted.filter (fun d => wanted == "booted" || d.1 == wanted) with
    | [d] => pure d
    | [] => throw (IO.userError s!"Could not read the name of iOS Simulator `{wanted}` from `xcrun simctl list devices booted`")
    | many =>
        let listed := String.intercalate ", " (many.map fun d => s!"{d.2} ({d.1})")
        throw (IO.userError s!"{many.length} iOS Simulators are booted, so pass --ios-udid to choose one: {listed}")

  let snapshot : IO DriverSnapshot := do
    let (code, out, err) ←
      try runCmd "osascript" #["-l", "JavaScript", "-e", iosSimAxSnapshotJxa deviceName]
      catch e =>
        throw (IO.userError s!"macOS Accessibility snapshot failed — grant Accessibility permission to your terminal in System Settings > Privacy & Security > Accessibility, or use --driver-cmd for a custom XCUITest driver: {e}")
    if code != 0 then
      throw (IO.userError s!"macOS Accessibility snapshot failed for Simulator (grant Accessibility permission in System Settings > Privacy & Security > Accessibility, or pass --driver-cmd for a custom XCUITest driver): {err.trimAscii}")
    match parseIosSimulatorAxJson out.trimAscii.toString bundleId with
    | .ok snap => pure snap
    | .error e => throw (IO.userError s!"iOS Simulator accessibility parse error: {e}")

  pure {
    platform := "ios"
    startTarget := bundleId
    viewportWidth := 402
    viewportHeight := 874
    reset := do
      let _ ← runCmd "xcrun" #["simctl", "terminate", udid, bundleId]
      let (code, _, err) ← runCmd "xcrun" #["simctl", "launch", udid, bundleId]
      if code != 0 then
        throw (IO.userError s!"iOS Simulator launch `{bundleId}` failed ({code}): {err.trimAscii}")
      IO.sleep 900
    snapshot
    perform := fun act => do
      let (wantKind, wantRole, wantName, occ) :=
        if act.target == "scroll:down" then ("scroll", "", "", 0)
        else
          let (base, occIdx) := match act.target.splitOn "#" with
            | [b, nStr] => (b, nStr.toNat?.getD 0)
            | _ => (act.target, 0)
          let (r, n) := match base.splitOn ":" with
            | r :: rest => (r, String.intercalate ":" rest)
            | [] => ("button", base)
          ((if act.kind == "fill" then "fill" else "click"), r, n, occIdx)
      let script := iosSimAxPerformJxa deviceName wantKind wantRole wantName occ (act.value.getD "qa@example.test")
      let (code, out, err) ← runCmd "osascript" #["-l", "JavaScript", "-e", script]
      let res := out.trimAscii.toString
      if code != 0 || (res.splitOn "ERR:").length > 1 || res != "OK" then
        throw (IO.userError s!"iOS Simulator action `{act.target}` failed: {if res.isEmpty then err.trimAscii else res}")
      IO.sleep 450
    screenshot := fun filePath => do
      if let some parent := filePath.parent then IO.FS.createDirAll parent
      let (code, _, err) ← runCmd "xcrun" #["simctl", "io", udid, "screenshot", filePath.toString]
      if code != 0 then
        throw (IO.userError s!"iOS Simulator screenshot failed ({code}): {err.trimAscii}")
    close := pure ()
  }

/-- Unified native mobile driver dispatcher: picks `adb` for Android, `xcrun simctl` for iOS,
    and auto-detects a booted iOS Simulator (preferred) or attached Android device for `mobile`. -/
def createNativeMobileDriver (bundleId : String) (platform : String := "mobile")
    (iosUdid? : Option String := none) (androidSerial? : Option String := none) : IO AppDriver := do
  if platform == "android" || (platform != "ios" && androidSerial?.isSome && iosUdid?.isNone) then
    createAndroidAdbDriver bundleId androidSerial?
  else if platform == "ios" || iosUdid?.isSome then
    createIosSimctlDriver bundleId iosUdid?
  else if platform == "mobile" then
    let iosBooted ← try
        let (code, out, _) ← runCmd "xcrun" #["simctl", "list", "devices", "booted"]
        pure (code == 0 && (out.splitOn "Booted").length > 1)
      catch _ => pure false
    if iosBooted then
      createIosSimctlDriver bundleId none
    else
      let androidReady ← try
          let (code, out, _) ← runCmd "adb" #["devices"]
          pure (code == 0 && (parseAdbDevices out).any (fun p => p.2 == "device"))
        catch _ => pure false
      if androidReady then
        createAndroidAdbDriver bundleId none
      else
        throw (IO.userError "No mobile device found — boot an iOS Simulator (`xcrun simctl boot <device>`) or start an Android Emulator (`adb devices`), or pass --platform ios|android with --ios-udid / --android-serial, or use --driver-cmd for a custom XCUITest driver.")
  else
    throw (IO.userError s!"Unsupported mobile platform: `{platform}` (use mobile, ios, or android)")

-- ============================================================================
-- 5. External `--driver-cmd` JSON Stdio Bridge (Custom Native Drivers)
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
