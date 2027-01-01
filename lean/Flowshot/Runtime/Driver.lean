import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Trace
import Flowshot.UrlPattern
import Flowshot.Inventory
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
  "const isVis=(el)=>{if(!(el instanceof Element))return false;" ++
  "if(el.closest('[inert],[aria-hidden=\"true\"],dialog:not([open])'))return false;" ++
  "const csEl=getComputedStyle(el);if(csEl.pointerEvents==='none')return false;" ++
  "const r=el.getBoundingClientRect();if(r.width<=1||r.height<=1)return false;" ++
  "const inVp=r.bottom>0&&r.top<innerHeight&&r.right>0&&r.left<innerWidth;" ++
  "let a=el;while(a&&a instanceof Element){const s=getComputedStyle(a);" ++
  "if(s.display==='none'||s.visibility==='hidden')return false;" ++
  "if(parseFloat(s.opacity||'1')===0){" ++
  "const tl=s.animationTimeline||'auto';const hasScrollTl=(tl!=='auto'&&tl!=='none');" ++
  "if(inVp&&!hasScrollTl)return false;}" ++
  "a=a.parentElement;}" ++
  "return true;};" ++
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
  "const buildTree=(el,depth)=>{if(!el||depth>14)return null;" ++
  "if(el instanceof Element&&!isVis(el))return null;" ++
  "const role=roleOf(el);const kids=[];" ++
  "if(role!=='graphics-document'){for(const c of el.children){const k=buildTree(c,depth+1);if(k)kids.push(k);}}" ++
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
  "els.forEach((el)=>{if(!isVis(el))return;if(activeScope&&!activeScope.contains(el))return;if(!unocc(el))return;" ++
  "const dis=el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true'||!!el.disabled;if(dis)return;" ++
  "const tag=el.tagName.toLowerCase();const role=roleOf(el);const href=el.getAttribute('href')||'';" ++
  "if(role==='separator'||role==='presentation'||role==='none'||role==='scrollbar'||role==='slider'||role==='region'||role==='tabpanel')return;" ++
  "if(el instanceof HTMLInputElement&&el.type==='radio'&&el.checked)return;" ++
  "if(role==='radio'&&el.getAttribute('aria-checked')==='true')return;" ++
  "if(role==='tab'&&el.getAttribute('aria-selected')==='true')return;" ++
  "if(el.getAttribute('aria-pressed')==='true'){const grp=el.closest('[role=\"group\"]');if(grp&&grp.querySelector('[aria-pressed=\"false\"]'))return;}" ++
  "const name=nameOf(el);" ++
  "if(tag==='a'&&href){ctrls.push({kind:'navigate',role:'link',name,href});}" ++
  "else if(name){" ++
  "let kind='click';" ++
  "if(isDisclose(el,role,name)){kind='disclose';}" ++
  "else if(role==='button'){" ++
  "const grp=el.closest('[role=\"region\"],section,nav,ul')||el.parentElement;" ++
  "if(grp){const sibs=[...grp.querySelectorAll('button,[role=\"button\"]')].filter(s=>isVis(s)&&!isDisclose(s,roleOf(s),nameOf(s)));" ++
  "if(sibs.length>=5){const cur=bulkMap.get(grp)||0;bulkMap.set(grp,cur+1);if(cur>=2)kind='bulk_click';}}}" ++
  "ctrls.push({kind,role,name,href:''});}});" ++
  "const forms=[...document.querySelectorAll('form')].filter(f=>isVis(f)&&(!activeScope||activeScope.contains(f)));" ++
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
  "return JSON.stringify({url:location.href,title:document.title||'',status,tree:root?[root]:[],controls:ctrls});" ++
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
  "const els=[...document.querySelectorAll(sel)];let seen=0;" ++
  "for(const el of els){if(!isVis(el))continue;if(activeScope&&!activeScope.contains(el))continue;if(!unocc(el))continue;" ++
  "const dis=el.hasAttribute('disabled')||el.getAttribute('aria-disabled')==='true'||!!el.disabled;if(dis)continue;" ++
  "const tag=el.tagName.toLowerCase();const role=roleOf(el);const href=el.getAttribute('href')||'';" ++
  "if(role==='separator'||role==='presentation'||role==='none'||role==='scrollbar'||role==='slider'||role==='region'||role==='tabpanel')continue;" ++
  "if(tag==='a'&&href)continue;" ++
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
  "if(tog)tog.click();else el.click();" ++
  "if(el.getAttribute('aria-expanded')===before){el.dispatchEvent(new KeyboardEvent('keydown',{key:before==='true'?'ArrowLeft':'ArrowRight',bubbles:true}));}" ++
  "return 'OK:'+u0;}" ++
  "el.click();return 'OK:'+u0;}seen++;}}" ++
  "return 'ERR:not_found:' + wantRole + ':' + wantName + '#' + wantOcc;" ++
  "})()"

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
  "const forms=[...document.querySelectorAll('form')].filter(f=>isVis(f)&&(!activeScope||activeScope.contains(f)));" ++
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
  "sub.click();return 'OK:'+u0;}" ++
  "return 'ERR:form_not_found:' + wantBtn + '#' + wantOcc;" ++
  "})()"

/-- Check whether the current page has settled past SPA loading skeletons, chunk fetches, and `aria-busy`. -/
private def pageSettleProbeJs : String :=
  "(function(){" ++
  "const busy=!!document.querySelector('[aria-busy=\"true\"],.skeleton,[data-skeleton=\"true\"]');" ++
  "const ready=document.readyState==='complete';" ++
  "const a=document.querySelectorAll('a[href]').length;" ++
  "const btn=document.querySelectorAll('button,[role=\"button\"],[role=\"tab\"],[role=\"switch\"],[role=\"combobox\"],[role=\"radio\"],[role=\"checkbox\"],input,select').length;" ++
  "const res=(performance.getEntriesByType?performance.getEntriesByType('resource').length:0);" ++
  "return JSON.stringify({ready,busy,a,btn,res,url:location.href,title:document.title||'',len:(document.body&&document.body.innerText?document.body.innerText.trim().length:0)});" ++
  "})()"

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
  "try{const OrigWS=window.WebSocket;if(OrigWS){window.WebSocket=function(url,protos){const ws=protos!==undefined?new OrigWS(url,protos):new OrigWS(url);const rec={tStartMs:relMs(),url:String(url),resourceType:'websocket',frames:[]};st.ws.push(rec);const origSend=ws.send.bind(ws);ws.send=function(d){try{rec.frames.push('>> '+String(d).slice(0,200));}catch(_){}return origSend(d);};ws.addEventListener('message',(m)=>{try{rec.frames.push('<< '+String(m.data).slice(0,200));}catch(_){}});return ws;};window.WebSocket.prototype=OrigWS.prototype;}}catch(_){}" ++
  "try{const OrigES=window.EventSource;if(OrigES){window.EventSource=function(url,cfg){const es=cfg!==undefined?new OrigES(url,cfg):new OrigES(url);const rec={tStartMs:relMs(),url:String(url),resourceType:'eventsource',frames:[]};st.ws.push(rec);es.addEventListener('message',(m)=>{try{rec.frames.push('<< '+String(m.data).slice(0,200));}catch(_){}});return es;};window.EventSource.prototype=OrigES.prototype;}}catch(_){}" ++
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

/-- Wait deterministically for SPA hydration, lazy route chunks, and loading skeletons to settle
    by watching the in-page settle probe until its UI signature is stable. -/
def waitForPageSettleCdp (cdp : CdpSession) (maxTicks : Nat := 14) : IO Unit := do
  let mut prevSig := ""
  let mut stableTicks : Nat := 0
  for _ in [0:maxTicks] do
    let j? ← try some <$> evalProbeJson cdp pageSettleProbeJs catch _ => pure none
    if let some j := j? then
      let ready := probeBool j "ready"
      let busy := probeBool j "busy"
      let aCnt := probeNat j "a"
      let btnCnt := probeNat j "btn"
      let resCnt := probeNat j "res"
      let len := probeNat j "len"
      let sig := s!"{resCnt}:{aCnt}:{btnCnt}:{len}:{probeStr j "title"}"
      let needTicks : Nat := if btnCnt == 0 && len < 140 then 4 else 2
      if ready && !busy && len > 0 && sig == prevSig then
        stableTicks := stableTicks + 1
        if stableTicks >= needTicks then break
      else
        stableTicks := 0
        prevSig := sig
    IO.sleep 160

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

private def captureOriginStorageJs (expectedOrigin : String) : String :=
  let origJson := (toJson expectedOrigin).compress
  "(async function(){" ++
  s!"const exp={origJson};" ++
  "if(exp&&location.origin!==exp)return JSON.stringify({matched:false,ls:{},ss:{},idbs:[]});" ++
  "const ls={};try{for(let i=0;i<localStorage.length;i++){const k=localStorage.key(i);if(k!==null)ls[k]=localStorage.getItem(k);}}catch(_){}" ++
  "const ss={};try{for(let i=0;i<sessionStorage.length;i++){const k=sessionStorage.key(i);if(k!==null)ss[k]=sessionStorage.getItem(k);}}catch(_){}" ++
  "let idbs=[];try{if(indexedDB&&indexedDB.databases){const d=await indexedDB.databases();idbs=d.map(x=>x.name).filter(Boolean);}}catch(_){}" ++
  "return JSON.stringify({matched:true,ls,ss,idbs});" ++
  "})()"

private def restoreOriginStorageJs (expectedOrigin lsJson ssJson idbsJson : String) : String :=
  let origJson := (toJson expectedOrigin).compress
  "(async function(){" ++
  s!"const exp={origJson};const initLs={lsJson};const initSs={ssJson};const keepIdbs=new Set({idbsJson});" ++
  "if(exp&&location.origin!==exp)return 'SKIP';" ++
  "try{localStorage.clear();for(const [k,v] of Object.entries(initLs)){if(typeof v==='string')localStorage.setItem(k,v);}}catch(_){}" ++
  "try{sessionStorage.clear();for(const [k,v] of Object.entries(initSs)){if(typeof v==='string')sessionStorage.setItem(k,v);}}catch(_){}" ++
  "try{if(indexedDB&&indexedDB.databases){const dbs=await indexedDB.databases();" ++
  "const dels=dbs.filter(d=>d&&d.name&&!keepIdbs.has(d.name)).map(d=>new Promise(r=>{try{const req=indexedDB.deleteDatabase(d.name);req.onsuccess=req.onerror=req.onblocked=r;}catch(_){r();}}));" ++
  "if(dels.length)await Promise.race([Promise.all(dels),new Promise(r=>setTimeout(r,300))]);}}catch(_){}" ++
  "return 'OK';" ++
  "})()"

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
  deriving Repr, Inhabited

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
        cdp.fillSelector step.target (step.value.getD "")
      else if step.kind == "press" then
        cdp.pressKey step.target
        IO.sleep 80
      else if step.kind == "wait" then
        IO.sleep (step.target.toNat?.getD 300).toUInt32
      else if step.kind == "submit_form" then
        let out ← cdp.evalString (submitFormByTargetJs step.target "{}")
        if out.startsWith "ERR:" then
          throw (IO.userError s!"login submit_form failed for {step.target}: {out.trimAscii}")
        waitForPageSettleCdp cdp 8
      else
        -- Support both Flowshot semantic targets (`button:Save`) and CSS selectors (`#btn`)
        if step.target.contains ':' && !step.target.startsWith "http" &&
            !step.target.startsWith "#" && !step.target.startsWith "." then
          let out ← cdp.evalString (clickByTargetJs step.target)
          if out.startsWith "ERR:" then
            throw (IO.userError s!"login click failed for {step.target}: {out.trimAscii}")
        else
          cdp.clickSelector step.target
        waitForPageSettleCdp cdp 4

/-- Create a Zero-Node Web / Electron driver over one persistent native CDP session.
    The same session backs `reset`, `snapshot`, `perform`, and `screenshot`. `close` always
    tears the session down: when flowshot launched Chrome it is terminated so no orphan
    processes leak (persistent `--session` profiles keep cookies and storage on disk, so
    nothing is lost), while an external `--cdp` browser is only disconnected. -/
def createCdpWebDriver (startTarget : String) (platform : String := "web")
    (sessionName? cdpUrl? : Option String := none) (seedForm? : Option Json := none)
    (keepSessionOpen : Bool := false) (bootstrap? : Option WebBootstrapConfig := none) :
    IO AppDriver := do
  let startOriginStr := (parseHref startTarget startTarget).map (·.origin) |>.getD ""
  let initStorageRef ← IO.mkRef (none : Option (String × String × String × Bool))
  let seedFormJson : String := (seedForm?.getD (Json.mkObj [])).compress
  let cdp ← CdpSession.open sessionName? cdpUrl?
  try
    -- Persist the Motion/WS telemetry probe across full page navigations
    cdp.addInitScript motionAndWsProbeInitJs
    applyWebBootstrap cdp startTarget (bootstrap?.getD {})
  catch e =>
    try cdp.close catch _ => pure ()
    throw e

  let ensureProbe : IO Unit := do
    -- Idempotent: the probe returns 'ALREADY' if `window.__flowshotTrace` exists
    let _ ← try cdp.evalString motionAndWsProbeInitJs catch _ => pure ""
    pure ()

  let restoreStorageIfNeeded : IO Bool := do
    if let some (lsJ, ssJ, idbsJ, clearCookies) ← initStorageRef.get then
      let out? ← try
        some <$> cdp.evalString (restoreOriginStorageJs startOriginStr lsJ ssJ idbsJ)
      catch _ => pure none
      if clearCookies then
        try cdp.clearCookies catch _ => pure ()
      pure (out? != some "SKIP")
    else
      pure true

  let reset : IO Unit := do
    let firstReset := (← initStorageRef.get).isNone
    if firstReset then
      -- Land on the start origin first so any pre-loaded auth storage & cookies (bootstrap
      -- `state load` / cookies on a persistent profile) can be captured for hermetic later resets.
      cdp.clearBuffers
      cdp.navigate startTarget
      waitForPageSettleCdp cdp
      let mut lsJ := "{}"
      let mut ssJ := "{}"
      let mut idbsJ := "[]"
      let ckCount ← try
        let ckj ← cdp.getCookies
        pure (((ckj.getObjVal? "cookies").bind Json.getArr? |>.toOption).getD #[]).size
      catch _ => pure 0
      let mut clearCookies := ckCount == 0
      let j? ← try some <$> evalProbeJson cdp (captureOriginStorageJs startOriginStr) catch _ => pure none
      if let some cj := j? then
        if probeBool cj "matched" then
          lsJ := ((cj.getObjVal? "ls").toOption.map Json.compress).getD "{}"
          ssJ := ((cj.getObjVal? "ss").toOption.map Json.compress).getD "{}"
          idbsJ := ((cj.getObjVal? "idbs").toOption.map Json.compress).getD "[]"
      initStorageRef.set (some (lsJ, ssJ, idbsJ, clearCookies))
      if clearCookies then
        try cdp.clearCookies catch _ => pure ()
    else
      let restored ← restoreStorageIfNeeded
      if !restored then
        -- Currently on an external origin (e.g. OAuth/checkout): bounce back to startOrigin to
        -- restore same-origin localStorage/IndexedDB cleanly before reopening startTarget.
        cdp.navigate startTarget
        waitForPageSettleCdp cdp 6
        let _ ← restoreStorageIfNeeded
        pure ()
      cdp.clearBuffers
      cdp.navigate startTarget
      waitForPageSettleCdp cdp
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
          actions := actions.push { kind := actKind, role, name, target := tgt }
    let consoleEntries ← cdp.drainConsole true
    let networkEntries ← cdp.drainNetwork true false
    let (motionSamples, wsEntries) ← harvestMotionAndWsProbeCdp cdp
    let errLines := consoleEntries.filterMap fun c =>
      let lv := c.level.toLower
      if lv == "pageerror" then some c.text else none
    pure {
      location, url := curUrl, title := if title.isEmpty then location else title,
      tree, actions := actions.toList, errors := errLines,
      consoleEntries, networkEntries := networkEntries ++ wsEntries, motionSamples, httpStatus
    }

  let extractBeforeUrl (rawOut : String) : String :=
    if rawOut.startsWith "OK:" then (rawOut.drop 3).toString else ""

  let settleAfterClick (beforeUrl : String) : IO Unit := do
    IO.sleep 180
    let pj? ← try some <$> evalProbeJson cdp pageSettleProbeJs catch _ => pure none
    if let some pj := pj? then
      let nowUrl := probeStr pj "url"
      let busy := probeBool pj "busy"
      let btn := probeNat pj "btn"
      if (!beforeUrl.isEmpty && nowUrl != beforeUrl) || busy || btn == 0 then
        waitForPageSettleCdp cdp 12
        ensureProbe

  let perform (action : Action) : IO Unit := do
    if action.kind == "navigate" then
      cdp.navigate action.target
      waitForPageSettleCdp cdp
      ensureProbe
    else if action.kind == "wait" then
      let ms := action.target.toNat?.getD (action.value.bind String.toNat? |>.getD 250)
      IO.sleep ms.toUInt32
    else if action.kind == "press" then
      cdp.pressKey action.target
      IO.sleep 80
    else if action.kind == "fill" then
      cdp.fillSelector action.target (action.value.getD "")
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
      let out? ← try some <$> cdp.evalString (submitFormByTargetJs action.target seedFormJson)
        catch _ => pure none
      let out := out?.getD "ERR:eval_failed"
      if out.startsWith "ERR:" then
        -- Retry once after a brief settle in case a SPA transition just rendered the form
        waitForPageSettleCdp cdp 4
        let out2 ← cdp.evalString (submitFormByTargetJs action.target seedFormJson)
        if out2.startsWith "ERR:" then
          throw (IO.userError s!"submit_form failed for {action.target}: {out2.trimAscii}")
        settleAfterClick (extractBeforeUrl out2)
      else
        settleAfterClick (extractBeforeUrl out)
    else
      -- Stable semantic control lookup eliminates DOM-index ref-shift across reloads
      let out? ← try some <$> cdp.evalString (clickByTargetJs action.target)
        catch _ => pure none
      let out := out?.getD "ERR:eval_failed"
      if out.startsWith "ERR:" then
        -- Retry once after a brief settle in case a SPA transition just rendered the control
        waitForPageSettleCdp cdp 4
        let out2 ← cdp.evalString (clickByTargetJs action.target)
        if out2.startsWith "ERR:" then
          throw (IO.userError s!"click failed for {action.target}: {out2.trimAscii}")
        settleAfterClick (extractBeforeUrl out2)
      else
        settleAfterClick (extractBeforeUrl out)

  let screenshot (filePath : System.FilePath) : IO Unit := do
    cdp.screenshot filePath

  let close : IO Unit := do
    -- flowshot-owned Chrome is always terminated here so no orphan processes can leak
    -- (persistent `--session` profiles keep cookies/storage on disk, so nothing is lost);
    -- `keepSessionOpen` only ever relaxed teardown for external `--cdp` browsers, which
    -- `CdpSession.close` never kills anyway.
    let _ := keepSessionOpen
    try cdp.close catch _ => pure ()

  pure { platform, startTarget, reset, snapshot, perform, screenshot, close }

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

private def iosSimAxSnapshotJxa : String :=
  "(function(){" ++
  "const se = Application('System Events');" ++
  "const proc = se.processes.byName('Simulator');" ++
  "if (!proc.exists()) return JSON.stringify({ error: 'Simulator is not running' });" ++
  "const win = proc.windows.length > 0 ? proc.windows[0] : null;" ++
  "if (!win) return JSON.stringify({ error: 'Simulator has no open window' });" ++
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

private def iosSimAxPerformJxa (kind role name : String) (occ : Nat) (value : String) : String :=
  let kindJson := (toJson kind).compress
  let roleJson := (toJson role).compress
  let nameJson := (toJson name).compress
  let valJson := (toJson value).compress
  "(function(){" ++
  "const se = Application('System Events');" ++
  "const proc = se.processes.byName('Simulator');" ++
  "if (!proc.exists()) return 'ERR:simulator_not_running';" ++
  "const win = proc.windows.length > 0 ? proc.windows[0] : null;" ++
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
  let udid := (iosUdid?.getD "booted").trimAscii.toString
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

  let snapshot : IO DriverSnapshot := do
    let (code, out, err) ←
      try runCmd "osascript" #["-l", "JavaScript", "-e", iosSimAxSnapshotJxa]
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
      let script := iosSimAxPerformJxa wantKind wantRole wantName occ (act.value.getD "qa@example.test")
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
