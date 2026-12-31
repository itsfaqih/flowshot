import Lean.Data.Json
import Std.Data.HashMap
import Flowshot.Tree
import Flowshot.Graph
import Flowshot.Trace
import Flowshot.UrlPattern
import Flowshot.Inventory
import Flowshot.Protocol

namespace Flowshot.Runtime.Driver

open Lean (Json ToJson toJson FromJson fromJson?)
open Flowshot.Tree
open Flowshot.Graph
open Flowshot.Trace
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
-- 1. Web & Electron Driver via native `agent-browser` CLI / CDP (Zero Node!)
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

/-- Self-contained JS snippet evaluated inside the page via `agent-browser eval` to capture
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

def runAgentBrowser (session? cdp? : Option String) (subArgs : Array String) :
    IO (UInt32 × String × String) := do
  let mut args : Array String := #[]
  if let some s := session? then args := args ++ #["--session", s]
  if let some c := cdp? then args := args ++ #["--cdp", c]
  args := args ++ subArgs
  runCmd "agent-browser" args

/-- Wait deterministically for SPA hydration, lazy route chunks, and loading skeletons to settle. -/
def waitForPageSettle (session? cdp? : Option String) (maxTicks : Nat := 14) : IO Unit := do
  let mut prevSig := ""
  let mut stableTicks : Nat := 0
  for _ in [0:maxTicks] do
    let (code, out, _) ← runAgentBrowser session? cdp? #["eval", pageSettleProbeJs]
    if code == 0 then
      match parseEvalJsonOutput out with
      | .ok j =>
          let ready := (j.getObjVal? "ready").bind Json.getBool? |>.toOption |>.getD false
          let busy := (j.getObjVal? "busy").bind Json.getBool? |>.toOption |>.getD false
          let aCnt := (j.getObjVal? "a").bind Json.getNat? |>.toOption |>.getD 0
          let btnCnt := (j.getObjVal? "btn").bind Json.getNat? |>.toOption |>.getD 0
          let resCnt := (j.getObjVal? "res").bind Json.getNat? |>.toOption |>.getD 0
          let len := (j.getObjVal? "len").bind Json.getNat? |>.toOption |>.getD 0
          let ttl := (j.getObjVal? "title").bind Json.getStr? |>.toOption |>.getD ""
          let sig := s!"{resCnt}:{aCnt}:{btnCnt}:{len}:{ttl}"
          let needTicks : Nat := if btnCnt == 0 && len < 140 then 4 else 2
          if ready && !busy && len > 0 && sig == prevSig then
            stableTicks := stableTicks + 1
            if stableTicks >= needTicks then break
          else
            stableTicks := 0
            prevSig := sig
      | .error _ => pure ()
    let _ ← runAgentBrowser session? cdp? #["wait", "160"]
    pure ()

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

/-- Parse `agent-browser console --json` and `agent-browser errors --json` into unified `ConsoleEntry` records. -/
def collectBrowserConsole (session? cdp? : Option String) (tOffsetMs : Nat := 0) (clearAfter : Bool := false) :
    IO (List ConsoleEntry) := do
  let mut out : Array ConsoleEntry := #[]
  let (cCode, cRaw, _) ← runAgentBrowser session? cdp? #["console", "--json"]
  if cCode == 0 then
    match Json.parse cRaw.trimAscii.toString with
    | .ok j =>
        let items? : Option (Array Json) :=
          ((j.getObjVal? "data").bind (·.getObjVal? "messages") |>.bind Json.getArr?).toOption
          |>.orElse fun _ => ((j.getObjVal? "messages").bind Json.getArr?).toOption
          |>.orElse fun _ => j.getArr?.toOption
        if let some arr := items? then
          for item in arr do
            let level := ((item.getObjVal? "type").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "level").bind Json.getStr?).toOption)
              |>.getD "log"
            let text := ((item.getObjVal? "text").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "message").bind Json.getStr?).toOption)
              |>.getD ""
            let src := ((item.getObjVal? "url").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "source").bind Json.getStr?).toOption)
              |>.getD ""
            let line := (item.getObjVal? "line").bind Json.getNat? |>.toOption |>.getD 0
            let col := (item.getObjVal? "column").bind Json.getNat? |>.toOption |>.getD 0
            if !text.trimAscii.toString.isEmpty then
              out := out.push { tMs := tOffsetMs, level, text, sourceUrl := src, line, col }
    | .error _ => pure ()
  let (eCode, eRaw, _) ← runAgentBrowser session? cdp? #["errors", "--json"]
  if eCode == 0 then
    match Json.parse eRaw.trimAscii.toString with
    | .ok j =>
        let items? : Option (Array Json) :=
          ((j.getObjVal? "data").bind (·.getObjVal? "errors") |>.bind Json.getArr?).toOption
          |>.orElse fun _ => ((j.getObjVal? "errors").bind Json.getArr?).toOption
          |>.orElse fun _ => j.getArr?.toOption
        if let some arr := items? then
          for item in arr do
            let text := ((item.getObjVal? "message").bind Json.getStr?).toOption
              |>.orElse (fun _ => item.getStr?.toOption) |>.getD ""
            let stack := (item.getObjVal? "stack").bind Json.getStr? |>.toOption |>.getD ""
            if !text.trimAscii.toString.isEmpty then
              out := out.push { tMs := tOffsetMs, level := "pageerror", text, stack }
    | .error _ => pure ()
  if clearAfter then
    let _ ← runAgentBrowser session? cdp? #["console", "--clear"]
    let _ ← runAgentBrowser session? cdp? #["errors", "--clear"]
  pure out.toList

private def resourcePerfJs : String :=
  "(function(){" ++
  "const t0=(window.__flowshotTrace&&window.__flowshotTrace.t0)||0;" ++
  "const es=(performance.getEntriesByType?performance.getEntriesByType('resource'):[]);" ++
  "const nav=(performance.getEntriesByType?performance.getEntriesByType('navigation')[0]:null);" ++
  "const out=[];" ++
  "if(nav){out.push({url:location.href,tStartMs:0,durationMs:Math.max(0,Math.round(nav.duration||0)),resSize:Math.max(0,Math.round(nav.transferSize||nav.encodedBodySize||0)),initiatorType:'document'});}" ++
  "for(const e of es){out.push({url:String(e.name||''),tStartMs:Math.max(0,Math.round((e.startTime||0)-t0)),durationMs:Math.max(0,Math.round(e.duration||0)),resSize:Math.max(0,Math.round(e.transferSize||e.encodedBodySize||0)),initiatorType:String(e.initiatorType||'fetch')});}" ++
  "return JSON.stringify(out);" ++
  "})()"

/-- Parse `agent-browser network requests --json` into secret-redacted `NetworkEntry` records,
    enriching missing timestamps/durations/sizes from in-page `PerformanceResourceTiming`. -/
def collectBrowserNetwork (session? cdp? : Option String) (tOffsetMs : Nat := 0) (clearAfter : Bool := false)
    (fetchFailingBodies : Bool := false) : IO (List NetworkEntry) := do
  -- Harvest browser PerformanceResourceTiming map keyed by URL for accurate timing & byte sizes
  let mut perfMap : Std.HashMap String (Nat × Nat × Nat × String) := {}
  let (pCode, pRaw, _) ← runAgentBrowser session? cdp? #["eval", resourcePerfJs]
  if pCode == 0 then
    if let .ok (.arr pArr) := parseEvalJsonOutput pRaw then
      for item in pArr do
        let u := (item.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD ""
        if !u.isEmpty then
          let ts := (item.getObjVal? "tStartMs").bind Json.getNat? |>.toOption |>.getD 0
          let dm := (item.getObjVal? "durationMs").bind Json.getNat? |>.toOption |>.getD 0
          let sz := (item.getObjVal? "resSize").bind Json.getNat? |>.toOption |>.getD 0
          let it := (item.getObjVal? "initiatorType").bind Json.getStr? |>.toOption |>.getD "fetch"
          perfMap := perfMap.insert u (ts, dm, sz, it)

  let mut out : Array NetworkEntry := #[]
  let (code, raw, _) ← runAgentBrowser session? cdp? #["network", "requests", "--json"]
  if code == 0 then
    match Json.parse raw.trimAscii.toString with
    | .ok j =>
        let items? : Option (Array Json) :=
          ((j.getObjVal? "data").bind (·.getObjVal? "requests") |>.bind Json.getArr?).toOption
          |>.orElse fun _ => ((j.getObjVal? "requests").bind Json.getArr?).toOption
          |>.orElse fun _ => j.getArr?.toOption
        if let some arr := items? then
          for item in arr do
            let reqId := ((item.getObjVal? "id").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "requestId").bind Json.getStr?).toOption)
              |>.getD ""
            let method := (item.getObjVal? "method").bind Json.getStr? |>.toOption |>.getD "GET"
            let url := (item.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD ""
            let status := (item.getObjVal? "status").bind Json.getNat? |>.toOption |>.getD 0
            let rawType := ((item.getObjVal? "resourceType").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "type").bind Json.getStr?).toOption)
              |>.getD ""
            let rawDur := ((item.getObjVal? "duration").bind Json.getNat?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "durationMs").bind Json.getNat?).toOption)
              |>.getD 0
            let rawSize := ((item.getObjVal? "size").bind Json.getNat?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "transferSize").bind Json.getNat?).toOption)
              |>.getD 0
            let (tStart, dur, resSize, rtype) :=
              match perfMap.get? url with
              | some (pts, pdm, psz, pit) =>
                  (pts, if rawDur > 0 then rawDur else pdm, if rawSize > 0 then rawSize else psz,
                   if rawType.isEmpty then pit else rawType)
              | none => (tOffsetMs, rawDur, rawSize, if rawType.isEmpty then "fetch" else rawType)
            let failed := (item.getObjVal? "failed").bind Json.getBool? |>.toOption |>.getD (status >= 400)
            let errTxt := ((item.getObjVal? "errorText").bind Json.getStr?).toOption
              |>.orElse (fun _ => ((item.getObjVal? "failureText").bind Json.getStr?).toOption)
              |>.getD ""
            let mut reqHeaders : List (String × String) := []
            let mut resHeaders : List (String × String) := []
            let mut reqBody : Option String := none
            let mut resBody : Option String := none
            if fetchFailingBodies && !reqId.isEmpty && (failed || status >= 400) then
              let (dCode, dRaw, _) ← runAgentBrowser session? cdp? #["network", "request", reqId, "--json"]
              if dCode == 0 then
                if let .ok dj := Json.parse dRaw.trimAscii.toString then
                  let payload := (dj.getObjVal? "data").toOption.getD dj
                  if let .ok (.obj rh) := payload.getObjVal? "requestHeaders" then
                    reqHeaders := rh.toList.filterMap fun (k, v) => v.getStr?.toOption.map (k, ·)
                  if let .ok (.obj sh) := payload.getObjVal? "responseHeaders" then
                    resHeaders := sh.toList.filterMap fun (k, v) => v.getStr?.toOption.map (k, ·)
                  reqBody := (payload.getObjVal? "postData").bind Json.getStr? |>.toOption
                  resBody := ((payload.getObjVal? "responseBody").bind Json.getStr?).toOption
                    |>.orElse (fun _ => ((payload.getObjVal? "body").bind Json.getStr?).toOption)
            if !url.isEmpty then
              out := out.push (redactNetworkEntry {
                tStartMs := tStart, tEndMs := tStart + dur, durationMs := dur,
                requestId := reqId, method, url, status, resourceType := rtype,
                failed := failed || status >= 400, errorText := errTxt, resSize,
                reqHeaders, resHeaders, reqBody, resBody
              })
    | .error _ => pure ()
  if clearAfter then
    let _ ← runAgentBrowser session? cdp? #["network", "requests", "--clear"]
  pure out.toList

/-- Harvest motion samples and WS/SSE frame logs from the in-page `__flowshotTrace` probe. -/
def harvestMotionAndWsProbe (session? cdp? : Option String) : IO (List MotionSample × List NetworkEntry) := do
  let (code, out, _) ← runAgentBrowser session? cdp? #["eval", motionAndWsProbeHarvestJs]
  if code != 0 then return ([], [])
  match parseEvalJsonOutput out with
  | .error _ => pure ([], [])
  | .ok j =>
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

/-- Create a Zero-Node Web / Electron driver backed by native `agent-browser` (or `--cdp`). -/
def createAgentBrowserDriver (startTarget : String) (platform : String := "web")
    (sessionName? cdpUrl? : Option String := none) (seed? : Option SeedConfig := none)
    (keepSessionOpen : Bool := false) : IO AppDriver := do
  let session := sessionName?.orElse (fun _ => some "flowshot-lean")
  let t0 ← IO.monoMsNow
  let startOriginStr := (parseHref startTarget startTarget).map (·.origin) |>.getD ""
  let initStorageRef ← IO.mkRef (none : Option (String × String × String × Bool))
  let seedFormJson : String :=
    match seed? with
    | none => "{}"
    | some sd =>
        let pairs := sd.formValues.map fun fv => (fv.matchPattern, toJson fv.value)
        (Json.mkObj pairs).compress

  let restoreStorageIfNeeded : IO Bool := do
    if let some (lsJ, ssJ, idbsJ, clearCookies) ← initStorageRef.get then
      let (rCode, rOut, _) ← runAgentBrowser session cdpUrl? #["eval", restoreOriginStorageJs startOriginStr lsJ ssJ idbsJ]
      if clearCookies then
        let _ ← runAgentBrowser session cdpUrl? #["cookies", "clear"]
      let skipped := rCode != 0 || (rOut.splitOn "SKIP").length > 1
      pure (!skipped)
    else
      pure true

  let reset : IO Unit := do
    let _ ← runAgentBrowser session cdpUrl? #["console", "--clear"]
    let _ ← runAgentBrowser session cdpUrl? #["errors", "--clear"]
    let _ ← runAgentBrowser session cdpUrl? #["network", "requests", "--clear"]
    let firstReset := (← initStorageRef.get).isNone
    let mut deferredAuthCapture := false
    if firstReset then
      -- Capture any pre-loaded auth storage & cookies on the same origin (e.g. via `state load`)
      -- before first open; fresh unauthenticated sessions start empty and reset hermetically.
      let mut lsJ := "{}"
      let mut ssJ := "{}"
      let mut idbsJ := "[]"
      let mut clearCookies := true
      let (ckCode, ckOut, _) ← runAgentBrowser session cdpUrl? #["cookies", "get", "--json"]
      if ckCode == 0 then
        if let .ok ckj := Json.parse ckOut.trimAscii.toString then
          let ckArr? : Option (Array Json) :=
            ((ckj.getObjVal? "data").bind (·.getObjVal? "cookies") |>.bind Json.getArr?).toOption
            |>.orElse fun _ => ((ckj.getObjVal? "cookies").bind Json.getArr?).toOption
            |>.orElse fun _ => ckj.getArr?.toOption
          if let some arr := ckArr? then
            if !arr.isEmpty then clearCookies := false
      let (cCode, cOut, _) ← runAgentBrowser session cdpUrl? #["eval", captureOriginStorageJs startOriginStr]
      let mut matched := false
      if cCode == 0 then
        if let .ok cj := parseEvalJsonOutput cOut then
          matched := (cj.getObjVal? "matched").bind Json.getBool? |>.toOption |>.getD false
          if matched then
            lsJ := (cj.getObjVal? "ls").toOption.map Json.compress |>.getD "{}"
            ssJ := (cj.getObjVal? "ss").toOption.map Json.compress |>.getD "{}"
            idbsJ := (cj.getObjVal? "idbs").toOption.map Json.compress |>.getD "[]"
      if !clearCookies && !matched then
        -- Pre-authenticated session still on `about:blank` (e.g. after `state load`):
        -- capture its pre-loaded localStorage right after landing on `startOriginStr`.
        deferredAuthCapture := true
      initStorageRef.set (some (lsJ, ssJ, idbsJ, clearCookies))
    else
      let restored ← restoreStorageIfNeeded
      if !restored then
        -- Currently on an external origin (e.g. OAuth/checkout): bounce back to startOrigin to
        -- restore same-origin localStorage/IndexedDB cleanly before reopening startTarget.
        let _ ← runAgentBrowser session cdpUrl? #["open", startTarget]
        let _ ← restoreStorageIfNeeded
        pure ()
    let (code, _, err) ← runAgentBrowser session cdpUrl? #["open", startTarget]
    if code != 0 then
      throw (IO.userError s!"agent-browser open failed ({code}): {err.trimAscii}")
    waitForPageSettle session cdpUrl?
    if deferredAuthCapture then
      let (cCode, cOut, _) ← runAgentBrowser session cdpUrl? #["eval", captureOriginStorageJs startOriginStr]
      if cCode == 0 then
        if let .ok cj := parseEvalJsonOutput cOut then
          let matched := (cj.getObjVal? "matched").bind Json.getBool? |>.toOption |>.getD false
          if matched then
            let lsJ := (cj.getObjVal? "ls").toOption.map Json.compress |>.getD "{}"
            let ssJ := (cj.getObjVal? "ss").toOption.map Json.compress |>.getD "{}"
            let idbsJ := (cj.getObjVal? "idbs").toOption.map Json.compress |>.getD "[]"
            initStorageRef.set (some (lsJ, ssJ, idbsJ, false))
    let _ ← runAgentBrowser session cdpUrl? #["eval", motionAndWsProbeInitJs]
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
    if let some seed := seed? then
      for extra in seed.extraUrls do
        if let some navHref := canonicalNavHref extra curUrl then
          actions := actions.push { kind := "navigate", role := "link", name := extra, target := navHref }
    let nowMs ← IO.monoMsNow
    let relMs := nowMs - t0
    let consoleEntries ← collectBrowserConsole session cdpUrl? relMs true
    let networkEntries ← collectBrowserNetwork session cdpUrl? relMs true false
    let (motionSamples, wsEntries) ← harvestMotionAndWsProbe session cdpUrl?
    let errLines := consoleEntries.filterMap fun c =>
      let lv := c.level.toLower
      if lv == "pageerror" then some c.text else none
    pure {
      location, url := curUrl, title := if title.isEmpty then location else title,
      tree, actions := actions.toList, errors := errLines,
      consoleEntries, networkEntries := networkEntries ++ wsEntries, motionSamples, httpStatus
    }

  let settleAfterClick (beforeUrl : String) : IO Unit := do
    let _ ← runAgentBrowser session cdpUrl? #["wait", "180"]
    let (pCode, pOut, _) ← runAgentBrowser session cdpUrl? #["eval", pageSettleProbeJs]
    if pCode == 0 then
      if let .ok pj := parseEvalJsonOutput pOut then
        let nowUrl := (pj.getObjVal? "url").bind Json.getStr? |>.toOption |>.getD ""
        let busy := (pj.getObjVal? "busy").bind Json.getBool? |>.toOption |>.getD false
        let btn := (pj.getObjVal? "btn").bind Json.getNat? |>.toOption |>.getD 0
        if (!beforeUrl.isEmpty && nowUrl != beforeUrl) || busy || btn == 0 then
          waitForPageSettle session cdpUrl? 12
          let _ ← runAgentBrowser session cdpUrl? #["eval", motionAndWsProbeInitJs]
          pure ()

  let extractBeforeUrl (rawOut : String) : String :=
    let trimmed := rawOut.trimAscii.toString
    let unwrapped :=
      match Json.parse trimmed with
      | .ok (.str s) => s
      | _ => trimmed
    if unwrapped.startsWith "OK:" then (unwrapped.drop 3).toString else ""

  let perform (action : Action) : IO Unit := do
    if action.kind == "navigate" then
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["open", action.target]
      if code != 0 then throw (IO.userError s!"navigate failed: {err.trimAscii}")
      waitForPageSettle session cdpUrl?
      let _ ← runAgentBrowser session cdpUrl? #["eval", motionAndWsProbeInitJs]
      pure ()
    else if action.kind == "wait" then
      let ms := action.target.toNat?.getD (action.value.bind String.toNat? |>.getD 250)
      let _ ← runAgentBrowser session cdpUrl? #["wait", toString ms]
      pure ()
    else if action.kind == "press" then
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["press", action.target]
      if code != 0 then throw (IO.userError s!"press failed: {err.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "80"]
      pure ()
    else if action.kind == "fill" then
      let val := action.value.getD ""
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["fill", action.target, val]
      if code != 0 then throw (IO.userError s!"fill failed: {err.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "80"]
      pure ()
    else if action.kind == "hover" then
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["hover", action.target]
      if code != 0 then throw (IO.userError s!"hover failed: {err.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "80"]
      pure ()
    else if action.kind == "scroll" then
      let dir := if action.target.isEmpty then "down" else action.target
      let px := action.value.getD "400"
      let (code, _, err) ← runAgentBrowser session cdpUrl? #["scroll", dir, px]
      if code != 0 then throw (IO.userError s!"scroll failed: {err.trimAscii}")
      let _ ← runAgentBrowser session cdpUrl? #["wait", "120"]
      pure ()
    else if action.kind == "submit_form" then
      let (code, out, _) ← runAgentBrowser session cdpUrl? #["eval", submitFormByTargetJs action.target seedFormJson]
      if code != 0 || (out.splitOn "ERR:").length > 1 then
        waitForPageSettle session cdpUrl? 4
        let (code2, out2, err2) ← runAgentBrowser session cdpUrl? #["eval", submitFormByTargetJs action.target seedFormJson]
        if code2 != 0 || (out2.splitOn "ERR:").length > 1 then
          throw (IO.userError s!"submit_form failed for {action.target}: {err2.trimAscii} {out2.trimAscii}")
        settleAfterClick (extractBeforeUrl out2)
      else
        settleAfterClick (extractBeforeUrl out)
      pure ()
    else
      -- Stable semantic control lookup eliminates DOM-index ref-shift across reloads
      let (code, out, _) ← runAgentBrowser session cdpUrl? #["eval", clickByTargetJs action.target]
      if code != 0 || (out.splitOn "ERR:").length > 1 then
        -- Retry once after a brief settle in case a SPA transition just rendered the control
        waitForPageSettle session cdpUrl? 4
        let (code2, out2, err2) ← runAgentBrowser session cdpUrl? #["eval", clickByTargetJs action.target]
        if code2 != 0 || (out2.splitOn "ERR:").length > 1 then
          throw (IO.userError s!"click failed for {action.target}: {err2.trimAscii} {out2.trimAscii}")
        settleAfterClick (extractBeforeUrl out2)
      else
        settleAfterClick (extractBeforeUrl out)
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
-- 4. Built-In Native Mobile Driver (`agent-device` for iOS & Android)
-- ============================================================================

private def mobileInteractiveKinds : List String :=
  ["button", "toggle", "switch", "checkbox", "radio", "tab", "link", "menuitem",
   "menu", "picker", "combobox", "disclosure", "option", "cell"]

private def mobileDisclosureKinds : List String :=
  ["toggle", "switch", "tab", "menu", "picker", "combobox", "disclosure", "menuitem"]

/-- Parse an `agent-device snapshot -i --json` payload into a canonical `DriverSnapshot`
    plus a map from stable semantic target `(role:key#occ)` to live `@eN` ref. -/
def parseAgentDeviceSnapshotJson (raw : String) (bundleId : String) :
    Except String (DriverSnapshot × List (String × String)) := do
  let j ← Json.parse raw
  let nodesArr : Array Json :=
    ((j.getObjVal? "data").bind (·.getObjVal? "nodes") |>.bind Json.getArr?).toOption
    |>.orElse (fun _ => ((j.getObjVal? "nodes").bind Json.getArr?).toOption)
    |>.getD #[]
  let mut treeNodes : Array A11yNode := #[]
  let mut actions : Array Action := #[]
  let mut refMap : Array (String × String) := #[]
  let mut counts : Std.HashMap String Nat := {}
  let mut headingTexts : Array String := #[]
  let mut hasHiddenBelow := false
  let mut appName := bundleId

  for n in nodesArr do
    let kind := ((n.getObjVal? "kind").bind Json.getStr?).toOption
      |>.orElse (fun _ => ((n.getObjVal? "type").bind Json.getStr?).toOption.map String.toLower)
      |>.getD "other"
    let label := ((n.getObjVal? "label").bind Json.getStr?).toOption
      |>.orElse (fun _ => ((n.getObjVal? "value").bind Json.getStr?).toOption)
      |>.getD "" |>.trimAscii.toString
    let ident := (n.getObjVal? "identifier").bind Json.getStr? |>.toOption |>.getD "" |>.trimAscii.toString
    let ref := (n.getObjVal? "ref").bind Json.getStr? |>.toOption |>.getD ""
    let enabled := (n.getObjVal? "enabled").bind Json.getBool? |>.toOption |>.getD true
    let hittable := (n.getObjVal? "hittable").bind Json.getBool? |>.toOption |>.getD true
    let hiddenBelow := (n.getObjVal? "hiddenContentBelow").bind Json.getBool? |>.toOption |>.getD false
    if hiddenBelow then hasHiddenBelow := true
    let isChecked :=
      ((n.getObjVal? "checked").bind Json.getBool? |>.toOption |>.getD false) ||
      (((n.getObjVal? "value").bind Json.getStr?).toOption == some "1")
    let isSelected := (n.getObjVal? "selected").bind Json.getBool? |>.toOption |>.getD false
    let isExpanded := (n.getObjVal? "expanded").bind Json.getBool? |>.toOption |>.getD false

    if kind == "application" && !label.isEmpty then appName := label
    if (kind == "heading" || kind == "text" || kind == "navigation-bar") && !label.isEmpty && !label.startsWith "_Tt" then
      if headingTexts.size < 3 then headingTexts := headingTexts.push (label.take 40).toString

    let mut states : List String := []
    if !enabled then states := states ++ ["disabled"]
    if isChecked then states := states ++ ["checked"]
    if isSelected then states := states ++ ["selected"]
    if isExpanded then states := states ++ ["expanded"]
    if kind == "application" && !label.isEmpty then states := states ++ ["app:" ++ label.toLower]
    if (kind == "heading" || kind == "text") && !label.isEmpty && headingTexts.size <= 2 then
      states := states ++ ["txt:" ++ (label.take 32).toString.toLower]
    if (kind == "button" || kind == "toggle" || kind == "switch" || kind == "tab") && !label.isEmpty then
      states := states ++ ["lbl:" ++ (label.take 24).toString.toLower]

    treeNodes := treeNodes.push (.node kind none states [])

    if enabled && hittable && mobileInteractiveKinds.contains kind && !ref.isEmpty then
      let displayName := if !label.isEmpty then label else ident
      if !displayName.isEmpty then
        let stableKey := if !ident.isEmpty then ident else displayName
        let (tgt, c') := disambiguateTarget (kind ++ ":" ++ stableKey) counts
        counts := c'
        let actKind := if mobileDisclosureKinds.contains kind then "disclose" else "click"
        actions := actions.push { kind := actKind, role := kind, name := displayName, target := tgt }
        refMap := refMap.push (tgt, "@" ++ ref)

  if hasHiddenBelow then
    actions := actions.push { kind := "bulk_click", role := "scroll", name := "Scroll down", target := "scroll:down" }

  let screenLabel := headingTexts.toList.headD appName
  let cleanSlugChars := screenLabel.toLower.toList.filter fun c => c.isAlphanum || c == ' ' || c == '-'
  let slugParts := ((String.ofList cleanSlugChars).splitOn " ").filter (!·.isEmpty)
  let slug := if slugParts.isEmpty then "screen" else String.intercalate "-" (slugParts.take 5)
  let snap : DriverSnapshot := {
    location := s!"mobile:/{bundleId}/{slug}"
    url := s!"mobile://{bundleId}/{slug}"
    title := screenLabel
    tree := [.node "screen" none [] treeNodes.toList]
    actions := actions.toList
  }
  pure (snap, refMap.toList)

/-- Resolve the `agent-device` CLI executable (`--agent-device`, `FLOWSHOT_AGENT_DEVICE`, or `PATH`). -/
def resolveAgentDeviceBin (explicit? : Option String) : IO String := do
  if let some p := explicit? then
    let t := p.trimAscii.toString
    if !t.isEmpty then return t
  if let some envP ← IO.getEnv "FLOWSHOT_AGENT_DEVICE" then
    let t := envP.trimAscii.toString
    if !t.isEmpty then return t
  pure "agent-device"

/-- Built-in native Mobile explorer driver (`--platform mobile|ios|android`) powered by `agent-device`.
    Handles cold-relaunch hermetic resets, JSON accessibility tree fingerprinting,
    stable semantic-to-`@eN` ref resolution, disclosure prioritization, and scroll discovery. -/
def createAgentDeviceMobileDriver (bundleId : String) (platform : String := "mobile")
    (agentDeviceBin? : Option String := none) : IO AppDriver := do
  let bin ← resolveAgentDeviceBin agentDeviceBin?
  let lastRefMapRef ← IO.mkRef ([] : List (String × String))

  let runAd (args : Array String) : IO (UInt32 × String × String) := do
    try
      runCmd bin args
    catch err =>
      throw (IO.userError s!"agent-device (`{bin}`) failed — pass --agent-device <path> or set FLOWSHOT_AGENT_DEVICE: {err}")

  let snapshot : IO DriverSnapshot := do
    let (code, out, err) ← runAd #["snapshot", "-i", "--json"]
    if code != 0 then
      throw (IO.userError s!"agent-device snapshot failed ({code}): {err.trimAscii}")
    match parseAgentDeviceSnapshotJson out bundleId with
    | .ok (snap, refMap) =>
        lastRefMapRef.set refMap
        pure snap
    | .error e =>
        throw (IO.userError s!"agent-device snapshot JSON parse error: {e}")

  pure {
    platform := if platform == "ios" || platform == "android" then platform else "mobile"
    startTarget := bundleId
    viewportWidth := 402
    viewportHeight := 874
    reset := do
      let (code, _, err) ← runAd #["open", bundleId, "--relaunch"]
      if code != 0 then
        throw (IO.userError s!"agent-device open `{bundleId}` failed ({code}): {err.trimAscii}")
      IO.sleep 900
    snapshot
    perform := fun act => do
      if act.target == "scroll:down" then
        let (code, _, err) ← runAd #["scroll", "down"]
        if code != 0 then throw (IO.userError s!"agent-device scroll failed: {err.trimAscii}")
        IO.sleep 400
      else
        -- Refresh snapshot to resolve the live `@eN` ref deterministically from semantic target
        let _ ← snapshot
        let refMap ← lastRefMapRef.get
        let ref ← match refMap.lookup act.target with
          | some r => pure r
          | none => throw (IO.userError s!"Mobile control not found on current screen: {act.target}")
        if act.kind == "fill" then
          let (code, _, err) ← runAd #["fill", ref, act.value.getD "qa@example.test", "--settle"]
          if code != 0 then throw (IO.userError s!"agent-device fill {ref} failed: {err.trimAscii}")
        else
          let (code, _, err) ← runAd #["press", ref, "--settle"]
          if code != 0 then throw (IO.userError s!"agent-device press {ref} ({act.name}) failed: {err.trimAscii}")
        IO.sleep 450
    screenshot := fun filePath => do
      let (code, _, err) ← runAd #["screenshot", filePath.toString]
      if code != 0 then
        throw (IO.userError s!"agent-device screenshot failed: {err.trimAscii}")
    close := pure ()
  }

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
