import Std.Net
import Std.Internal.UV.TCP
import Lean.Data.Json
import Flowshot.Graph
import Flowshot.Pathfind
import Flowshot.Codeflow.Types
import Flowshot.Codeflow.Analyze
import Flowshot.Codeflow.Zoom
import Flowshot.Runtime.Net
import Flowshot.Runtime.Tui
import Flowshot.Runtime.Mcp

namespace Flowshot.Runtime.Server

open Lean (Json ToJson toJson)
open Std.Net
open Std.Internal.UV.TCP
open Flowshot.Graph
open Flowshot.Pathfind
open Flowshot.Codeflow.Types
open Flowshot.Codeflow.Analyze
open Flowshot.Codeflow.Zoom
open Flowshot.Runtime.Net
open Flowshot.Runtime.Tui
open Flowshot.Runtime.Mcp

private def contentTypeFor (path : String) : String :=
  let l := path.toLower
  if l.endsWith ".html" then "text/html; charset=utf-8"
  else if l.endsWith ".js" || l.endsWith ".mjs" then "text/javascript; charset=utf-8"
  else if l.endsWith ".css" then "text/css; charset=utf-8"
  else if l.endsWith ".json" then "application/json; charset=utf-8"
  else if l.endsWith ".png" then "image/png"
  else if l.endsWith ".svg" then "image/svg+xml"
  else if l.endsWith ".woff2" then "font/woff2"
  else if l.endsWith ".ico" then "image/x-icon"
  else if l.endsWith ".txt" then "text/plain; charset=utf-8"
  else "application/octet-stream"

private def httpResponse (status : Nat) (reason ctype : String) (body : ByteArray) : ByteArray :=
  let hdr :=
    s!"HTTP/1.1 {status} {reason}\r\n" ++
    s!"Content-Type: {ctype}\r\n" ++
    s!"Content-Length: {body.size}\r\n" ++
    "Cache-Control: no-cache\r\n" ++
    "Connection: close\r\n\r\n"
  hdr.toUTF8 ++ body

private def jsonResponse (status : Nat) (reason : String) (j : Json) : ByteArray :=
  httpResponse status reason "application/json; charset=utf-8" j.compress.toUTF8

private def parseQueryParams (query : String) : List (String × String) :=
  if query.isEmpty then []
  else (query.splitOn "&").filterMap fun pair =>
    match pair.splitOn "=" with
    | k :: v :: rest => some (k, String.intercalate "=" (v :: rest))
    | _ => none

private def urlDecodeBasic (s : String) : String :=
  s.replace "%2F" "/" |>.replace "%2f" "/" |>.replace "%3A" ":" |>.replace "%3a" ":"
   |>.replace "%23" "#" |>.replace "%20" " " |>.replace "%2C" "," |>.replace "%2c" ","
   |>.replace "+" " "

private def parseRequestTarget (reqText : String) : String × String × String :=
  let firstLine := (reqText.splitOn "\r\n").headD ""
  let parts := firstLine.splitOn " "
  let method := parts.getD 0 "GET"
  let rawTarget := parts.getD 1 "/"
  match rawTarget.splitOn "?" with
  | p :: q :: _ => (method, p, q)
  | _ => (method, rawTarget, "")

/-- Strict relative-path guard: rejects empty paths, leading slashes, absolute paths,
    NUL bytes, backslashes, and any `.` or `..` path segment. -/
def isSafeRelPath (p : String) : Bool :=
  if p.isEmpty || p.startsWith "/" || p.contains '\\' || p.contains '\x00' then false
  else if (System.FilePath.mk p).isAbsolute then false
  else
    let segs := p.splitOn "/"
    segs.all fun seg => !seg.isEmpty && seg != "." && seg != ".."

/-- Resolve `base / rel` safely, verifying the target exists, is not a directory, and its
    canonical `realPath` stays strictly inside `realPath base`. -/
private def resolveContainedFile (base : System.FilePath) (rel : String) : IO (Option System.FilePath) := do
  if !isSafeRelPath rel then return none
  let cand := base / rel
  if !(← cand.pathExists) then return none
  let isD ← try cand.isDir catch _ => pure true
  if isD then return none
  try
    let realBase := (← IO.FS.realPath base).toString
    let realCand := (← IO.FS.realPath cand).toString
    let prefixBase := if realBase.endsWith "/" then realBase else realBase ++ "/"
    if realCand.startsWith prefixBase then pure (some cand) else pure none
  catch _ =>
    pure none

private def splitCsv (raw : String) : List String :=
  (raw.splitOn ",").filterMap fun item =>
    let t := item.trimAscii.toString
    if t.isEmpty then none else some t

private def resolveOrKeep (states : List DiscoveredState) (q : String) : StateId :=
  (resolveStateQuery states q).getD q

private def handlePathQueryJson (outDir : System.FilePath) (fromQ toQ : String)
    (allMode : Bool) (mustQs avoidQs avoidActions : List String)
    (maxDepth? : Option Nat) (maxPaths : Nat) : IO (Nat × Json) := do
  let bundle ← loadGraphBundle outDir
  let startId :=
    if fromQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
    else resolveOrKeep bundle.states fromQ
  let goalId := resolveOrKeep bundle.states toQ
  let maxDepth := maxDepth?.getD (max bundle.transitions.length 32)
  if startId.isEmpty || goalId.isEmpty then
    pure (400, Json.mkObj [("error", toJson "Missing `from` or `to` state parameter")])
  else if allMode then
    let paths := findAllPaths bundle.transitions startId goalId (min maxDepth 12) maxPaths
    pure (200, allPathsToJson startId goalId paths)
  else if !mustQs.isEmpty || !avoidQs.isEmpty || !avoidActions.isEmpty then
    let mustIds := mustQs.map (resolveOrKeep bundle.states)
    let avoidIds := avoidQs.map (resolveOrKeep bundle.states)
    let p? := findConstrainedPath bundle.transitions startId goalId mustIds avoidIds avoidActions maxDepth
    pure (200, pathToJson startId goalId p?)
  else
    let p? := findShortestPath bundle.transitions startId goalId maxDepth
    pure (200, pathToJson startId goalId p?)

/-- Handle a single JSON message over the native RFC 6455 `/ws` WebSocket endpoint. -/
private def handleWsCommand (outDir : System.FilePath) (rawText : String) : IO Json := do
  match Json.parse rawText.trimAscii.toString with
  | .error e => pure (Json.mkObj [("ok", toJson false), ("error", toJson s!"Invalid JSON: {e}")])
  | .ok j =>
      let op := (j.getObjVal? "op").bind Json.getStr? |>.toOption |>.getD "ping"
      try
        match op with
        | "ping" =>
            pure (Json.mkObj [
              ("ok", toJson true),
              ("op", toJson "pong"),
              ("commands", toJson (["ping", "states", "path", "all_paths", "constrained_path", "topology"] : List String))
            ])
        | "states" =>
            let bundle ← loadGraphBundle outDir
            pure (Json.mkObj [
              ("ok", toJson true), ("op", toJson "states"),
              ("states", toJson bundle.states),
              ("transitions", toJson bundle.transitions)
            ])
        | "topology" =>
            let bundle ← loadGraphBundle outDir
            let startQ := (j.getObjVal? "start").bind Json.getStr? |>.toOption |>.getD ""
            let startId :=
              if startQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
              else resolveOrKeep bundle.states startQ
            let topo := analyzeTopology bundle.states bundle.transitions startId
            pure (Json.mkObj [("ok", toJson true), ("op", toJson "topology"), ("result", toJson topo)])
        | "path" | "all_paths" | "constrained_path" =>
            let fromQ := (j.getObjVal? "from").bind Json.getStr? |>.toOption |>.getD ""
            let toQ := (j.getObjVal? "to").bind Json.getStr? |>.toOption |>.getD ""
            let mustQs : List String :=
              match (j.getObjVal? "must").bind Json.getArr? with
              | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
              | .error _ => []
            let avoidQs : List String :=
              match (j.getObjVal? "avoid").bind Json.getArr? with
              | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
              | .error _ => []
            let avoidActions : List String :=
              match (j.getObjVal? "avoidActions").bind Json.getArr? with
              | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
              | .error _ => []
            let maxDepth? := (j.getObjVal? "maxDepth").bind Json.getNat? |>.toOption
            let maxPaths := (j.getObjVal? "maxPaths").bind Json.getNat? |>.toOption |>.getD 16
            let (status, payload) ← handlePathQueryJson outDir fromQ toQ (op == "all_paths")
              mustQs avoidQs avoidActions maxDepth? maxPaths
            pure (Json.mkObj [("ok", toJson (status == 200)), ("op", toJson op), ("result", payload)])
        | other =>
            pure (Json.mkObj [("ok", toJson false), ("error", toJson s!"Unknown WebSocket op: {other}")])
      catch err =>
        pure (Json.mkObj [("ok", toJson false), ("op", toJson op), ("error", toJson (toString err))])

/-- Native RFC 6455 WebSocket server session loop on `/ws` (supports fragmented
    continuation frames and validates UTF-8 safely without panicking). -/
private partial def runWsServerLoop (outDir : System.FilePath) (client : Socket)
    (initialBuf : ByteArray) : IO Unit := do
  let mut buf := initialBuf
  let mut fragBuf := ByteArray.empty
  let mut openConn := true
  while openConn do
    match decodeWsFrame buf with
    | some fr =>
        buf := buf.extract fr.consumed buf.size
        if fr.opcode == 0x1 || fr.opcode == 0x0 then
          fragBuf := fragBuf ++ fr.payload
          if fr.fin then
            let payloadBytes := fragBuf
            fragBuf := ByteArray.empty
            let resp ← match String.fromUTF8? payloadBytes with
              | some txt => handleWsCommand outDir txt
              | none => pure (Json.mkObj [("ok", toJson false), ("error", toJson "Invalid UTF-8 in WebSocket text frame")])
            let outFrame := encodeWsFrame 0x1 resp.compress.toUTF8 false
            let sp ← client.send #[outFrame]
            let _ ← awaitUv sp
        else if fr.opcode == 0x9 then
          let pong := encodeWsFrame 0xA fr.payload false
          let sp ← client.send #[pong]
          let _ ← awaitUv sp
        else if fr.opcode == 0x8 then
          let closeFr := encodeWsFrame 0x8 ByteArray.empty false
          let sp ← client.send #[closeFr]
          let _ ← awaitUv sp
          openConn := false
    | none =>
        let rp ← client.recv? 65536
        match ← awaitUv rp with
        | none => openConn := false
        | some chunk =>
            if chunk.isEmpty then openConn := false
            else buf := buf ++ chunk

private def handleHttpRequest (outDir viewerDir : System.FilePath) (cachedIrRef : IO.Ref (Option CodeflowIR))
    (rawReq : String) (reqBodyBytes : ByteArray := ByteArray.empty) : IO ByteArray := do
  let (method, pathname, query) := parseRequestTarget rawReq
  if method == "POST" && pathname == "/mcp" then
    let bodyStr := bytesToUtf8Safe reqBodyBytes
    match Json.parse bodyStr.trimAscii.toString with
    | .error e =>
        pure (jsonResponse 400 "Bad Request" (Json.mkObj [
          ("jsonrpc", toJson "2.0"), ("id", Json.null),
          ("error", Json.mkObj [("code", toJson (-32700 : Int)), ("message", toJson s!"Parse error: {e}")])
        ]))
    | .ok j =>
        match ← handleJsonRpcMessage j with
        | some resp => pure (jsonResponse 200 "OK" resp)
        | none => pure (httpResponse 202 "Accepted" "application/json; charset=utf-8" ByteArray.empty)
  else if pathname == "/api/manifest" then
    let p := outDir / "manifest.json"
    if ← p.pathExists then
      pure (httpResponse 200 "OK" "application/json; charset=utf-8" (← IO.FS.readBinFile p))
    else
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No manifest.json in output directory")]))
  else if pathname == "/api/qa-report" then
    let p := outDir / "qa-report.json"
    if ← p.pathExists then
      pure (httpResponse 200 "OK" "application/json; charset=utf-8" (← IO.FS.readBinFile p))
    else
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No qa-report.json in output directory")]))
  else if pathname == "/api/states" then
    try
      let bundle ← loadGraphBundle outDir
      pure (jsonResponse 200 "OK" (Json.mkObj [
        ("states", toJson bundle.states), ("transitions", toJson bundle.transitions)
      ]))
    catch err =>
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson (toString err))]))
  else if pathname == "/api/path" then
    try
      let params := parseQueryParams query
      let fromQ := (params.lookup "from").map urlDecodeBasic |>.getD ""
      let toQ := (params.lookup "to").map urlDecodeBasic |>.getD ""
      let allMode := (params.lookup "all").map (fun v => v == "1" || v == "true") |>.getD false
      let mustQs := (params.lookup "must").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
      let avoidQs := (params.lookup "avoid").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
      let avoidActions := (params.lookup "avoidActions").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
      let maxDepth? := (params.lookup "maxDepth").bind String.toNat?
      let maxPaths := ((params.lookup "maxPaths").bind String.toNat?).getD 16
      let (status, body) ← handlePathQueryJson outDir fromQ toQ allMode mustQs avoidQs avoidActions maxDepth? maxPaths
      pure (jsonResponse status (if status == 200 then "OK" else "Bad Request") body)
    catch err =>
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson (toString err))]))
  else if pathname == "/api/topology" then
    try
      let params := parseQueryParams query
      let bundle ← loadGraphBundle outDir
      let startQ := (params.lookup "start").map urlDecodeBasic |>.getD ""
      let startId :=
        if startQ.isEmpty then (bundle.states.head?.map (·.id)).getD ""
        else resolveOrKeep bundle.states startQ
      let topo := analyzeTopology bundle.states bundle.transitions startId
      pure (jsonResponse 200 "OK" (toJson topo))
    catch err =>
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson (toString err))]))
  else if pathname == "/api/code-graph" then
    let p := outDir / "code-graph.json"
    if ← p.pathExists then
      pure (httpResponse 200 "OK" "application/json; charset=utf-8" (← IO.FS.readBinFile p))
    else
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No code-graph.json linked for this crawl")]))
  else if pathname == "/api/code-zoom" then
    let params := parseQueryParams query
    let mode := (params.lookup "mode").getD "code"
    let level := ((params.lookup "level").bind String.toNat?).getD 0
    let focus? := (params.lookup "focus").map urlDecodeBasic |>.bind fun s => if s.isEmpty then none else some s
    let ir? ← do
      match ← cachedIrRef.get with
      | some cached => pure (some cached)
      | none =>
          let cgPath := outDir / "code-graph.json"
          if ← cgPath.pathExists then
            let raw ← IO.FS.readFile cgPath
            match Json.parse raw with
            | .ok j =>
                match (j.getObjVal? "sourceDir").bind Json.getStr? with
                | .ok sd =>
                    let analyzed ← analyzeDirectory sd [outDir.toString]
                    cachedIrRef.set (some analyzed)
                    pure (some analyzed)
                | .error _ => pure none
            | .error _ => pure none
          else pure none
    match ir? with
    | none => pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No code graph available for zoom")]))
    | some ir =>
        let emitted := emitMermaid ir level focus? mode
        pure (jsonResponse 200 "OK" (toJson emitted))
  else if pathname.startsWith "/screens/" || pathname.startsWith "/shots/" then
    let rel :=
      if pathname.startsWith "/screens/" then (pathname.drop 9).toString
      else (pathname.drop 7).toString
    if !isSafeRelPath rel then
      pure (jsonResponse 400 "Bad Request" (Json.mkObj [("error", toJson "Invalid path")]))
    else
      match ← resolveContainedFile (outDir / "screens") rel with
      | some imgPath =>
          pure (httpResponse 200 "OK" (contentTypeFor rel) (← IO.FS.readBinFile imgPath))
      | none =>
          pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "Screenshot not found")]))
  else
    let rel := if pathname == "/" then "index.html" else (pathname.drop 1).toString
    if pathname != "/" && !isSafeRelPath rel && (rel.startsWith "/" || rel.contains '\\' || (rel.splitOn "..").length > 1) then
      pure (jsonResponse 400 "Bad Request" (Json.mkObj [("error", toJson "Invalid path")]))
    else
      let resolved? ← resolveContainedFile viewerDir rel
      let finalPath := resolved?.getD (viewerDir / "index.html")
      if ← finalPath.pathExists then
        pure (httpResponse 200 "OK" (contentTypeFor finalPath.toString) (← IO.FS.readBinFile finalPath))
      else
        let fallbackHtml := "<!doctype html><html><body><h1>flowshot (Lean 4)</h1><p>Viewer assets not built yet. Run <code>vp run --filter @flowshot/viewer build</code>.</p></body></html>"
        pure (httpResponse 200 "OK" "text/html; charset=utf-8" fallbackHtml.toUTF8)

/-- Start the native Lean 4 HTTP/1.1 + RFC 6455 WebSocket viewer & path-finding server
    (Zero-Node, built on Lean 4.37 `Std.Internal.UV.TCP`). -/
def serveViewer (outDir viewerDir : System.FilePath) (port : UInt16 := 4319) : IO Unit := do
  let sock ← Socket.new
  let addr : SocketAddress := .v4 (SocketAddressV4.mk (IPv4Addr.ofParts 127 0 0 1) port)
  sock.bind addr
  sock.listen 128
  let actualAddr ← sock.getSockName
  let boundPort := match actualAddr with | .v4 a => a.port | .v6 a => a.port
  IO.println s!"Viewer: http://127.0.0.1:{boundPort}"
  IO.println s!"WebSocket: ws://127.0.0.1:{boundPort}/ws"
  IO.println s!"MCP HTTP: http://127.0.0.1:{boundPort}/mcp"
  IO.println s!"  output dir : {outDir}"
  IO.println s!"  viewer dir : {viewerDir}"
  (← IO.getStdout).flush
  let cachedIrRef ← IO.mkRef (none : Option CodeflowIR)
  let sep := "\r\n\r\n".toUTF8
  repeat do
    let acceptProm ← sock.accept
    let client ← awaitUv acceptProm
    let _ ← IO.asTask do
      try
        let recvProm ← client.recv? 65536
        match ← awaitUv recvProm with
        | none => pure ()
        | some bytes =>
            -- Split HTTP headers on raw ByteArray BEFORE UTF-8 decoding so pipelined masked
            -- WebSocket frames (arbitrary binary bytes) never trigger UTF-8 decode failures.
            let (hdrBytes, trailing) :=
              match findSubBytes bytes sep 0 with
              | some idx => (bytes.extract 0 idx, bytes.extract (idx + 4) bytes.size)
              | none => (bytes, ByteArray.empty)
            let hdrPart := bytesToUtf8Safe hdrBytes
            let (_, pathname, _) := parseRequestTarget hdrPart
            let hdrs := parseHttpHeaders hdrPart
            let isWsUpgrade :=
              pathname == "/ws" &&
              ((hdrs.lookup "upgrade").map (fun v => v.toLower == "websocket") |>.getD false)
            if isWsUpgrade then
              match hdrs.lookup "sec-websocket-key" with
              | some wsKey =>
                  let upg := wsUpgradeResponse wsKey
                  let sp ← client.send #[upg]
                  let _ ← awaitUv sp
                  runWsServerLoop outDir client trailing
              | none =>
                  let bad := jsonResponse 400 "Bad Request" (Json.mkObj [("error", toJson "Missing Sec-WebSocket-Key")])
                  let sp ← client.send #[bad]
                  let _ ← awaitUv sp
            else
              let contentLen := min (((hdrs.lookup "content-length").bind String.toNat?).getD 0) 4194304
              let mut fullBody := trailing
              let mut reads : Nat := 0
              while fullBody.size < contentLen && reads < 64 do
                reads := reads + 1
                let rp ← client.recv? 65536
                match ← awaitUv rp with
                | none => break
                | some chunk =>
                    if chunk.isEmpty then break
                    fullBody := fullBody ++ chunk
              let respBytes ← handleHttpRequest outDir viewerDir cachedIrRef hdrPart fullBody
              let sendProm ← client.send #[respBytes]
              let _ ← awaitUv sendProm
            let shutProm ← client.shutdown
            let _ ← awaitUv shutProm
            pure ()
      catch _ => pure ()

end Flowshot.Runtime.Server
