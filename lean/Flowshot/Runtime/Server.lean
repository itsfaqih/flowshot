import Std.Net
import Std.Internal.UV.TCP
import Lean.Data.Json
import Flowshot.Runtime.Fs
import Flowshot.Runtime.Net
import Flowshot.Runtime.Engine
import Flowshot.Runtime.Mcp
import Flowshot.Codeflow.FlowDiscovery

namespace Flowshot.Runtime.Server

open Lean (Json ToJson toJson)
open Std.Net
open Std.Internal.UV.TCP
open Flowshot.Runtime.Fs
open Flowshot.Runtime.Net
open Flowshot.Runtime.Engine
open Flowshot.Runtime.Mcp
open Flowshot.Codeflow.FlowDiscovery

private def contentTypeFor (path : String) : String :=
  let l := path.toLower
  if l.endsWith ".html" then "text/html; charset=utf-8"
  else if l.endsWith ".js" || l.endsWith ".mjs" then "text/javascript; charset=utf-8"
  else if l.endsWith ".css" then "text/css; charset=utf-8"
  else if l.endsWith ".json" then "application/json; charset=utf-8"
  else if l.endsWith ".png" then "image/png"
  else if l.endsWith ".mp4" then "video/mp4"
  else if l.endsWith ".webm" then "video/webm"
  else if l.endsWith ".har" then "application/json; charset=utf-8"
  else if l.endsWith ".jsonl" then "application/x-ndjson; charset=utf-8"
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
   |>.replace "%2E" "." |>.replace "%2e" "." |>.replace "%5C" "\\" |>.replace "%5c" "\\"
   |>.replace "+" " "

private def parseRequestTarget (reqText : String) : String × String × String :=
  let firstLine := (reqText.splitOn "\r\n").headD ""
  let parts := firstLine.splitOn " "
  let method := parts.getD 0 "GET"
  let rawTarget := parts.getD 1 "/"
  match rawTarget.splitOn "?" with
  | p :: q :: _ => (method, p, q)
  | _ => (method, rawTarget, "")

private def splitCsv (raw : String) : List String :=
  (raw.splitOn ",").filterMap fun item =>
    let t := item.trimAscii.toString
    if t.isEmpty then none else some t

private def isLocalHostAuthority (authority : String) : Bool :=
  let a := authority.trimAscii.toString.toLower
  match a.splitOn ":" with
  | [h] => h == "127.0.0.1" || h == "localhost"
  | [h, p] => (h == "127.0.0.1" || h == "localhost") && p.toNat?.isSome
  | _ => false

private def isAllowedLocalOrigin (origin : String) : Bool :=
  let o := origin.trimAscii.toString.toLower
  if o.startsWith "http://" then isLocalHostAuthority (o.drop 7).toString
  else if o.startsWith "https://" then isLocalHostAuthority (o.drop 8).toString
  else false

/-- Handle a single JSON message over the native RFC 6455 `/ws` WebSocket endpoint via `EngineContext`. -/
private def handleWsCommand (ctx : EngineContext) (outDir : System.FilePath) (rawText : String) : IO Json := do
  match Json.parse rawText.trimAscii.toString with
  | .error e => pure (Json.mkObj [("ok", toJson false), ("error", toJson s!"Invalid JSON: {e}")])
  | .ok j =>
      let op := (j.getObjVal? "op").bind Json.getStr? |>.toOption |>.getD "ping"
      try
        match op with
        | "ping" =>
            pure (Json.mkObj [
              ("ok", toJson true), ("op", toJson "pong"),
              ("commands", toJson (["ping", "states", "path", "all_paths", "constrained_path", "topology", "code_flows", "trace", "network", "console", "motion", "bugs", "personas"] : List String))
            ])
        | "code_flows" =>
            let focus? := (j.getObjVal? "focusSymbol").bind Json.getStr? |>.toOption
            let maxDepth := (j.getObjVal? "maxCallDepth").bind Json.getNat? |>.toOption |>.getD 6
            let maxNodes := (j.getObjVal? "maxNodes").bind Json.getNat? |>.toOption |>.getD 300
            match ← queryCodeFlowsFromOutDir ctx outDir { focusSymbol? := focus?, maxCallDepth := maxDepth, maxNodes } with
            | some rep => pure (Json.mkObj [("ok", toJson true), ("op", toJson "code_flows"), ("result", toJson rep)])
            | none => pure (Json.mkObj [("ok", toJson false), ("error", toJson "No code graph or algorithm graph available in output directory")])
        | "trace" | "network" | "console" | "motion" | "bugs" =>
            let sec := if op == "trace" then "summary" else op
            let res ← queryTrace ctx {
              traceDir? := some outDir.toString
              sectionName := sec
              status? := (j.getObjVal? "status").bind Json.getStr? |>.toOption
              method? := (j.getObjVal? "method").bind Json.getStr? |>.toOption
              url? := (j.getObjVal? "url").bind Json.getStr? |>.toOption
              failedOnly := (j.getObjVal? "failedOnly").bind Json.getBool? |>.toOption |>.getD false
              level? := (j.getObjVal? "level").bind Json.getStr? |>.toOption
              text? := (j.getObjVal? "text").bind Json.getStr? |>.toOption
              stepIndex? := (j.getObjVal? "stepIndex").bind Json.getNat? |>.toOption
            }
            pure (Json.mkObj [("ok", toJson true), ("op", toJson op), ("result", res)])
        | "personas" =>
            let p := outDir / "persona-matrix.json"
            if ← p.pathExists then
              match Json.parse (← IO.FS.readFile p) with
              | .ok pj => pure (Json.mkObj [("ok", toJson true), ("op", toJson "personas"), ("result", pj)])
              | .error e => pure (Json.mkObj [("ok", toJson false), ("error", toJson e)])
            else
              pure (Json.mkObj [("ok", toJson false), ("error", toJson "No persona-matrix.json in output directory")])
        | "states" =>
            let bundle ← loadGraphBundle outDir
            pure (Json.mkObj [
              ("ok", toJson true), ("op", toJson "states"),
              ("states", toJson bundle.states), ("transitions", toJson bundle.transitions)
            ])
        | "topology" =>
            let startQ := (j.getObjVal? "start").bind Json.getStr? |>.toOption |>.getD ""
            let topo ← queryTopology ctx (some outDir.toString) startQ
            pure (Json.mkObj [("ok", toJson true), ("op", toJson "topology"), ("result", toJson topo)])
        | "path" | "all_paths" | "constrained_path" =>
            let strList (k : String) :=
              match (j.getObjVal? k).bind Json.getArr? with
              | .ok arr => arr.toList.filterMap (fun v => v.getStr?.toOption)
              | .error _ => []
            let (_, payload) ← queryPath ctx {
              outDir? := some outDir.toString
              fromQ := (j.getObjVal? "from").bind Json.getStr? |>.toOption |>.getD ""
              toQ := (j.getObjVal? "to").bind Json.getStr? |>.toOption |>.getD ""
              allMode := op == "all_paths"
              mustQs := strList "must"
              avoidQs := strList "avoid"
              avoidActions := strList "avoidActions"
              maxDepth? := (j.getObjVal? "maxDepth").bind Json.getNat? |>.toOption
              maxPaths := (j.getObjVal? "maxPaths").bind Json.getNat? |>.toOption |>.getD 16
            }
            pure (Json.mkObj [("ok", toJson true), ("op", toJson op), ("result", payload)])
        | other =>
            pure (Json.mkObj [("ok", toJson false), ("error", toJson s!"Unknown WebSocket op: {other}")])
      catch err =>
        pure (Json.mkObj [("ok", toJson false), ("op", toJson op), ("error", toJson (toString err))])

/-- Native RFC 6455 WebSocket server session loop on `/ws` (supports fragmented
    continuation frames and validates UTF-8 safely without panicking). -/
private partial def runWsServerLoop (ctx : EngineContext) (outDir : System.FilePath) (client : Socket)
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
              | some txt => handleWsCommand ctx outDir txt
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

private def handleHttpRequest (ctx : EngineContext) (outDir viewerDir : System.FilePath)
    (rawReq : String) (hdrs : List (String × String) := [])
    (reqBodyBytes : ByteArray := ByteArray.empty) : IO ByteArray := do
  let (method, pathname, query) := parseRequestTarget rawReq
  if method == "POST" && pathname == "/mcp" then
    -- Enforce MCP Streamable HTTP Transport security: validate Host, Origin, JSON Content-Type, and read-only scope
    let hostOk := match hdrs.lookup "host" with
      | some h => isLocalHostAuthority h
      | none => false
    if !hostOk then
      return jsonResponse 403 "Forbidden" (Json.mkObj [("error", toJson "Forbidden Host header on /mcp")])
    if let some orig := hdrs.lookup "origin" then
      if !isAllowedLocalOrigin orig then
        return jsonResponse 403 "Forbidden" (Json.mkObj [("error", toJson "Forbidden Origin header on /mcp")])
    let ctype := (hdrs.lookup "content-type").getD "" |>.trimAscii.toString.toLower
    if !ctype.startsWith "application/json" then
      return jsonResponse 415 "Unsupported Media Type" (Json.mkObj [("error", toJson "POST /mcp requires Content-Type: application/json")])
    let bodyStr := bytesToUtf8Safe reqBodyBytes
    match Json.parse bodyStr.trimAscii.toString with
    | .error e =>
        pure (jsonResponse 400 "Bad Request" (Json.mkObj [
          ("jsonrpc", toJson "2.0"), ("id", Json.null),
          ("error", Json.mkObj [("code", toJson (-32700 : Int)), ("message", toJson s!"Parse error: {e}")])
        ]))
    | .ok j =>
        match ← handleJsonRpcMessage ctx j true with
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
      let (_, body) ← queryPath ctx {
        outDir? := some outDir.toString
        fromQ := (params.lookup "from").map urlDecodeBasic |>.getD ""
        toQ := (params.lookup "to").map urlDecodeBasic |>.getD ""
        allMode := (params.lookup "all").map (fun v => v == "1" || v == "true") |>.getD false
        mustQs := (params.lookup "must").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
        avoidQs := (params.lookup "avoid").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
        avoidActions := (params.lookup "avoidActions").map (fun v => splitCsv (urlDecodeBasic v)) |>.getD []
        maxDepth? := (params.lookup "maxDepth").bind String.toNat?
        maxPaths := ((params.lookup "maxPaths").bind String.toNat?).getD 16
      }
      pure (jsonResponse 200 "OK" body)
    catch err =>
      let msg := toString err
      let status := if (msg.splitOn "Missing").length > 1 then 400 else 404
      pure (jsonResponse status (if status == 400 then "Bad Request" else "Not Found") (Json.mkObj [("error", toJson msg)]))
  else if pathname == "/api/topology" then
    try
      let params := parseQueryParams query
      let startQ := (params.lookup "start").map urlDecodeBasic |>.getD ""
      let topo ← queryTopology ctx (some outDir.toString) startQ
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
    match ← queryCodeZoomFromOutDir ctx outDir mode level focus? with
    | none => pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No code graph available for zoom")]))
    | some emitted => pure (jsonResponse 200 "OK" (toJson emitted))
  else if pathname == "/api/code-flows" then
    let params := parseQueryParams query
    let focus? := (params.lookup "focus").map urlDecodeBasic |>.bind fun s => if s.isEmpty then none else some s
    let maxDepth := ((params.lookup "depth").bind String.toNat?).getD 6
    let maxNodes := ((params.lookup "maxNodes").bind String.toNat?).getD 300
    let fmt := (params.lookup "format").getD "json"
    match ← queryCodeFlowsFromOutDir ctx outDir { focusSymbol? := focus?, maxCallDepth := maxDepth, maxNodes } with
    | none => pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No code graph available for algorithm discovery")]))
    | some rep =>
        if fmt == "mermaid" then
          pure (httpResponse 200 "OK" "text/plain; charset=utf-8" (emitAlgorithmMermaid rep maxNodes).toUTF8)
        else
          pure (jsonResponse 200 "OK" (toJson rep))
  else if pathname == "/api/trace" || pathname == "/api/trace/network" ||
          pathname == "/api/trace/console" || pathname == "/api/trace/motion" ||
          pathname == "/api/trace/bugs" then
    try
      let params := parseQueryParams query
      let sec :=
        if pathname == "/api/trace/network" then "network"
        else if pathname == "/api/trace/console" then "console"
        else if pathname == "/api/trace/motion" then "motion"
        else if pathname == "/api/trace/bugs" then "bugs"
        else (params.lookup "section").getD "summary"
      let res ← queryTrace ctx {
        traceDir? := some outDir.toString
        sectionName := sec
        status? := (params.lookup "status").map urlDecodeBasic
        method? := (params.lookup "method").map urlDecodeBasic
        url? := (params.lookup "url").map urlDecodeBasic
        failedOnly := (params.lookup "failed").map (fun v => v == "1" || v == "true") |>.getD false
        level? := (params.lookup "level").map urlDecodeBasic
        text? := (params.lookup "q").map urlDecodeBasic
        stepIndex? := (params.lookup "step").bind String.toNat?
      }
      pure (jsonResponse 200 "OK" res)
    catch err =>
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson (toString err))]))
  else if pathname == "/api/personas" then
    let p := outDir / "persona-matrix.json"
    if ← p.pathExists then
      pure (httpResponse 200 "OK" "application/json; charset=utf-8" (← IO.FS.readBinFile p))
    else
      pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "No persona-matrix.json in output directory")]))
  else if pathname.startsWith "/media/" then
    let rel := urlDecodeBasic (pathname.drop 7).toString
    if !isSafeRelPath rel then
      pure (jsonResponse 400 "Bad Request" (Json.mkObj [("error", toJson "Invalid path")]))
    else
      let resolved? ← do
        match ← resolveContainedFile (outDir / "media") rel with
        | some p => pure (some p)
        | none => resolveContainedFile (outDir / "trace" / "media") rel
      match resolved? with
      | some fp => pure (httpResponse 200 "OK" (contentTypeFor rel) (← IO.FS.readBinFile fp))
      | none => pure (jsonResponse 404 "Not Found" (Json.mkObj [("error", toJson "Media file not found")]))
  else if pathname.startsWith "/screens/" || pathname.startsWith "/shots/" then
    let rel := urlDecodeBasic (
      if pathname.startsWith "/screens/" then (pathname.drop 9).toString
      else (pathname.drop 7).toString)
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

/-- Start the native Lean 4 HTTP/1.1 + RFC 6455 WebSocket + Streamable HTTP MCP server
    (Zero-Node, built on Lean 4.37 `Std.Internal.UV.TCP`). -/
def serveViewer (outDir viewerDir : System.FilePath) (port : UInt16 := 4319) : IO Unit := do
  let ctx ← createContext (some outDir)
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
              -- Enforce CSWSH protection on `/ws`: validate local Host and local Origin (when present)
              let wsHostOk := match hdrs.lookup "host" with
                | some h => isLocalHostAuthority h
                | none => false
              let wsOriginOk := match hdrs.lookup "origin" with
                | some orig => isAllowedLocalOrigin orig
                | none => true
              if !wsHostOk || !wsOriginOk then
                let forb := jsonResponse 403 "Forbidden" (Json.mkObj [("error", toJson "Forbidden Host or Origin header on /ws")])
                let sp ← client.send #[forb]
                let _ ← awaitUv sp
              else
                match hdrs.lookup "sec-websocket-key" with
                | some wsKey =>
                    let upg := wsUpgradeResponse wsKey
                    let sp ← client.send #[upg]
                    let _ ← awaitUv sp
                    runWsServerLoop ctx outDir client trailing
                | none =>
                    let bad := jsonResponse 400 "Bad Request" (Json.mkObj [("error", toJson "Missing Sec-WebSocket-Key")])
                    let sp ← client.send #[bad]
                    let _ ← awaitUv sp
            else
              let maxBodyBytes : Nat := 4194304
              let rawContentLen := ((hdrs.lookup "content-length").bind String.toNat?).getD 0
              if rawContentLen > maxBodyBytes then
                let tooBig := jsonResponse 413 "Payload Too Large" (Json.mkObj [("error", toJson "Request body exceeds 4 MB limit")])
                let sp ← client.send #[tooBig]
                let _ ← awaitUv sp
              else
                let mut fullBody := trailing
                let mut reads : Nat := 0
                while fullBody.size < rawContentLen && reads < 4096 do
                  reads := reads + 1
                  let rp ← client.recv? 65536
                  match ← awaitUv rp with
                  | none => break
                  | some chunk =>
                      if chunk.isEmpty then break
                      fullBody := fullBody ++ chunk
                let exactBody :=
                  if rawContentLen > 0 && fullBody.size > rawContentLen then
                    fullBody.extract 0 rawContentLen
                  else fullBody
                let respBytes ← handleHttpRequest ctx outDir viewerDir hdrPart hdrs exactBody
                let sendProm ← client.send #[respBytes]
                let _ ← awaitUv sendProm
            let shutProm ← client.shutdown
            let _ ← awaitUv shutProm
            pure ()
      catch _ => pure ()

end Flowshot.Runtime.Server
