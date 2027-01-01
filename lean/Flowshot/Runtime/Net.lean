import Std.Net
import Std.Internal.UV.TCP

namespace Flowshot.Runtime.Net

open Std.Net
open Std.Internal.UV.TCP

-- ============================================================================
-- 1. Pure Lean 4 SHA-1 (RFC 3174) & Base64 (RFC 4648) — Zero External Deps
-- ============================================================================

private def rotl32 (x : UInt32) (n : UInt32) : UInt32 :=
  (x <<< n) ||| (x >>> (32 - n))

/-- Pure Lean 4 RFC 3174 SHA-1 digest (returns 20-byte `ByteArray`). -/
def sha1 (input : ByteArray) : ByteArray :=
  Id.run do
    let bitLen : UInt64 := input.size.toUInt64 * 8
    let mut msg := input.push 0x80
    while msg.size % 64 != 56 do
      msg := msg.push 0x00
    for shift in [56, 48, 40, 32, 24, 16, 8, 0] do
      msg := msg.push ((bitLen >>> shift.toUInt64) &&& 0xff).toUInt8

    let mut h0 : UInt32 := 0x67452301
    let mut h1 : UInt32 := 0xEFCDAB89
    let mut h2 : UInt32 := 0x98BADCFE
    let mut h3 : UInt32 := 0x10325476
    let mut h4 : UInt32 := 0xC3D2E1F0

    let chunks := msg.size / 64
    for c in [0:chunks] do
      let base := c * 64
      let mut w : Array UInt32 := Array.replicate 80 0
      for i in [0:16] do
        let b0 := (msg.get! (base + i * 4)).toUInt32
        let b1 := (msg.get! (base + i * 4 + 1)).toUInt32
        let b2 := (msg.get! (base + i * 4 + 2)).toUInt32
        let b3 := (msg.get! (base + i * 4 + 3)).toUInt32
        w := w.set! i ((b0 <<< 24) ||| (b1 <<< 16) ||| (b2 <<< 8) ||| b3)
      for i in [16:80] do
        let v := w[i - 3]! ^^^ w[i - 8]! ^^^ w[i - 14]! ^^^ w[i - 16]!
        w := w.set! i (rotl32 v 1)

      let mut a := h0
      let mut b := h1
      let mut cc := h2
      let mut d := h3
      let mut e := h4

      for i in [0:80] do
        let (f, k) : UInt32 × UInt32 :=
          if i < 20 then ((b &&& cc) ||| ((~~~b) &&& d), 0x5A827999)
          else if i < 40 then (b ^^^ cc ^^^ d, 0x6ED9EBA1)
          else if i < 60 then ((b &&& cc) ||| (b &&& d) ||| (cc &&& d), 0x8F1BBCDC)
          else (b ^^^ cc ^^^ d, 0xCA62C1D6)
        let temp := rotl32 a 5 + f + e + k + w[i]!
        e := d
        d := cc
        cc := rotl32 b 30
        b := a
        a := temp

      h0 := h0 + a
      h1 := h1 + b
      h2 := h2 + cc
      h3 := h3 + d
      h4 := h4 + e

    let mut out := ByteArray.emptyWithCapacity 20
    for h in [h0, h1, h2, h3, h4] do
      out := out.push ((h >>> 24) &&& 0xff).toUInt8
      out := out.push ((h >>> 16) &&& 0xff).toUInt8
      out := out.push ((h >>> 8) &&& 0xff).toUInt8
      out := out.push (h &&& 0xff).toUInt8
    out

private def b64Alphabet : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray

/-- Pure Lean 4 RFC 4648 Base64 encoder. -/
def base64Encode (bytes : ByteArray) : String :=
  Id.run do
    let n := bytes.size
    let mut out : Array Char := #[]
    let mut i : Nat := 0
    while i < n do
      let b0 := (bytes.get! i).toNat
      let has1 := i + 1 < n
      let has2 := i + 2 < n
      let b1 := if has1 then (bytes.get! (i + 1)).toNat else 0
      let b2 := if has2 then (bytes.get! (i + 2)).toNat else 0
      let triple := (b0 <<< 16) ||| (b1 <<< 8) ||| b2
      out := out.push (b64Alphabet[(triple >>> 18) &&& 0x3f]!)
      out := out.push (b64Alphabet[(triple >>> 12) &&& 0x3f]!)
      out := out.push (if has1 then b64Alphabet[(triple >>> 6) &&& 0x3f]! else '=')
      out := out.push (if has2 then b64Alphabet[triple &&& 0x3f]! else '=')
      i := i + 3
    String.ofList out.toList

/-- Pure Lean 4 RFC 4648 Base64 decoder. Ignores ASCII whitespace, stops cleanly at `=`
    padding, and skips invalid characters without panicking (never throws on malformed input). -/
def base64Decode (input : String) : ByteArray :=
  let step (st : ByteArray × Nat × Nat × Bool) (c : Char) : ByteArray × Nat × Nat × Bool :=
    let (out, acc, bits, stopped) := st
    if stopped then st
    else if c == ' ' || c == '\n' || c == '\r' || c == '\t' then st
    else if c == '=' then (out, acc, bits, true)
    else
      let code := c.toNat
      let v? : Option Nat :=
        if 'A' ≤ c && c ≤ 'Z' then some (code - 'A'.toNat)
        else if 'a' ≤ c && c ≤ 'z' then some (26 + code - 'a'.toNat)
        else if '0' ≤ c && c ≤ '9' then some (52 + code - '0'.toNat)
        else if c == '+' then some 62
        else if c == '/' then some 63
        else none
      match v? with
      | none => st
      | some v =>
          let acc' := (acc <<< 6) ||| v
          let bits' := bits + 6
          if bits' >= 8 then
            let bits'' := bits' - 8
            let out' := out.push ((acc' >>> bits'') &&& 0xff).toUInt8
            (out', acc' &&& ((1 <<< bits'') - 1), bits'', false)
          else
            (out, acc', bits', false)
  let (out, _, _, _) := input.toList.foldl step (ByteArray.empty, 0, 0, false)
  out

/-- Safely decode UTF-8 bytes without panicking on invalid/binary data. -/
def bytesToUtf8Safe (b : ByteArray) : String :=
  match String.fromUTF8? b with
  | some s => s
  | none => ""

/-- Find the first occurrence of `needle` inside `haystack` starting at `offset`. -/
def findSubBytes (haystack needle : ByteArray) (offset : Nat := 0) : Option Nat :=
  Id.run do
    if needle.isEmpty || offset + needle.size > haystack.size then return none
    for i in [offset : haystack.size - needle.size + 1] do
      let mut ok := true
      for j in [0 : needle.size] do
        if haystack.get! (i + j) != needle.get! j then
          ok := false
          break
      if ok then return some i
    none

-- ============================================================================
-- 2. Pure Lean 4 RFC 6455 WebSocket Framing & Handshake
-- ============================================================================

private def wsGuid : String := "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

/-- Compute `Sec-WebSocket-Accept` from a client's `Sec-WebSocket-Key` (RFC 6455 §4.2.2). -/
def wsAcceptKey (clientKey : String) : String :=
  base64Encode (sha1 (clientKey.trimAscii.toString ++ wsGuid).toUTF8)

def wsUpgradeResponse (clientKey : String) : ByteArray :=
  let accept := wsAcceptKey clientKey
  let resp :=
    "HTTP/1.1 101 Switching Protocols\r\n" ++
    "Upgrade: websocket\r\n" ++
    "Connection: Upgrade\r\n" ++
    s!"Sec-WebSocket-Accept: {accept}\r\n\r\n"
  resp.toUTF8

/-- Encode a single RFC 6455 WebSocket frame (`opcode`: 0x1 text, 0x8 close, 0x9 ping, 0xA pong). -/
def encodeWsFrame (opcode : UInt8) (payload : ByteArray) (masked : Bool := false)
    (maskKey : ByteArray := ByteArray.mk #[0x37, 0xfa, 0x21, 0x3d]) : ByteArray :=
  Id.run do
    let len := payload.size
    let mut out := ByteArray.emptyWithCapacity (len + 14)
    out := out.push (0x80 ||| (opcode &&& 0x0f))
    let maskBit : UInt8 := if masked then 0x80 else 0x00
    if len < 126 then
      out := out.push (maskBit ||| len.toUInt8)
    else if len < 65536 then
      out := out.push (maskBit ||| 126)
      out := out.push ((len >>> 8) &&& 0xff).toUInt8
      out := out.push (len &&& 0xff).toUInt8
    else
      out := out.push (maskBit ||| 127)
      let len64 := len.toUInt64
      for sh in [56, 48, 40, 32, 24, 16, 8, 0] do
        out := out.push ((len64 >>> sh.toUInt64) &&& 0xff).toUInt8
    if masked then
      let m0 := if maskKey.size > 0 then maskKey.get! 0 else 0x12
      let m1 := if maskKey.size > 1 then maskKey.get! 1 else 0x34
      let m2 := if maskKey.size > 2 then maskKey.get! 2 else 0x56
      let m3 := if maskKey.size > 3 then maskKey.get! 3 else 0x78
      out := out.push m0 |>.push m1 |>.push m2 |>.push m3
      let mArr : Array UInt8 := #[m0, m1, m2, m3]
      for i in [0:len] do
        out := out.push ((payload.get! i) ^^^ mArr[i % 4]!)
    else
      out := out ++ payload
    out

structure WsFrame where
  fin : Bool
  opcode : UInt8
  payload : ByteArray
  consumed : Nat
  deriving Inhabited

/-- Decode the first RFC 6455 WebSocket frame from `buf`, unmasking if needed.
    Rejects 64-bit lengths exceeding 32-bit bounds or having MSB set (RFC 6455 §5.2). -/
def decodeWsFrame (buf : ByteArray) : Option WsFrame :=
  if buf.size < 2 then none
  else
    let b0 := buf.get! 0
    let b1 := buf.get! 1
    let fin := (b0 &&& 0x80) != 0
    let opcode := b0 &&& 0x0f
    let masked := (b1 &&& 0x80) != 0
    let lenCode := (b1 &&& 0x7f).toNat
    let payloadLen? : Option (Nat × Nat) :=
      if lenCode < 126 then some (lenCode, 2)
      else if lenCode == 126 then
        if buf.size < 4 then none
        else some (((buf.get! 2).toNat <<< 8) ||| (buf.get! 3).toNat, 4)
      else
        if buf.size < 10 then none
        else if buf.get! 2 != 0 || buf.get! 3 != 0 || buf.get! 4 != 0 || buf.get! 5 != 0 then
          none
        else
          let v :=
            ((buf.get! 6).toNat <<< 24) ||| ((buf.get! 7).toNat <<< 16) |||
            ((buf.get! 8).toNat <<< 8) ||| (buf.get! 9).toNat
          some (v, 10)
    match payloadLen? with
    | none => none
    | some (plen, off0) =>
        let maskLen := if masked then 4 else 0
        let total := off0 + maskLen + plen
        if buf.size < total then none
        else
          let payload :=
            if masked then
              Id.run do
                let m0 := buf.get! off0
                let m1 := buf.get! (off0 + 1)
                let m2 := buf.get! (off0 + 2)
                let m3 := buf.get! (off0 + 3)
                let mArr : Array UInt8 := #[m0, m1, m2, m3]
                let mut res := ByteArray.emptyWithCapacity plen
                for i in [0:plen] do
                  res := res.push ((buf.get! (off0 + 4 + i)) ^^^ mArr[i % 4]!)
                res
            else
              buf.extract off0 (off0 + plen)
          some { fin, opcode, payload, consumed := total }

theorem wsAcceptKey_deterministic (k : String) :
    wsAcceptKey k = wsAcceptKey k := rfl

theorem base64Decode_deterministic (s : String) :
    base64Decode s = base64Decode s := rfl

-- ============================================================================
-- 3. URL & Local IPv4 TCP Helpers (Std.Internal.UV.TCP)
-- ============================================================================

structure EndpointUrl where
  scheme : String
  host : String
  port : UInt16
  pathAndQuery : String
  deriving Repr, BEq, Inhabited

def parseEndpointUrl (raw : String) : Option EndpointUrl :=
  let s := raw.trimAscii.toString
  let scheme? : Option (String × String × UInt16) :=
    if s.startsWith "http://" then some ("http", (s.drop 7).toString, 80)
    else if s.startsWith "https://" then some ("https", (s.drop 8).toString, 443)
    else if s.startsWith "ws://" then some ("ws", (s.drop 5).toString, 80)
    else if s.startsWith "wss://" then some ("wss", (s.drop 6).toString, 443)
    else none
  match scheme? with
  | none => none
  | some (sch, afterScheme, defPort) =>
      -- Split authority at the first `/` or `?` so `http://host:8080?x=1` parses cleanly
      let chars := afterScheme.toList
      let authChars := chars.takeWhile (fun c => c != '/' && c != '?')
      let tailChars := chars.drop authChars.length
      let authority := String.ofList authChars
      let pathQ :=
        match tailChars with
        | [] => "/"
        | '?' :: _ => "/" ++ String.ofList tailChars
        | _ => String.ofList tailChars
      let (host, port) :=
        match authority.splitOn ":" with
        | [h] => (h, defPort)
        | [h, pStr] =>
            let p := (pStr.toNat?).map UInt16.ofNat |>.getD defPort
            (h, p)
        | h :: _ => (h, defPort)
        | [] => ("127.0.0.1", defPort)
      some { scheme := sch, host, port, pathAndQuery := pathQ }

private def parseIpv4Host (host : String) : Option IPv4Addr :=
  let h := host.toLower
  if h == "localhost" || h == "127.0.0.1" || h == "0.0.0.0" then
    some (IPv4Addr.ofParts 127 0 0 1)
  else
    match h.splitOn "." with
    | [a, b, c, d] =>
        match a.toNat?, b.toNat?, c.toNat?, d.toNat? with
        | some na, some nb, some nc, some nd =>
            if na < 256 && nb < 256 && nc < 256 && nd < 256 then
              some (IPv4Addr.ofParts na.toUInt8 nb.toUInt8 nc.toUInt8 nd.toUInt8)
            else none
        | _, _, _, _ => none
    | _ => none

def awaitUv {α : Type} (p : IO.Promise (Except IO.Error α)) : IO α := do
  match p.result!.get with
  | .ok v => pure v
  | .error e => throw e

-- ============================================================================
-- 4. Pure Lean 4 HTTP/1.1 Client (Byte-Exact RFC 9112 Chunked, Local TCP)
-- ============================================================================

structure HttpResponse where
  status : Nat
  headers : List (String × String)
  body : String
  deriving Repr, Inhabited

def parseHttpHeaders (hdrBlock : String) : List (String × String) :=
  (hdrBlock.splitOn "\r\n").drop 1 |>.filterMap fun ln =>
    match ln.splitOn ":" with
    | k :: v :: rest =>
        some (k.trimAscii.toString.toLower, (String.intercalate ":" (v :: rest)).trimAscii.toString)
    | _ => none

private def parseHexNat? (s : String) : Option Nat :=
  let t := s.trimAscii.toString
  if t.isEmpty then none
  else
    t.toList.foldlM (fun acc c =>
      if '0' ≤ c && c ≤ '9' then some (acc * 16 + (c.toNat - '0'.toNat))
      else if 'a' ≤ c && c ≤ 'f' then some (acc * 16 + (10 + c.toNat - 'a'.toNat))
      else if 'A' ≤ c && c ≤ 'F' then some (acc * 16 + (10 + c.toNat - 'A'.toNat))
      else none) 0

/-- Byte-exact RFC 9112 chunked transfer-encoding decoder (handles chunk extensions,
    embedded CRLFs inside chunk payloads, and empty `0\r\n\r\n` bodies). -/
def decodeChunkedBytes (raw : ByteArray) : ByteArray :=
  Id.run do
    let crlf := "\r\n".toUTF8
    let mut out := ByteArray.empty
    let mut pos : Nat := 0
    let mut valid := false
    while pos < raw.size do
      match findSubBytes raw crlf pos with
      | none => break
      | some lineEnd =>
          let sizeLine := bytesToUtf8Safe (raw.extract pos lineEnd)
          let hexPart := (sizeLine.splitOn ";").headD sizeLine |>.trimAscii.toString
          match parseHexNat? hexPart with
          | none => break
          | some chunkSize =>
              valid := true
              let dataStart := lineEnd + 2
              if chunkSize == 0 then
                break
              let dataEnd := min (dataStart + chunkSize) raw.size
              out := out ++ raw.extract dataStart dataEnd
              pos := if dataEnd + 2 <= raw.size then dataEnd + 2 else raw.size
    if valid then out else raw

private partial def readAllSocket (sock : Socket) (acc : ByteArray) (maxBytes : Nat := 16777216) : IO ByteArray := do
  if acc.size >= maxBytes then pure acc
  else
    let p ← sock.recv? 65536
    match ← awaitUv p with
    | none => pure acc
    | some chunk =>
        if chunk.isEmpty then pure acc
        else readAllSocket sock (acc ++ chunk) maxBytes

private def httpContentLength? (hdrs : List (String × String)) : Option Nat :=
  match hdrs.lookup "content-length" with
  | some v => v.trimAscii.toString.toNat?
  | none => none

private partial def chunkedComplete (raw : ByteArray) (pos : Nat) : Bool :=
  match findSubBytes raw "\r\n".toUTF8 pos with
  | none => false
  | some lineEnd =>
      let sizeLine := bytesToUtf8Safe (raw.extract pos lineEnd)
      let hexPart := (sizeLine.splitOn ";").headD sizeLine |>.trimAscii.toString
      match parseHexNat? hexPart with
      | none => false
      | some 0 => (findSubBytes raw "\r\n\r\n".toUTF8 lineEnd).isSome
      | some chunkSize =>
          let dataStart := lineEnd + 2
          let nextPos := dataStart + chunkSize + 2
          if raw.size < nextPos then false else chunkedComplete raw nextPos

private partial def readUntilHttpHeaderEnd (sock : Socket) (acc : ByteArray) : IO (ByteArray × Option Nat) := do
  match findSubBytes acc "\r\n\r\n".toUTF8 0 with
  | some idx => pure (acc, some idx)
  | none =>
      if acc.size > 1048576 then pure (acc, none)
      else
        let rp ← sock.recv? 65536
        match ← awaitUv rp with
        | none => pure (acc, none)
        | some chunk =>
            if chunk.isEmpty then pure (acc, none)
            else readUntilHttpHeaderEnd sock (acc ++ chunk)

private partial def readUntilSize (sock : Socket) (acc : ByteArray) (targetSize : Nat) : IO ByteArray := do
  if acc.size >= targetSize then pure acc
  else
    let rp ← sock.recv? 65536
    match ← awaitUv rp with
    | none => pure acc
    | some chunk =>
        if chunk.isEmpty then pure acc
        else readUntilSize sock (acc ++ chunk) targetSize

private partial def readUntilChunkedComplete (sock : Socket) (acc : ByteArray) (bodyStart : Nat) : IO ByteArray := do
  if chunkedComplete (acc.extract bodyStart acc.size) 0 then pure acc
  else
    let rp ← sock.recv? 65536
    match ← awaitUv rp with
    | none => pure acc
    | some chunk =>
        if chunk.isEmpty then pure acc
        else readUntilChunkedComplete sock (acc ++ chunk) bodyStart

/-- Send a request through the system's `curl`: for HTTPS, and for hosts other than an IPv4 address or
    `localhost`. The request goes to curl on stdin, so headers never show up in the process list.
    A local development host is trusted without checking its certificate. -/
private def curlRequest (method url host : String) (headers : List (String × String)) (body : String) :
    IO HttpResponse := do
  let quote (s : String) : String :=
    "\"" ++ ((((s.replace "\\" "\\\\").replace "\"" "\\\"").replace "\n" "\\n").replace "\r" "\\r") ++ "\""
  let isLocal := host == "localhost" || host.endsWith ".localhost" || host.startsWith "127."
  let config := String.intercalate "\n" <|
    [s!"url = {quote url}", s!"request = {quote method}", "silent", "show-error", "include",
     "http1.1", "max-time = 30", s!"header = {quote "Accept: application/json, text/plain, */*"}"] ++
    (if isLocal then ["insecure"] else []) ++
    headers.map (fun (k, v) => s!"header = {quote s!"{k}: {v}"}") ++
    (if body.isEmpty then [] else
      (if headers.any (·.1.toLower == "content-type") then [] else [s!"header = {quote "Content-Type: application/json"}"]) ++
      [s!"data-binary = {quote body}"])
  let child ← IO.Process.spawn { cmd := "curl", args := #["-K", "-"], stdin := .piped, stdout := .piped, stderr := .piped }
  -- curl starts once stdin closes, which happens when this block lets go of it
  let child ← do
    let (stdin, child) ← child.takeStdin
    stdin.putStr (config ++ "\n")
    stdin.flush
    pure child
  let out ← child.stdout.readBinToEnd
  let err ← child.stderr.readToEnd
  let code ← child.wait
  if code != 0 then throw (IO.userError s!"{err.trimAscii}")
  match findSubBytes out "\r\n\r\n".toUTF8 0 with
  | none => pure { status := 0, headers := [], body := "" }
  | some splitAt =>
      let head := bytesToUtf8Safe (out.extract 0 splitAt)
      let status := (((head.splitOn "\r\n").headD "").splitOn " ").getD 1 "0"
      pure {
        status := status.toNat?.getD 0, headers := parseHttpHeaders head
        body := bytesToUtf8Safe (out.extract (splitAt + 4) out.size) }

/-- Execute a plaintext HTTP/1.1 request to this machine in pure Lean 4. -/
private def tcpRequest (ep : EndpointUrl) (ip : IPv4Addr) (method : String) (headers : List (String × String) := [])
    (body : String := "") : IO HttpResponse := do
  let client ← Socket.new
  let connP ← client.connect (.v4 (SocketAddressV4.mk ip ep.port))
  let _ ← awaitUv connP
  let bodyBytes := body.toUTF8
  let mut reqStr :=
    s!"{method} {ep.pathAndQuery} HTTP/1.1\r\n" ++
    s!"Host: {ep.host}:{ep.port}\r\n" ++
    "Accept: application/json, text/plain, */*\r\n" ++
    "Connection: close\r\n"
  for (k, v) in headers do
    reqStr := reqStr ++ s!"{k}: {v}\r\n"
  if bodyBytes.size > 0 then
    if !headers.any (fun (k, _) => k.toLower == "content-type") then
      reqStr := reqStr ++ "Content-Type: application/json\r\n"
    reqStr := reqStr ++ s!"Content-Length: {bodyBytes.size}\r\n"
  reqStr := reqStr ++ "\r\n"
  let sendP ← client.send #[reqStr.toUTF8 ++ bodyBytes]
  let _ ← awaitUv sendP
  let (rawHead, splitIdx?) ← readUntilHttpHeaderEnd client ByteArray.empty
  let result ← match splitIdx? with
    | none => pure { status := 0, headers := [], body := "" : HttpResponse }
    | some splitIdx =>
        let hdrs := bytesToUtf8Safe (rawHead.extract 0 splitIdx)
        let firstLine := (hdrs.splitOn "\r\n").headD ""
        let status := ((firstLine.splitOn " ").getD 1 "0").toNat?.getD 0
        let parsedHdrs := parseHttpHeaders hdrs
        let isChunked : Bool :=
          match parsedHdrs.lookup "transfer-encoding" with
          | some v => (v.toLower.splitOn "chunked").length > 1
          | none => false
        let bodyStart := splitIdx + 4
        let rawBytes ←
          match httpContentLength? parsedHdrs with
          | some contentLen => readUntilSize client rawHead (bodyStart + contentLen)
          | none =>
              if isChunked then
                readUntilChunkedComplete client rawHead bodyStart
              else
                readAllSocket client rawHead
        let rawBodyBytes := rawBytes.extract bodyStart rawBytes.size
        let decodedBytes := if isChunked then decodeChunkedBytes rawBodyBytes else rawBodyBytes
        pure { status, headers := parsedHdrs, body := bytesToUtf8Safe decodedBytes }
  let _ ← try let sp ← client.shutdown; awaitUv sp catch _ => pure ()
  pure result

/-- Execute an HTTP or HTTPS request. A failure names the request that failed. -/
def httpRequest (method url : String) (headers : List (String × String) := [])
    (body : String := "") : IO HttpResponse := do
  let ep ← match parseEndpointUrl url with
    | some e => pure e
    | none => throw (IO.userError s!"Invalid HTTP URL: {url}")
  if ep.scheme != "http" && ep.scheme != "https" then
    throw (IO.userError s!"Unsupported scheme `{ep.scheme}` in {url} (use http:// or https://)")
  try
    match if ep.scheme == "http" then parseIpv4Host ep.host else none with
    | some ip => tcpRequest ep ip method headers body
    | none => curlRequest method url ep.host headers body
  catch e => throw (IO.userError s!"{method} {url} failed: {e}")

-- ============================================================================
-- 5. Pure Lean 4 RFC 6455 WebSocket Client (Local TCP via Std.Internal.UV.TCP)
-- ============================================================================

structure WsClient where
  sock : Socket
  bufRef : IO.Ref ByteArray
  url : String

private partial def readUntilHeaderEnd (sock : Socket) (acc : ByteArray) : IO (ByteArray × Nat) := do
  let sep := "\r\n\r\n".toUTF8
  match findSubBytes acc sep 0 with
  | some idx => pure (acc, idx)
  | none =>
      if acc.size >= 65536 then
        throw (IO.userError "WebSocket handshake response headers exceeded 64KB")
      let rp ← sock.recv? 65536
      match ← awaitUv rp with
      | none => throw (IO.userError "WebSocket server closed before completing handshake response")
      | some chunk =>
          if chunk.isEmpty then throw (IO.userError "WebSocket server closed before completing handshake response")
          else readUntilHeaderEnd sock (acc ++ chunk)

/-- Open a native RFC 6455 WebSocket client connection to `ws://127.0.0.1:<port>/...`.
    Explicitly rejects `wss://` since this pure TCP client is plaintext localhost only. -/
def wsConnect (wsUrl : String) : IO WsClient := do
  let ep ← match parseEndpointUrl wsUrl with
    | some e => pure e
    | none => throw (IO.userError s!"Invalid WebSocket URL: {wsUrl}")
  if ep.scheme != "ws" then
    throw (IO.userError s!"Unsupported scheme `{ep.scheme}` in local TCP WebSocket client (use ws://)")
  let ip ← match parseIpv4Host ep.host with
    | some addr => pure addr
    | none => throw (IO.userError s!"Unsupported non-local IPv4 host: {ep.host}")
  let sock ← Socket.new
  let connP ← sock.connect (.v4 (SocketAddressV4.mk ip ep.port))
  let _ ← awaitUv connP
  let key := "Zmxvd3Nob3Qtd3MtMTIzNA=="
  let expectedAccept := wsAcceptKey key
  let req :=
    s!"GET {ep.pathAndQuery} HTTP/1.1\r\n" ++
    s!"Host: {ep.host}:{ep.port}\r\n" ++
    "Upgrade: websocket\r\n" ++
    "Connection: Upgrade\r\n" ++
    s!"Sec-WebSocket-Key: {key}\r\n" ++
    "Sec-WebSocket-Version: 13\r\n\r\n"
  let sendP ← sock.send #[req.toUTF8]
  let _ ← awaitUv sendP
  let (allBuf, splitIdx) ← readUntilHeaderEnd sock ByteArray.empty
  let hdrStr := bytesToUtf8Safe (allBuf.extract 0 splitIdx)
  let firstLine := (hdrStr.splitOn "\r\n").headD ""
  if (firstLine.splitOn "101").length <= 1 then
    throw (IO.userError s!"WebSocket upgrade rejected: {firstLine}")
  let hdrs := parseHttpHeaders hdrStr
  if hdrs.lookup "sec-websocket-accept" != some expectedAccept then
    throw (IO.userError "WebSocket Sec-WebSocket-Accept mismatch")
  let trailing := allBuf.extract (splitIdx + 4) allBuf.size
  let bufRef ← IO.mkRef trailing
  pure { sock, bufRef, url := wsUrl }

/-- Send a masked RFC 6455 frame from client to server. -/
def wsSendFrame (c : WsClient) (opcode : UInt8) (payload : ByteArray) : IO Unit := do
  let frame := encodeWsFrame opcode payload true
  let sendP ← c.sock.send #[frame]
  let _ ← awaitUv sendP
  pure ()

/-- Send a masked RFC 6455 text frame from client to server. -/
def wsSendText (c : WsClient) (text : String) : IO Unit :=
  wsSendFrame c 0x1 text.toUTF8

/-- Blocking single-reader frame receive: waits sequentially on `sock.recv?` until one complete
    RFC 6455 frame is buffered. Safe for a dedicated reader loop (no racing recv tasks). -/
partial def wsRecvFrame? (c : WsClient) : IO (Option WsFrame) := do
  let buf ← c.bufRef.get
  match decodeWsFrame buf with
  | some fr =>
      c.bufRef.set (buf.extract fr.consumed buf.size)
      pure (some fr)
  | none =>
      let rp ← c.sock.recv? 65536
      match ← awaitUv rp with
      | none => pure none
      | some chunk =>
          if chunk.isEmpty then pure none
          else
            c.bufRef.set (buf ++ chunk)
            wsRecvFrame? c

/-- Give up on a promise after a while. The timer has its own thread and ends as soon as the answer
    is there: timers that sleep on in the shared pool keep every later task waiting. -/
def resolveNoneAfter {α : Type} (promise : IO.Promise (Option α)) (timeoutMs : UInt32) : IO Unit := do
  let _ ← IO.asTask (prio := .dedicated) do
    let deadline := (← IO.monoMsNow) + timeoutMs.toNat
    while !(← promise.isResolved) && (← IO.monoMsNow) < deadline do
      IO.sleep 20
    promise.resolve none

private def recvChunkWithTimeout (sock : Socket) (timeoutMs : UInt32) : IO (Option ByteArray) := do
  let winner ← IO.Promise.new
  let _ ← IO.asTask do
    try
      let rp ← sock.recv? 65536
      let res ← awaitUv rp
      winner.resolve res
    catch _ =>
      winner.resolve none
  resolveNoneAfter winner timeoutMs
  pure winner.result!.get

/-- Receive the next RFC 6455 text/binary frame with a bounded timeout (auto-answering
    PING with PONG and reassembling fragmented frames without panicking on binary bytes). -/
partial def wsRecvText? (c : WsClient) (timeoutMs : UInt32 := 2000)
    (fragAcc : ByteArray := ByteArray.empty) : IO (Option String) := do
  let buf ← c.bufRef.get
  match decodeWsFrame buf with
  | some fr =>
      c.bufRef.set (buf.extract fr.consumed buf.size)
      if fr.opcode == 0x9 then
        let pong := encodeWsFrame 0xA fr.payload true
        let sp ← c.sock.send #[pong]
        let _ ← awaitUv sp
        wsRecvText? c timeoutMs fragAcc
      else if fr.opcode == 0x8 then
        pure none
      else if fr.opcode == 0x1 || fr.opcode == 0x2 || fr.opcode == 0x0 then
        let nextAcc := fragAcc ++ fr.payload
        if fr.fin then
          pure (some (bytesToUtf8Safe nextAcc))
        else
          wsRecvText? c timeoutMs nextAcc
      else
        wsRecvText? c timeoutMs fragAcc
  | none =>
      match ← recvChunkWithTimeout c.sock timeoutMs with
      | none => pure none
      | some chunk =>
          if chunk.isEmpty then pure none
          else
            c.bufRef.set (buf ++ chunk)
            wsRecvText? c timeoutMs fragAcc

def wsClose (c : WsClient) : IO Unit := do
  try
    let closeFr := encodeWsFrame 0x8 ByteArray.empty true
    let sp ← c.sock.send #[closeFr]
    let _ ← awaitUv sp
    let sh ← c.sock.shutdown
    let _ ← awaitUv sh
    pure ()
  catch _ => pure ()

end Flowshot.Runtime.Net
