import Flowshot.Tree

namespace Flowshot.UrlPattern

open Flowshot.Tree

inductive Segment where
  | literal (value : String)
  | param (isId : Bool)
  deriving Repr, BEq, Inhabited

structure UrlPattern where
  segments : List Segment
  queryKeys : List String
  deriving Repr, BEq, Inhabited

structure ParsedUrl where
  scheme : String
  origin : String
  pathname : String
  queryKeys : List String
  queryRaw : String
  hash : String
  deriving Repr, BEq, Inhabited

private def isHexChar (c : Char) : Bool :=
  c.isDigit || ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F')

private def isWordOrDash (c : Char) : Bool :=
  c.isAlpha || c.isDigit || c == '_' || c == '-'

private def isUuidChars (cs : List Char) : Bool :=
  if cs.length != 36 then false
  else
    let rec check (idx : Nat) : List Char → Bool
      | [] => true
      | c :: rest =>
          let ok :=
            if idx == 8 || idx == 13 || idx == 18 || idx == 23 then c == '-'
            else isHexChar c
          ok && check (idx + 1) rest
    check 0 cs

/-- True when a path segment looks like an auto-generated ID (integer, date/dash code, UUID,
    8+ hex chars, or 16+ alphanumeric-with-digit token). -/
def looksLikeId (segment : String) : Bool :=
  let cs := segment.toList
  if cs.isEmpty then false
  else if cs.all Char.isDigit then true
  else if cs.length >= 6 && cs.all (fun c => c.isDigit || c == '-') then true
  else if isUuidChars cs then true
  else if cs.length >= 8 && cs.all isHexChar then true
  else if cs.length >= 16 && cs.all isWordOrDash && cs.any Char.isDigit then true
  else false

private def stripTrailingSlashes (p : String) : String :=
  if p.length <= 1 then p
  else
    let rev := p.toList.reverse.dropWhile (· == '/')
    if rev.isEmpty then "/" else String.ofList rev.reverse

private def extractQueryKeys (query : String) : List String :=
  if query.isEmpty then []
  else
    let keys := (query.splitOn "&").filterMap fun pair =>
      if pair.isEmpty then none
      else match pair.splitOn "=" with
        | [] => none
        | k :: _ => if k.isEmpty then none else some k
    dedupSorted keys

private def parseUrlParts (raw : String) : Option ParsedUrl :=
  let trimmed := raw.trimAscii.toString
  match trimmed.splitOn "://" with
  | scheme :: restHead :: restTail =>
      let lowerScheme := scheme.toLower
      if lowerScheme != "http" && lowerScheme != "https" then none
      else
        let afterScheme := String.intercalate "://" (restHead :: restTail)
        let (beforeHash, hash) :=
          match afterScheme.splitOn "#" with
          | [] => ("", "")
          | [a] => (a, "")
          | a :: b => (a, "#" ++ String.intercalate "#" b)
        let (beforeQuery, queryRaw) :=
          match beforeHash.splitOn "?" with
          | [] => ("", "")
          | [a] => (a, "")
          | a :: b => (a, String.intercalate "?" b)
        let (authority, pathRaw) :=
          match beforeQuery.splitOn "/" with
          | [] => ("", "/")
          | [auth] => (auth, "/")
          | auth :: segs => (auth, "/" ++ String.intercalate "/" segs)
        if authority.isEmpty then none
        else
          let pathname := stripTrailingSlashes pathRaw
          let origin := lowerScheme ++ "://" ++ authority.toLower
          let qKeys := extractQueryKeys queryRaw
          some { scheme := lowerScheme, origin, pathname, queryKeys := qKeys, queryRaw, hash }
  | _ => none

/-- Resolve a possibly relative `href` against an absolute `base` URL (stripping hash unless needed). -/
def parseHref (href base : String) : Option ParsedUrl :=
  let h := href.trimAscii.toString
  if h.startsWith "http://" || h.startsWith "https://" then
    parseUrlParts h
  else if h.startsWith "mailto:" || h.startsWith "javascript:" || h.startsWith "tel:" || h.startsWith "data:" then
    none
  else
    match parseUrlParts base with
    | none => none
    | some b =>
        if h.isEmpty then some b
        else if h.startsWith "//" then parseUrlParts (b.scheme ++ ":" ++ h)
        else if h.startsWith "#" then
          some { b with hash := h }
        else if h.startsWith "?" then
          let (qRaw, hash) :=
            match (h.drop 1).toString.splitOn "#" with
            | [] => ("", "")
            | [q] => (q, "")
            | q :: rest => (q, "#" ++ String.intercalate "#" rest)
          some { b with queryRaw := qRaw, queryKeys := extractQueryKeys qRaw, hash }
        else if h.startsWith "/" then
          parseUrlParts (b.origin ++ h)
        else
          -- Relative to base directory
          let dirSegs := (b.pathname.splitOn "/").filter (fun s => !s.isEmpty)
          let parentDir :=
            if b.pathname.endsWith "/" then dirSegs
            else dirSegs.dropLast
          let joined := "/" ++ String.intercalate "/" (parentDir ++ [h])
          parseUrlParts (b.origin ++ joined)

def pathSegments (u : ParsedUrl) : List String :=
  (u.pathname.splitOn "/").filter (fun s => !s.isEmpty)

def patternOf (u : ParsedUrl) : UrlPattern :=
  { segments := (pathSegments u).map fun v =>
      if looksLikeId v then Segment.param true else Segment.literal v
  , queryKeys := u.queryKeys
  }

def alignable (pat : UrlPattern) (u : ParsedUrl) : Bool :=
  pat.segments.length == (pathSegments u).length && pat.queryKeys == u.queryKeys

def matchesPattern (pat : UrlPattern) (u : ParsedUrl) : Bool :=
  if !alignable pat u then false
  else
    (pat.segments.zip (pathSegments u)).all fun (seg, part) =>
      match seg with
      | .param _ => true
      | .literal v => v == part

def generalizePattern (pat : UrlPattern) (u : ParsedUrl) : UrlPattern :=
  { segments := (pat.segments.zip (pathSegments u)).map fun (seg, part) =>
      match seg with
      | .literal v => if v != part then Segment.param false else seg
      | .param _ => seg
  , queryKeys := pat.queryKeys
  }

def formatPattern (pat : UrlPattern) : String :=
  let pathStr := "/" ++ String.intercalate "/" (pat.segments.map fun seg =>
    match seg with
    | .literal v => v
    | .param true => ":id"
    | .param false => ":param")
  if pat.queryKeys.isEmpty then pathStr
  else pathStr ++ "?" ++ String.intercalate "&" pat.queryKeys

/-- Format a full URL into a normalized route location pattern, preserving hash-router SPA routes
    (`#/p/<uuid>/table`, `#!/items/42`) with normalized IDs, collapsing `/#/` to `/`, normalizing
    double-slash hash prefixes (`#//foo`), and stripping plain in-page anchors (`#section-2`). -/
def locationPatternOf (rawHref : String) : String :=
  match parseUrlParts rawHref with
  | none => rawHref
  | some u =>
      let basePattern := formatPattern (patternOf u)
      if !u.hash.startsWith "#/" && !u.hash.startsWith "#!/" then
        basePattern
      else
        let stripped :=
          if u.hash.startsWith "#!/" then (u.hash.drop 2).toString
          else (u.hash.drop 1).toString
        let cleanHash := "/" ++ String.ofList (stripped.toList.dropWhile (· == '/'))
        match parseUrlParts ("http://hash.local" ++ cleanHash) with
        | none => basePattern
        | some hu =>
            let hashPattern := formatPattern (patternOf hu)
            if hashPattern == "/" then basePattern
            else if basePattern == "/" then "/#" ++ hashPattern
            else if basePattern.contains '?' then basePattern ++ "#" ++ hashPattern
            else basePattern ++ "/#" ++ hashPattern

/-- True when `rawHref` has a hash-router fragment (`#/...` or `#!/...`). -/
def isHashRouteHref (rawHref base : String) : Bool :=
  match parseHref rawHref base with
  | none => false
  | some u => u.hash.startsWith "#/" || u.hash.startsWith "#!/"

/-- Canonical href string for navigation deduplication (preserves hash-router paths, strips plain anchors). -/
def canonicalNavHref (rawHref base : String) : Option String :=
  match parseHref rawHref base with
  | none => none
  | some u =>
      let qPart := if u.queryRaw.isEmpty then "" else "?" ++ u.queryRaw
      let isHashRoute := u.hash.startsWith "#/" || u.hash.startsWith "#!/"
      let hPart := if isHashRoute then u.hash else ""
      some (u.origin ++ u.pathname ++ qPart ++ hPart)

-- ============================================================================
-- Machine-Checked Theorems
-- ============================================================================

private theorem zip_map_all_match (xs : List String) :
    ((xs.map fun v => if looksLikeId v then Segment.param true else Segment.literal v).zip xs).all
      (fun p => match p.1 with | .param _ => true | .literal v => v == p.2) = true := by
  induction xs with
  | nil => rfl
  | cons x rest ih =>
      simp only [List.map_cons, List.zip_cons_cons, List.all_cons, Bool.and_eq_true]
      constructor
      · cases looksLikeId x <;> simp
      · exact ih

/-- Every parsed URL matches its own extracted URL pattern. -/
theorem matchesPattern_self (u : ParsedUrl) :
    matchesPattern (patternOf u) u = true := by
  unfold matchesPattern alignable patternOf
  simp [zip_map_all_match]

/-- `locationPatternOf` is purely deterministic. -/
theorem locationPatternOf_deterministic {a b : String} (h : a = b) :
    locationPatternOf a = locationPatternOf b :=
  congrArg locationPatternOf h

/-- `formatPattern` always produces a string prefixed with `/`. -/
theorem formatPattern_starts_slash (pat : UrlPattern) :
    ∃ tail, formatPattern pat = "/" ++ tail := by
  unfold formatPattern
  dsimp only
  split
  · exact ⟨_, rfl⟩
  · simp only [String.append_assoc]
    exact ⟨_, rfl⟩

end Flowshot.UrlPattern
