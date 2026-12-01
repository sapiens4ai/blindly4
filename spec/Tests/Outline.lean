import Tests.Harness

namespace Tests.Outline

open Lean

structure Bounds where
  x : Float
  y : Float
  width : Float
  height : Float
  deriving Inhabited

def Bounds.center (bounds : Bounds) : Float × Float :=
  (bounds.x + bounds.width / 2, bounds.y + bounds.height / 2)

inductive Role where
  | rendered (value : String)
  deriving BEq, Inhabited

instance : Coe String Role := ⟨.rendered⟩
instance : ToString Role := ⟨fun | .rendered value => value⟩

inductive Flag where
  | focused | selected | disabled
  deriving BEq

instance : ToString Flag where
  toString
    | .focused => "focused"
    | .selected => "selected"
    | .disabled => "disabled"

inductive AccessibilityAction where
  | press | showMenu | scrollTo
  deriving BEq

instance : ToString AccessibilityAction where
  toString
    | .press => "press"
    | .showMenu => "show-menu"
    | .scrollTo => "scroll-to"

structure Row where
  path : ElementPath
  role : Role
  indent : UInt64
  title : CapturedText
  description : CapturedText
  value : Option FieldText
  redacted : Bool
  identifier : ElementId
  flags : List Flag
  actions : List AccessibilityAction
  bounds : Option Bounds

structure Outline where
  rows : List Row
  truncated : Bool

private def trim (text : String) : String :=
  text.trimAscii.toString

private def token (s : String) : String × String :=
  ((s.takeWhile (! ·.isWhitespace)).toString, trim (s.dropWhile (! ·.isWhitespace)).toString)

private def validPath (s : String) : Bool :=
  let segments := s.splitOn "."
  segments.length <= 64 && segments.all (·.toNat?.isSome)

private def quoted (s : String) : IO (String × String) := do
  let '"' :: body := s.toList | fail s!"expected quoted outline value in {repr s}"
  let rec endQuote : List Char → List Char → Option (String × String)
    | '\\' :: c :: rest, reversed => endQuote rest (c :: '\\' :: reversed)
    | '"' :: rest, reversed =>
      some (String.ofList ('"' :: reversed.reverse ++ ['"']), trim (String.ofList rest))
    | c :: rest, reversed => endQuote rest (c :: reversed)
    | [], _ => none
  let (encoded, rest) ← require (endQuote body []) s!"unclosed outline quote in {repr s}"
  let value ← IO.ofExcept ((Json.parse encoded).bind Json.getStr?)
  check (!value.isEmpty) "empty outline field must be omitted"
  return (value, rest)

private def optionalQuoted (s marker : String) : IO (String × String) :=
  if s.startsWith marker then quoted (s.drop marker.length).toString else pure ("", s)

private def words [ToString α] (s : String) (start stop : Char) (allowed : List α) :
    IO (List α × String) := do
  if !s.startsWith start then return ([], s)
  let afterOpen := (s.drop 1).toString
  let body := (afterOpen.takeWhile (· != stop)).toString
  let afterBody := (afterOpen.drop body.length).toString
  check (afterBody.startsWith stop) s!"unclosed outline list {repr s}"
  let values := (String.ofList <| body.toList.map fun c =>
    if c == ',' || c.isWhitespace then ' ' else c).splitOn " " |>.filter (! ·.isEmpty)
  check (!values.isEmpty) s!"invalid outline list {repr body}"
  let entries ← values.mapM fun value =>
    require (allowed.find? (fun entry => toString entry == value)) s!"invalid outline list {repr body}"
  return (entries, trim (afterBody.drop 1).toString)

private def number (s : String) : IO Float := do
  let .num n ← IO.ofExcept (Json.parse s) | fail s!"non-numeric outline coordinate: {s}"
  return n.toFloat

private def parseBounds (s : String) : IO (Option Bounds) := do
  if s == "" then return none
  check (s.startsWith "@") s!"unexpected outline suffix {repr s}"
  let [x, y, width, height] := (s.drop 1).toString.splitOn ","
    | fail s!"expected four outline coordinates in {repr s}"
  return some ⟨← number x, ← number y, ← number width, ← number height⟩

private def identity (line : String) : IO (ElementPath × Role × String) := do
  let (first, rest) := token (trim line)
  let (path, role, rest) := if validPath first then
    let (role, rest) := token rest
    (first, role, rest)
  else ("", first, rest)
  let lowercase := role == role.toLower
  let validCharacters := role.toList.all (fun c => c.isAlpha || c == '-')
  check (!role.isEmpty && lowercase && validCharacters) s!"invalid outline path or role in {repr line}"
  return (.rendered path, .rendered role, rest)

private def parseValue (rest : String) : IO (Option FieldText × Bool × String) := do
  if rest.startsWith "value=\"" then
    let (value, suffix) ← quoted (rest.drop 6).toString
    return (some (.ofString value), false, suffix)
  let redaction := "value=<redacted>"
  if rest.startsWith redaction then
    return (none, true, trim (rest.drop redaction.length).toString)
  return (none, false, rest)

private def parseId (rest : String) : IO (ElementId × String) := do
  unless rest.startsWith "id=" do return (.ofString "", rest)
  let (identifier, suffix) := token (rest.drop 3).toString
  check (!identifier.isEmpty) "empty outline identifier"
  return (.ofString identifier, suffix)

private def parseRow (line : OutputLine) : IO Row := do
  let raw := toString line
  let indent := (raw.takeWhile Char.isWhitespace).toString.length.toUInt64
  let (path, role, rest) ← identity raw
  let (title, rest) ← (if rest.startsWith '"' then quoted rest else pure ("", rest))
  let (description, rest) ← optionalQuoted rest "desc="
  let (value, redacted, rest) ← parseValue rest
  let (identifier, rest) ← parseId rest
  let (flags, rest) ← words rest '[' ']' [Flag.focused, .selected, .disabled]
  let (actions, rest) ← words rest '{' '}' [AccessibilityAction.press, .showMenu, .scrollTo]
  let bounds ← parseBounds rest
  return {
    path, role, indent, title := .ofString title, description := .ofString description,
    value, redacted, identifier, flags, actions, bounds
  }

def parse (stdout : CapturedText) : IO Outline := do
  let output := stdout.lines
  let (rows, truncated) := match output.getLast? with
    | some (.ofString marker) =>
      if marker == "… truncated" then (output.dropLast, true) else (output, false)
    | none => (output, false)
  let rows ← rows.mapM parseRow
  let paths := rows.map (·.path)
  check (paths.eraseDups.length == paths.length) "outline contains duplicate paths"
  return { rows, truncated }

def single (rows : List Row) (description : TestName) : IO Row :=
  match rows with
  | [row] => pure row
  | _ => fail s!"expected one outline row for {description}, got {rows.length}"

def parent (path : ElementPath) : ElementPath :=
  .rendered (String.intercalate "." ((toString path).splitOn ".").dropLast)

end Tests.Outline
