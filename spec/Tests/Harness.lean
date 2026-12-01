import Lean.Data.Json
import Tests.Windows

namespace Tests

open Lean

inductive TestName where
  | ofString (value : String)

instance : Coe String TestName := ⟨.ofString⟩
instance : ToString TestName := ⟨fun | .ofString value => value⟩

structure Test where
  name : TestName
  run : IO Unit

instance : Coe String IO.Error := ⟨IO.userError⟩

def fail (error : IO.Error) : IO α :=
  throw error

def check (condition : Bool) (error : IO.Error) : IO Unit :=
  unless condition do fail error

def logStep (message : String) : IO Unit := do
  let stderr ← IO.getStderr
  stderr.putStrLn s!"[acceptance] {message}"
  stderr.flush

def warnCleanup (operation : String) (cleanup : IO Unit) : IO Unit := do
  try cleanup
  catch error => logStep s!"WARNING {operation}: {error}"

def require (value : Option α) (error : IO.Error) : IO α :=
  match value with
  | some result => pure result
  | none => fail error

def requireEnv (name : System.FilePath) : IO System.FilePath := do
  let value ← require (← IO.getEnv name.toString) s!"set {name}"
  check (!value.isEmpty) s!"{name} is empty"
  return .mk value

inductive Args where
  | ofList (values : List String)
  deriving Repr

instance : Coe (List String) Args := ⟨.ofList⟩

inductive CapturedText where
  | ofString (value : String)
  deriving BEq, Repr

instance : Coe String CapturedText := ⟨.ofString⟩
instance : ToString CapturedText := ⟨fun | .ofString value => value⟩

inductive OutputLine where
  | ofString (value : String)
  deriving BEq

instance : Coe String OutputLine := ⟨.ofString⟩
instance : ToString OutputLine := ⟨fun | .ofString value => value⟩

def CapturedText.lines (text : CapturedText) : List OutputLine :=
  let value := toString text
  let pieces := value.splitOn "\n"
  let pieces := if value.endsWith "\n" then pieces.dropLast else pieces
  match value.isEmpty with
  | true => []
  | false => pieces.map fun line =>
    .ofString (if line.endsWith "\r" then (line.dropEnd 1).toString else line)

def stopChild (child : IO.Process.Child cfg) (exit : Task (Except IO.Error UInt32)) : IO Unit := do
  unless ← IO.hasFinished exit do
    try child.kill
    catch error =>
      unless ← IO.hasFinished exit do throw error
  match ← IO.wait exit with
  | .ok _ => pure ()
  | .error error => throw error

def textDeliveryTimeoutMs : Nat := 2000

def raw (bin : System.FilePath) (args : Args) : IO IO.Process.Output := do
  let .ofList args := args
  let child ← IO.Process.spawn {
    cmd := bin.toString, args := args.toArray, stdin := .null, stdout := .piped, stderr := .piped
  }
  let stdout ← IO.asTask child.stdout.readToEnd .dedicated
  let stderr ← IO.asTask child.stderr.readToEnd .dedicated
  let exit ← IO.asTask child.wait .dedicated
  try
    return {
      exitCode := ← IO.ofExcept (← IO.wait exit)
      stdout := ← IO.ofExcept (← IO.wait stdout)
      stderr := ← IO.ofExcept (← IO.wait stderr)
    }
  finally
    stopChild child exit

def invokeRaw (bin : System.FilePath) (args : Args) (redact : String → String := id) : IO IO.Process.Output := do
  let .ofList argv := args
  let quote := fun text => (toJson (redact text)).compress
  let command := String.intercalate " " ((bin.toString :: argv).map quote)
  logStep s!"run {command}"
  let out ← try
    if System.Platform.isWindows then Windows.runCli bin argv else raw bin args
  catch error =>
    logStep s!"process error={quote error.toString}"
    throw error
  logStep s!"exit={out.exitCode} stdout={quote out.stdout} stderr={quote out.stderr}"
  return out

def system (cmd : System.FilePath) (args : Args) : IO CapturedText := do
  let result ← raw cmd args
  check (result.exitCode == 0)
    s!"{cmd} {repr args} exited {result.exitCode}, stdout={repr result.stdout}, stderr={repr result.stderr}"
  return .ofString result.stdout

inductive JsonKey where
  | named (name : String)

instance : Coe String JsonKey := ⟨.named⟩
instance : ToString JsonKey := ⟨fun | .named name => name⟩

inductive JsonValue where
  | decoded (value : Json)

def jsonLine (stdout : CapturedText) : IO JsonValue := do
  let [line] := stdout.lines | fail s!"expected one JSON line, got {repr stdout}"
  return .decoded (← IO.ofExcept (Json.parse (toString line)))

def field (json : JsonValue) (key : JsonKey) : IO JsonValue := do
  let .decoded value := json
  return .decoded (← IO.ofExcept (value.getObjVal? (toString key)))

def stringField (json : JsonValue) (key : JsonKey) : IO CapturedText := do
  let .decoded value ← field json key
  return .ofString (← IO.ofExcept value.getStr?)

def boolField (json : JsonValue) (key : JsonKey) : IO Bool := do
  let .decoded value ← field json key
  IO.ofExcept value.getBool?

def checkFields (json : JsonValue) (keys : List JsonKey) : IO Unit := do
  let .decoded value := json
  let object ← IO.ofExcept value.getObj?
  check (object.size == keys.length && keys.all (fun key => (object.get? (toString key)).isSome))
    s!"expected JSON fields {repr (keys.map toString)}, got {value.compress}"

inductive ErrorCode where
  | usageError | permissionDenied | stalePath | notForeground | focusUnavailable | notWritable
  | draftMismatch | targetMismatch | unsupportedAction | clickOutsideTarget
  | clipboardBusy | timeout | unexpectedError
  deriving BEq

instance : ToString ErrorCode where
  toString
    | .usageError => "usage_error"
    | .permissionDenied => "permission_denied"
    | .stalePath => "stale_path"
    | .notForeground => "not_foreground"
    | .focusUnavailable => "focus_unavailable"
    | .notWritable => "not_writable"
    | .draftMismatch => "draft_mismatch"
    | .targetMismatch => "target_mismatch"
    | .unsupportedAction => "unsupported_action"
    | .clickOutsideTarget => "click_outside_target"
    | .clipboardBusy => "clipboard_busy"
    | .timeout => "timeout"
    | .unexpectedError => "unexpected_error"

private def allErrors : List ErrorCode := [
  .usageError, .permissionDenied, .stalePath, .notForeground, .focusUnavailable, .notWritable,
  .draftMismatch, .targetMismatch, .unsupportedAction, .clickOutsideTarget,
  .clipboardBusy, .timeout, .unexpectedError
]

private def exitForSlug : ErrorCode → UInt32
  | .usageError => 64
  | .unexpectedError => 1
  | _ => 77

private def errorSlug (out : IO.Process.Output) : IO ErrorCode := do
  let json ← jsonLine out.stdout
  checkFields json ["code", "error", "next"]
  let slug ← stringField json "code"
  let code ← require (allErrors.find? (fun code => toString code == toString slug)) s!"unknown error slug {slug}"
  let exit := exitForSlug code
  check (out.exitCode == exit) s!"{slug} must exit {exit}, got {out.exitCode}"
  let error ← stringField json "error"
  let next ← stringField json "next"
  check (!(toString error).trimAscii.isEmpty) "empty error message"
  check (!(toString next).trimAscii.isEmpty) "empty next step"
  return code

def invoke (bin : System.FilePath) (args : Args) : IO IO.Process.Output := do
  let out ← invokeRaw bin args
  if out.exitCode != 0 then
    try
      let code ← errorSlug out
      check (out.exitCode == exitForSlug code) s!"invalid {code} status"
    catch error =>
      fail s!"{repr args} exited {out.exitCode}: {error}; stderr={repr out.stderr}"
  return out

def expectError (out : IO.Process.Output) (code : ErrorCode) : IO Unit := do
  check (out.exitCode != 0) s!"expected {code}, got success with {repr out.stdout}"
  let actual ← errorSlug out
  check (actual == code) s!"expected {code}, got {actual}"

def expectRefusal (out : IO.Process.Output) : IO Unit := do
  check (out.exitCode == 77) s!"expected exit 77, got {out.exitCode} with {repr out.stdout}"
  let code ← errorSlug out
  check (exitForSlug code == 77) s!"expected a refusal code, got {code}"

def success (out : IO.Process.Output) : IO CapturedText := do
  check (out.exitCode == 0) s!"expected exit 0, got {out.exitCode} with {repr out.stdout}"
  return .ofString out.stdout

def action (out : IO.Process.Output) : IO JsonValue := do
  let json ← jsonLine (← success out)
  check (← boolField json "ok") "action JSON must have ok=true"
  return json

def okOnly (out : IO.Process.Output) : IO Unit := do
  checkFields (← action out) ["ok"]

inductive ElementPath where
  | rendered (value : String)
  deriving BEq, Inhabited, Repr

instance : Coe String ElementPath := ⟨.rendered⟩
instance : ToString ElementPath := ⟨fun | .rendered value => value⟩

inductive FieldText where
  | ofString (value : String)
  deriving BEq, Inhabited, Repr

instance : FromJson FieldText := ⟨fun json => .ofString <$> json.getStr?⟩
instance : ToString FieldText := ⟨fun | .ofString value => value⟩
instance : Coe String FieldText := ⟨.ofString⟩

inductive ElementId where
  | ofString (value : String)
  deriving BEq, Inhabited

instance : FromJson ElementId := ⟨fun json => .ofString <$> json.getStr?⟩
instance : ToString ElementId := ⟨fun | .ofString value => value⟩
instance : Coe String ElementId := ⟨.ofString⟩

def pathAction (out : IO.Process.Output) (path : ElementPath) : IO Unit := do
  let json ← action out
  checkFields json ["ok", "path"]
  let actual ← stringField json "path"
  check (toString actual == toString path) s!"expected action path {repr path}, got {repr actual}"

def runTests (tests : List Test) : IO (List TestName) := do
  let mut failures := []
  let mut passed := 0
  let mut previous := none
  let mut consecutive := 0
  for test in tests do
    try
      test.run
      passed := passed + 1
      previous := none
      consecutive := 0
      IO.println s!"PASS {test.name}"
    catch error =>
      failures := test.name :: failures
      IO.eprintln s!"FAIL {test.name}: {error}"
      let reason := (error.toString.splitOn "\n").headD ""
      consecutive := if previous == some reason then consecutive + 1 else 1
      previous := some reason
      if consecutive == 3 then
        IO.eprintln s!"STOP after three consecutive failures: {reason}"
        break
  IO.println s!"{passed}/{passed + failures.length} passed"
  return failures.reverse

end Tests
