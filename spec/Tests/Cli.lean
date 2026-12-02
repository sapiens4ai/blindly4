import Tests.Harness

namespace Tests.Cli

open Lean

private inductive Requirement where
  | required | optional

private structure OptionSpec where
  name : String
  arg : Option String
  requirement : Requirement := .optional

private structure Command where
  name : String
  risk : String
  options : List OptionSpec := []

private def pid : OptionSpec := ⟨"--pid", some "PID", .required⟩
private def path : OptionSpec := ⟨"--path", some "P", .required⟩
private def text : OptionSpec := ⟨"--text", some "T", .optional⟩
private def textFile : OptionSpec := ⟨"--text-file", some "F", .optional⟩
private def observationCommands : List Command := [
  ⟨"schema", "read-only", []⟩,
  ⟨"request-permission", "ui-mutation", []⟩,
  ⟨"apps", "read-only", []⟩,
  ⟨"activate", "ui-mutation", [pid]⟩,
  ⟨"tree", "read-only", [
    { pid with requirement := .optional }, { path with requirement := .optional },
    ⟨"--depth", some "N=4", .optional⟩, ⟨"--max-nodes", some "N=250", .optional⟩
  ]⟩,
  ⟨"find", "read-only", [
    { pid with requirement := .optional }, ⟨"--title", some "T", .optional⟩, ⟨"--role", some "R", .optional⟩,
    ⟨"--value", some "V", .optional⟩, ⟨"--description", some "D", .optional⟩,
    ⟨"--identifier", some "ID", .optional⟩, ⟨"--under", some "P", .optional⟩,
    ⟨"--focused", none, .optional⟩,
    ⟨"--depth", some "N=8", .optional⟩, ⟨"--limit", some "N=25", .optional⟩
  ]⟩
]

private def actionCommands : List Command := [
  ⟨"press", "external-commit", [
    pid, path, ⟨"--expect-description", some "T", .optional⟩,
    ⟨"--require-value-path", some "P", .optional⟩, ⟨"--require-value", some "T", .optional⟩,
    ⟨"--require-value-file", some "F", .optional⟩
  ]⟩,
  ⟨"focus", "ui-mutation", [pid, path]⟩,
  ⟨"show-menu", "ui-mutation", [pid, path]⟩,
  ⟨"scroll-to", "ui-mutation", [pid, path]⟩,
  ⟨"input", "ui-mutation", [pid, path, text, textFile]⟩,
  ⟨"type", "ui-mutation", [pid, text, textFile]⟩,
  ⟨"key", "external-commit", [
    pid, ⟨"--key", some "K", .required⟩, ⟨"--target-path", some "P", .optional⟩,
    ⟨"--require-value", some "T", .optional⟩, ⟨"--require-value-file", some "F", .optional⟩
  ]⟩,
  ⟨"click", "ui-mutation", [pid, ⟨"--x", some "X", .required⟩, ⟨"--y", some "Y", .required⟩]⟩,
  ⟨"hover", "ui-mutation", [pid, path]⟩,
  ⟨"scroll", "ui-mutation", [
    pid, path, ⟨"--direction", some "up|down|left|right", .required⟩, ⟨"--amount", some "N=3", .optional⟩
  ]⟩
]

private def commands : List Command := observationCommands ++ actionCommands

private def OptionSpec.usage (option : OptionSpec) : String :=
  let argument := match option.arg with
    | some label => option.name ++ " " ++ label
    | none => option.name
  match option.requirement with
  | .required => argument
  | .optional => s!"[{argument}]"

private def Command.usageLine (command : Command) : String :=
  String.intercalate " " ("blindly4" :: command.name :: command.options.map OptionSpec.usage)

private def checkOption (name : String) (option : JsonValue) (expected : OptionSpec) : IO Unit := do
  checkFields option ["name", "arg", "required"]
  let flag ← stringField option "name"
  check (toString flag == expected.name) s!"expected {name} option {expected.name} next, got {flag}"
  let .decoded arg ← field option "arg"
  match expected.arg with
  | some label =>
    check (arg.getStr?.toOption == some label) s!"expected {name} {flag} argument label {label}"
  | none => check (arg matches .null) s!"expected {name} {flag} argument to be null"
  let required ← boolField option "required"
  check (required == (expected.requirement matches .required)) s!"wrong required value for {name} {flag}"

private def checkCommand (entry : JsonValue) (expected : Command) : IO Unit := do
  checkFields entry ["name", "summary", "risk", "options"]
  let name := toString (← stringField entry "name")
  let summary := toString (← stringField entry "summary")
  check (name == expected.name) s!"expected schema command {expected.name} next, got {name}"
  check (!summary.trimAscii.isEmpty) s!"empty schema summary for {name}"
  check (toString (← stringField entry "risk") == expected.risk) s!"wrong schema risk for {name}"
  let .decoded optionList ← field entry "options"
  let options ← IO.ofExcept optionList.getArr?
  check (options.size == expected.options.length) s!"wrong number of schema options for {name}"
  for (option, spec) in options.toList.zip expected.options do
    checkOption name (.decoded option) spec

private def checkSchema (schema : JsonValue) : IO Unit := do
  checkFields schema ["commands"]
  let .decoded entries ← field schema "commands"
  let entries ← IO.ofExcept entries.getArr?
  check (entries.size == commands.length) s!"expected {commands.length} commands, got {entries.size}"
  for (entry, expected) in entries.toList.zip commands do
    checkCommand (.decoded entry) expected

private def checkApps (out : IO.Process.Output) : IO Unit := do
  let json ← action out
  checkFields json ["ok", "apps"]
  let .decoded entries ← field json "apps"
  for value in ← IO.ofExcept entries.getArr? do
    let app := JsonValue.decoded value
    checkFields app ["pid", "name", "active"]
    let .decoded pid ← field app "pid"
    let .decoded name ← field app "name"
    let .decoded active ← field app "active"
    check pid.getNat?.isOk "expected a numeric app PID"
    check name.getStr?.isOk "expected an app name"
    check active.getBool?.isOk "expected a Boolean active field"

private def usage (bin : System.FilePath) (item : String) (args : List String) : Test :=
  ⟨s!"{item}: {repr args}", do
    let out ← invoke bin args
    expectError out .usageError
    let command := commands.find? (fun command => some command.name == args.head?)
    let expected := (command.map Command.usageLine).getD "blindly4 schema"
    let next ← stringField (← jsonLine out.stdout) "next"
    check (toString next == expected) s!"expected next={repr expected}, got {repr next}"⟩

private def sample (option : OptionSpec) : List String :=
  let value := match option.arg with
    | none => []
    | some label =>
      if label == "K" then ["Return"]
      else if label == "up|down|left|right" then ["down"]
      else if label == "P" then ["999999.999999"]
      else if label == "PID" || label.startsWith "N=" then ["1"]
      else if label == "X" || label == "Y" then ["-100000"]
      else ["acceptance"]
  option.name :: value

private def parserTests (bin : System.FilePath) (command : Command) : List Test :=
  let args := command.name :: command.options.flatMap sample
  [
    usage bin "Command help shows usage" [command.name, "--help"],
    usage bin "Reject an unknown option" (args ++ ["--undocumented-test-option"])
  ] ++ (command.options.filter (fun option => option.requirement matches .required)).map (fun option =>
    let args := command.name :: (command.options.filter (·.name != option.name)).flatMap sample
    usage bin "Reject a missing required option" args) ++
  command.options.flatMap fun option =>
    let otherArgs := command.name :: (command.options.filter (·.name != option.name)).flatMap sample
    let duplicate := usage bin "Reject a duplicate option" (args ++ sample option)
    match option.arg with
    | some _ => [duplicate, usage bin "Reject a missing operand" (otherArgs ++ [option.name])]
    | none => [duplicate]

private def invalidOptions : List (List String) := [
  ["request-permission", "--pid", "1"],
  ["press", "--pid", "1", "--path", "0", "--require-value-path", "1"],
  ["press", "--pid", "1", "--path", "0", "--require-value", "draft"],
  ["key", "--pid", "1", "--key", "Return", "--target-path", "0"],
  ["key", "--pid", "1", "--key", "Return", "--require-value", "draft"]
]

private def removedSyntax (bin : System.FilePath) : List Test :=
  [
    ["open"],
    ["focused", "--pid", "1"],
    ["press", "--pid", "1", "--path", "999999.999999", "--require-selected"]
  ].map (usage bin "Reject removed syntax")

private def pathWith (count : Nat) : String :=
  String.intercalate "." (List.replicate count "0")

private def withTestPid (args : List String) (pid : String) : List String :=
  if args.contains "--pid" then args
  else args ++ ["--pid", pid]

private def acceptsValue (bin : System.FilePath) (args : List String) : Test :=
  ⟨s!"Accept valid arguments: {repr args}", do
    let pid ← IO.Process.getPID
    let out ← invoke bin (withTestPid args (toString pid))
    check (out.exitCode != 64) s!"valid arguments produced usage_error: {out.stdout}"⟩

private def valueCases (bin : System.FilePath) (args inside outside : List String) : List Test :=
  (inside.map fun value => acceptsValue bin (args ++ [value])) ++
  (outside.map fun value =>
    usage bin "Reject an invalid argument value" (withTestPid (args ++ [value]) "1"))

private def numericValues (bin : System.FilePath) : List Test :=
  valueCases bin ["tree", "--pid"] ["1", "2147483647"] ["0", "2147483648", "-1", "1.5"] ++
  valueCases bin ["tree", "--depth"] ["0", "64"] ["-1", "65"] ++
  valueCases bin ["find", "--depth"] ["0", "64"] ["-1", "65"] ++
  valueCases bin ["tree", "--max-nodes"] ["1", "10000"] ["0", "10001"] ++
  valueCases bin ["find", "--limit"] ["1", "10000"] ["0", "10001"] ++
  valueCases bin ["scroll", "--path", "999999.999999", "--direction", "down", "--amount"]
    ["1", "100"] ["0", "101"] ++
  let finite := ["-1.7976931348623157e308", "0", "1.7976931348623157e308"]
  let nonfinite := ["-Infinity", "Infinity", "NaN"]
  valueCases bin ["click", "--y", "-100000.5", "--x"] finite nonfinite ++
  valueCases bin ["click", "--x", "-100000.5", "--y"] finite nonfinite

private def pathValues (bin : System.FilePath) : List Test :=
  let inside := ["", "0", pathWith 64]
  let outside := ["-1", "0.-1", ".0", "0.", "0..2", "a", pathWith 65]
  let prefixes := [
    ["tree", "--path"],
    ["find", "--under"],
    ["focus", "--path"],
    ["scroll", "--direction", "down", "--path"],
    ["press", "--path", "999999.999999", "--require-value", "a", "--require-value-path"],
    ["key", "--key", "Return", "--require-value", "a", "--target-path"]
  ]
  prefixes.flatMap fun args => valueCases bin args inside outside

private def draftValues (bin : System.FilePath) : List Test :=
  valueCases bin ["press", "--path", "999999.999999", "--require-value-path", "0", "--require-value"]
    ["a", " "] [""] ++
  valueCases bin ["key", "--key", "Return", "--target-path", "999999.999999", "--require-value"]
    ["a", " "] [""]

private def directionValues (bin : System.FilePath) : List Test :=
  valueCases bin ["scroll", "--path", "999999.999999", "--direction"]
    ["up", "down", "left", "right"] ["", "u", "upward", "UP", "diagonal"]

private def textValues (bin : System.FilePath) : List Test :=
  let plain := ["", " ", "~", String.singleton (Char.ofNat 0xa0)]
  valueCases bin ["type", "--text"] plain [] ++
  valueCases bin ["input", "--path", "999999.999999", "--text"] (plain ++ ["\n", "\r", "\r\n"]) []

private def controlCodes : List Nat :=
  (List.range 31).map (· + 1) ++ (List.range 33).map (· + 127)

private def textControls (bin : System.FilePath) : List Test :=
  controlCodes.flatMap fun code =>
    let text := "a" ++ String.singleton (Char.ofNat code) ++ "b"
    let typed := usage bin "Reject a control character in type text" ["type", "--pid", "1", "--text", text]
    if code == 10 || code == 13 then [typed]
    else [typed, usage bin "Reject a control character in input text"
      ["input", "--pid", "1", "--path", "999999.999999", "--text", text]]

private def textSources : List (List String) := [
  ["type", "--pid"],
  ["input", "--path", "999999.999999", "--pid"]
]

private def withTextFile (bytes : ByteArray) (action : System.FilePath → IO Unit) : IO Unit :=
  IO.FS.withTempDir fun directory => do
    let file := directory / "text.txt"
    IO.FS.writeBinFile file bytes
    action file

private def acceptsFile (bin : System.FilePath) (option item : String) (bytes : ByteArray) (args : List String) : Test :=
  ⟨s!"Accept {item} from {option}: {repr args}", withTextFile bytes fun file => do
    let out ← invoke bin (args ++ [toString (← IO.Process.getPID), option, file.toString])
    check (out.exitCode != 64) s!"valid text file produced usage_error: {out.stdout}"⟩

private def rejectsFile (bin : System.FilePath) (option item : String) (bytes : ByteArray) (args : List String) : Test :=
  ⟨s!"Reject {item} from {option}: {repr args}", withTextFile bytes fun file =>
    (usage bin item (args ++ ["1", option, file.toString])).run⟩

private def fileSources (bin : System.FilePath) (inline : String) (args : List String) : List Test :=
  let option := inline ++ "-file"
  [
    acceptsFile bin option "ASCII text" "acceptance".toUTF8 args,
    acceptsFile bin option "UTF-8 non-ASCII text" "café € ü".toUTF8 args,
    rejectsFile bin option "invalid UTF-8" ⟨#[0x61, 0xff, 0x62]⟩ args,
    rejectsFile bin option "truncated UTF-8" ⟨#[0x63, 0x61, 0x66, 0xc3]⟩ args,
    rejectsFile bin option "UTF-16 text" ⟨#[0xff, 0xfe, 0x61, 0x00]⟩ args,
    usage bin "Reject a missing text file" (args ++ ["1", option, "blindly4-missing-text-file.txt"]),
    ⟨s!"Reject a directory as {option}: {repr args}", IO.FS.withTempDir fun directory =>
      (usage bin s!"Reject a directory as {option}" (args ++ ["1", option, directory.toString])).run⟩,
    ⟨s!"Reject {inline} with {option}: {repr args}", withTextFile "acceptance".toUTF8 fun file =>
      (usage bin s!"Reject {inline} with {option}"
        (args ++ ["1", inline, "acceptance", option, file.toString])).run⟩
  ]

private def textFileSources (bin : System.FilePath) : List Test :=
  textSources.flatMap fun args =>
    acceptsFile bin "--text-file" "empty text" ByteArray.empty args ::
    usage bin "Require --text or --text-file" (args ++ ["1"]) ::
    fileSources bin "--text" args

private def draftFileSources (bin : System.FilePath) : List Test :=
  let unpaired := [
    ["press", "--path", "999999.999999", "--pid"],
    ["key", "--key", "Return", "--pid"]
  ]
  let paired := [
    ["press", "--path", "999999.999999", "--require-value-path", "0", "--pid"],
    ["key", "--key", "Return", "--target-path", "999999.999999", "--pid"]
  ]
  (paired.flatMap fun args =>
    rejectsFile bin "--require-value-file" "an empty draft" ByteArray.empty args ::
    fileSources bin "--require-value" args) ++
  unpaired.map fun args =>
    rejectsFile bin "--require-value-file" "an unpaired draft" "acceptance".toUTF8 args

private def textFileLines (bin : System.FilePath) : List Test :=
  let input := ["input", "--path", "999999.999999", "--pid"]
  ["a\nb", "a\rb", "a\r\nb"].flatMap fun text => [
    acceptsFile bin "--text-file" "a line break" text.toUTF8 input,
    rejectsFile bin "--text-file" "a line break in type text" text.toUTF8 ["type", "--pid"]
  ]

private def textFileControls (bin : System.FilePath) : List Test :=
  controlCodes.flatMap fun code =>
    let bytes := ("a" ++ String.singleton (Char.ofNat code) ++ "b").toUTF8
    let typed := rejectsFile bin "--text-file" "a control character in type text" bytes ["type", "--pid"]
    if code == 10 || code == 13 then [typed]
    else [typed, rejectsFile bin "--text-file" "a control character in input text" bytes
      ["input", "--path", "999999.999999", "--pid"]]

private def keyArgs (pid chord : String) : List String :=
  ["key", "--pid", pid, "--key", chord, "--target-path", "999999.999999", "--require-value", "acceptance"]

private def validKey (bin : System.FilePath) (chord : String) : Test :=
  ⟨s!"Parse {repr chord} before the safety refusal", do
    let out ← invoke bin (keyArgs (toString (← IO.Process.getPID)) chord)
    expectRefusal out⟩

private def keyTests (bin : System.FilePath) : List Test :=
  let named := [
    "enter", "return", "escape", "esc", "backspace", "delete", "forward-delete", "tab", "space",
    "up", "down", "left", "right", "home", "end", "pageup", "pagedown"
  ]
  let single := "abcdefghijklmnopqrstuvwxyz0123456789".toList.map String.singleton
  let functions := (List.range 24).map fun index => s!"f{index + 1}"
  let modifiers := ["cmd", "command", "ctrl", "control", "alt", "option", "shift"]
  let modified := modifiers.map (· ++ "+v")
  let valid := named ++ single ++ functions ++ modified ++ ["cMd+sHiFt+V", "CTRL+F1", "CTRL+F24"]
  let invalid := [
    "", "BogusKeyThatDoesNotExist", "bogus-modifier+v", "cmd+bogus-key",
    "f0", "f25", "CTRL+F0", "CTRL+F25", "ab", "10", "cmd++v", "cmd+"
  ]
  valid.map (validKey bin) ++ invalid.map fun chord =>
    usage bin "Reject an invalid key chord" (keyArgs "1" chord)

def tests (bin : System.FilePath) : List Test :=
  [
    ⟨"Schema lists commands, options, risks, and argument labels in order", do
      checkSchema (← jsonLine (← success (← invoke bin ["schema"])))⟩,
    ⟨"List apps as JSON without Accessibility access", do
      checkApps (← invoke bin ["apps"])⟩,
    ⟨"Treat an option-like title as an operand", do
      let pid ← IO.Process.getPID
      let out ← invoke bin ["find", "--title", "--not-an-option", "--pid", toString pid]
      if out.exitCode != 0 then expectRefusal out⟩,
    ⟨"Exit 77 for an inaccessible path", do
      let pid ← IO.Process.getPID
      expectRefusal (← invoke bin ["tree", "--pid", toString pid, "--path", "999999.999999"])⟩
  ] ++
  ([[], ["--help"], ["no-such-command"]].map (usage bin "Show top-level usage")) ++
  removedSyntax bin ++ commands.flatMap (parserTests bin) ++
  invalidOptions.map (usage bin "Reject invalid or unpaired options") ++
  numericValues bin ++ pathValues bin ++ draftValues bin ++ directionValues bin ++
  textValues bin ++ textControls bin ++ textFileSources bin ++ textFileLines bin ++
  textFileControls bin ++ draftFileSources bin ++ keyTests bin

end Tests.Cli
