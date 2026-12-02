import Tests.Outline
import Tests.Stand
import Tests.WindowsClipboard

namespace Tests.Live

open Tests.Outline Tests.Stand Std

private structure Session where
  bin : System.FilePath
  stand : Stand
  witness : Net.SocketAddressV4

private def chrome (session : Session) (args : List String) : IO IO.Process.Output :=
  invoke session.bin (args ++ ["--pid", toString session.stand.chrome])

private def activate (session : Session) : IO Unit :=
  awaitActivation session.stand do
    okOnly (← chrome session ["activate"])

private def tree (session : Session) (args : List String) : IO Outline := do
  parse (← success (← chrome session ("tree" :: args)))

private def find (session : Session) (args : List String) : IO Outline := do
  parse (← success (← chrome session ("find" :: args)))

private def byId (session : Session) (identifier : ElementId) : IO Row := do
  let found ← find session ["--identifier", toString identifier, "--depth", "64"]
  let row ← single found.rows s!"{identifier}"
  check (row.identifier == identifier) s!"identifier was not rendered for {identifier}"
  return row

private def draftField (session : Session) : IO Row :=
  byId session "draft-field"

private def send (session : Session) : IO Row :=
  byId session "send-button"

private def fresh (session : Session) : IO State :=
  Stand.fresh session.stand

private def focus (session : Session) (row : Row) : IO Unit := do
  pathAction (← chrome session ["focus", "--path", toString row.path]) row.path

private def checkInputClipboard (json : JsonValue) (expected : Option Bool) : IO Unit := do
  let fields : List JsonKey := ["ok", "path", "verified"]
  if System.Platform.isLinux then
    return ← checkFields json fields
  let .decoded payload := json
  match payload.getObjVal? "clipboardRestored" with
  | .ok flag =>
    checkFields json (fields ++ [.named "clipboardRestored"])
    match expected with
    | some restored =>
      let actual ← IO.ofExcept flag.getBool?
      check (actual == restored) "incorrect clipboardRestored flag"
    | none => check flag.getBool?.isOk "clipboardRestored must be a Boolean"
  | .error _ =>
    checkFields json fields
    check expected.isNone "input did not report clipboard restoration"

private def inputCommand (session : Session) (row : Row) (text : String) : IO IO.Process.Output :=
  chrome session ["input", "--path", toString row.path, "--text", text]

private def input (session : Session) (row : Row) (text : String) (restored : Option Bool := none) :
    IO Unit := do
  let json ← action (← inputCommand session row text)
  checkInputClipboard json restored
  check (toString (← stringField json "path") == toString row.path) "input returned the wrong path"
  check (← boolField json "verified") "input was not verified"

private def guardPress (session : Session) (button draft : Row) (text : String) :
    IO IO.Process.Output :=
  chrome session ["press", "--path", toString button.path, "--require-value-path", toString draft.path, "--require-value", text]

private def guardKey (session : Session) (draft : Row) (text : String) : IO IO.Process.Output :=
  chrome session ["key", "--key", "Return", "--target-path", toString draft.path, "--require-value", text]

private def checkBounds (row : Row) (bounds : Bounds) : IO Unit :=
  check (bounds.width > 0 && bounds.height > 0) s!"empty bounds for {row.role} {row.title}"

private def boundsOf (row : Row) : IO Bounds := do
  let bounds ← require row.bounds s!"missing bounds for {row.role} {row.title}"
  checkBounds row bounds
  return bounds

private def outlines (session : Session) : IO Unit := do
  activate session
  let all ← tree session ["--depth", "64", "--max-nodes", "10000"]
  let root ← require all.rows.head? "tree had no application root"
  check (root.path == "") "tree root must have an empty path"
  check (!all.truncated) "the full Chrome tree hit a traversal limit"
  for row in all.rows.drop 1 do
    check (!(toString row.path).isEmpty) "only the root may have an empty path"
    let parent ← require (all.rows.find? (·.path == Outline.parent row.path)) s!"missing parent of {row.path}"
    check (row.indent > parent.indent) s!"child {row.path} is not indented below its parent"
  let button ← send session
  check (button.actions.contains .press) "Send outline must show the press action"
  let treeButton ← require (all.rows.find? (·.path == button.path)) "tree did not include Send"
  check (treeButton.role == button.role && treeButton.title == button.title &&
    treeButton.description == button.description) "tree and find disagree on Send’s role, title, or description"
  check button.value.isNone "find printed an empty value for Send"
  checkBounds button (← require button.bounds "missing Send bounds")
  let draft ← draftField session
  check (draft.value == some (← snapshot session.stand).draft) "Draft outline must show its current value"

private def finderQueries (bin : System.FilePath) : IO Unit := do
  let pid := toString (← activateFinder)
  let tree ← parse (← success (← invoke bin ["tree", "--pid", pid, "--depth", "1"]))
  check (!tree.rows.isEmpty) "Finder tree returned no elements"
  let found ← parse (← success (← invoke bin ["find", "--pid", pid, "--role", "application", "--limit", "1"]))
  check (!found.rows.isEmpty) "Finder find returned no elements"

private def observeLaunch (bin : System.FilePath) (pid : UInt32) : Nat → IO Unit
  | 0 => fail s!"launched browser pid={pid} showed no window"
  | attempts + 1 => do
    let out ← invoke bin ["find", "--pid", toString pid, "--role", "window", "--depth", "1", "--limit", "1"]
    if out.exitCode == 0 then
      if !(← parse (← success out)).rows.isEmpty then return
    else expectError out .stalePath
    IO.sleep 20
    observeLaunch bin pid attempts

private def launchQueries (bin : System.FilePath) : IO Unit := do
  let browser ← fixtureBrowser
  let profile ← IO.FS.createTempDir
  try
    let child ← IO.Process.spawn {
      cmd := browser.toString
      args := #[s!"--user-data-dir={profile}", "--no-first-run", "--no-default-browser-check",
        "--disable-extensions", "--test-type", "about:blank"]
      stdin := .null, stdout := .null, stderr := .null
    }
    let exit ← IO.asTask child.wait .dedicated
    try observeLaunch bin child.pid 500
    finally stopChild child exit
  finally
    warnCleanup s!"remove browser profile {profile}" (IO.FS.removeDirAll profile)

private def findSubtree (session : Session) (path : ElementPath) : IO Outline :=
  find session ["--under", toString path, "--depth", "64", "--limit", "10000"]

private def searchScope (session : Session) (insideItem : Row) : IO Unit := do
  let probe ← byId session "pointer-probe"
  let inside ← byId session "inside-list"
  let insideOther ← byId session "inside-other"
  let outsideItem ← byId session "outside-item"
  let all ← findSubtree session probe.path
  check (all.rows.any (·.path == insideItem.path) && all.rows.any (·.path == outsideItem.path))
    "search in the fixture missed elements in sibling subtrees"
  let insideOnly ← findSubtree session inside.path
  let includesBoth := [insideItem.path, insideOther.path].all fun path =>
    insideOnly.rows.any (·.path == path)
  check (includesBoth && !(insideOnly.rows.any (·.path == outsideItem.path)))
    "subtree search included a sibling or missed a child"
  check (insideOnly.rows.all (·.indent == 0)) "find output was indented"
  let self ← find session ["--under", toString inside.path, "--identifier", toString inside.identifier, "--depth", "0"]
  check ((self.rows.map (·.path)) == [inside.path]) "--under must include its starting element"
  let outside ← find session ["--under", toString inside.path, "--identifier", toString outsideItem.identifier, "--depth", "64"]
  check (outside.rows.isEmpty) "an exact identifier matched outside --under"

private def searchDescription (session : Session) (button : Row) : IO Unit := do
  let probe ← byId session "pointer-probe"
  let fixture ← findSubtree session probe.path
  let isDescribed := fun (row : Row) => !(toString row.description).isEmpty
  let described := if isDescribed button then some button else fixture.rows.find? isDescribed
  match described with
  | none => IO.println "SKIP find --description: Chrome emitted no description in the fixture"
  | some row =>
    let description := toString row.description
    let needle := (description.take 8).toString.toUpper
    let result ← find session ["--description", needle, "--under", toString probe.path, "--depth", "64", "--limit", "10000"]
    check (result.rows.any (·.path == row.path)) "description search did not match the observed text"

private def searchTitle (session : Session) (button : Row) : IO Unit := do
  let isTitled := fun (row : Row) => !(toString row.title).isEmpty
  let row ← if isTitled button then pure button else do
    let windows ← tree session ["--depth", "3", "--max-nodes", "10000"]
    require (windows.rows.find? isTitled) "Chrome emitted no accessible title for search"
  let needle := ((toString row.title).take 8).toString.toUpper
  let found ← find session ["--title", needle, "--under", toString row.path, "--depth", "0"]
  check ((found.rows.map (·.path)) == [row.path]) "title substring did not match case-insensitively"

private def searchFilters (session : Session) (insideItem : Row) : IO Unit := do
  for identifier in ["inside-ite", "INSIDE-ITEM"] do
    let result ← find session ["--identifier", identifier, "--depth", "64"]
    check (result.rows.isEmpty) s!"identifier matched inexactly: {identifier}"
  let role := toString insideItem.role
  let criteria := ["--identifier", toString insideItem.identifier, "--depth", "64"]
  let exact ← find session (criteria ++ ["--role", role])
  check ((exact.rows.map (·.path)) == [insideItem.path]) "role filter missed the observed role"
  let partialRole := if role.length > 1 then (role.dropEnd 1).toString else role ++ role
  let inexact ← find session (criteria ++ ["--role", partialRole])
  check inexact.rows.isEmpty "role filter accepted an inexact role"
  let button ← send session
  searchTitle session button
  searchDescription session button
  let draft ← draftField session
  let state ← snapshot session.stand
  let needle := ((toString state.draft).drop 1 |>.toString |>.take 5).toString.toUpper
  check (!needle.isEmpty) "Draft fixture is empty before value search"
  let value ← find session ["--value", needle, "--identifier", toString draft.identifier, "--depth", "64"]
  check ((value.rows.map (·.path)) == [draft.path]) "value substring did not match case-insensitively"

private def searches (session : Session) : IO Unit := do
  activate session
  let insideItem ← byId session "inside-item"
  searchScope session insideItem
  searchFilters session insideItem

private def defaultLimits (session : Session) : IO Unit := do
  let defaultTree ← success (← chrome session ["tree"])
  let explicitTree ← success (← chrome session ["tree", "--depth", "4", "--max-nodes", "250"])
  check (defaultTree == explicitTree) "tree defaults differ from depth 4 and max-nodes 250"
  let criteria := ["find", "--role", toString (← send session).role]
  let defaultFind ← success (← chrome session criteria)
  let explicitFind ← success (← chrome session (criteria ++ ["--depth", "8", "--limit", "25"]))
  check (defaultFind == explicitFind) "find defaults differ from depth 8 and limit 25"

private def treeLimits (session : Session) (inside : Row) : IO Unit := do
  let tiny ← tree session ["--max-nodes", "1", "--depth", "64"]
  check (tiny.rows.length == 1 && tiny.truncated) "tree node budget did not end with … truncated"
  let shallowTree ← tree session ["--depth", "0"]
  check (shallowTree.rows.length == 1 && shallowTree.truncated) "tree depth limit did not end with … truncated"
  let complete ← tree session ["--path", toString inside.path, "--depth", "64"]
  check (complete.rows.length > 1 && !complete.truncated) "could not observe the full inside subtree"
  let exactNodes ← tree session ["--path", toString inside.path, "--depth", "64", "--max-nodes", toString complete.rows.length]
  check (exactNodes.rows.length == complete.rows.length && !exactNodes.truncated)
    "tree marked a complete result truncated at the exact node budget"

private def findLimits (session : Session) (inside : Row) : IO Unit := do
  let criteria := ["--under", toString inside.path]
  let found ← findSubtree session inside.path
  check (found.rows.length > 1 && !found.truncated) "could not establish all matches in the fixture subtree"
  let limited ← find session (criteria ++ ["--depth", "64", "--limit", "1"])
  check (limited.rows.length == 1 && limited.truncated) "find limit did not end with … truncated"
  let exactMatches ← find session (criteria ++ ["--depth", "64", "--limit", toString found.rows.length])
  check (exactMatches.rows.length == found.rows.length && !exactMatches.truncated)
    "find marked complete results truncated at the exact result limit"
  let item ← byId session "inside-item"
  let shallowFind ← find session (criteria ++ ["--depth", "0", "--identifier", toString item.identifier])
  check (shallowFind.rows.isEmpty && shallowFind.truncated)
    "find depth limit must report truncation even when no matches were reached"

private def expectEmptyFind (session : Session) (args : List String) : IO Unit := do
  let stdout ← success (← chrome session ("find" :: args))
  let bytes := (toString stdout).utf8ByteSize
  check (bytes == 0) s!"expected zero bytes on stdout for no matches, got {bytes}: {repr stdout}"

private def findNoMatches (session : Session) : IO Unit := do
  activate session
  let inside ← byId session "inside-list"
  expectEmptyFind session ["--under", toString inside.path, "--identifier", "blindly4-no-such-id", "--depth", "64"]

private def findFocused (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let probe ← byId session "pointer-probe"
  focus session draft
  awaitCondition session.stand s!"focus on {draft.identifier}" (·.active == draft.identifier)
  let criteria := ["--under", toString probe.path, "--focused"]
  let found ← find session (criteria ++ ["--depth", "64"])
  check (found.rows.any (·.path == draft.path)) "find --focused missed Draft in the active application"
  check (found.rows.all (·.flags.contains .focused)) "find --focused returned an element without focus"
  let shallow ← find session (criteria ++ ["--depth", "0"])
  check (shallow.rows.all (·.path == probe.path)) "find --focused exceeded the requested depth"

private def findWithoutFocused (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let inside ← byId session "inside-list"
  focus session draft
  awaitCondition session.stand s!"focus on {draft.identifier}" (·.active == draft.identifier)
  expectEmptyFind session ["--under", toString inside.path, "--focused", "--depth", "64"]

private def limits (session : Session) : IO Unit := do
  activate session
  defaultLimits session
  let inside ← byId session "inside-list"
  treeLimits session inside
  findLimits session inside

private def roundTrip (session : Session) : IO Unit := do
  activate session
  let all ← tree session ["--path", "", "--depth", "0"]
  let root ← require all.rows.head? "missing application root for path round-trip"
  check (root.path == "") "application path must be empty"
  let identifiers := ["draft-field", "secondary-field", "send-button", "inside-list", "inside-item"]
  let sample ← identifiers.mapM (fun identifier => byId session (.ofString identifier))
  for expected in root :: sample do
    let reopened ← tree session ["--path", toString expected.path, "--depth", "0"]
    let actual ← single reopened.rows s!"tree --path {repr expected.path} --depth 0"
    check (actual.path == expected.path && actual.role == expected.role &&
      actual.title == expected.title && actual.identifier == expected.identifier)
      s!"rendered path {repr expected.path} did not resolve back to the same element"
  let missing := "999999.999999"
  expectError (← chrome session ["tree", "--path", missing, "--depth", "0"]) .stalePath

private def exactInput (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  for text in ["   Päper — Exact  42   ", "--help", ""] do
    input session draft text
    let state ← fresh session
    check (state.draft == text) s!"page received {repr state.draft}, expected {repr text}"
    check (state.active == draft.identifier) "Draft lost focus after input"
    check ((← frontPid) == session.stand.chrome) "Chrome lost the foreground after input"

private def multilineInput (session : Session) : IO Unit := do
  activate session
  let field ← byId session "multiline-field"
  for (supplied, expected) in [
      ("First\nsecond", "First\nsecond"),
      ("Third\r\nfourth", "Third\nfourth"),
      ("Fifth\rsixth", "Fifth\nsixth")] do
    input session field ""
    let before ← fresh session
    check ((toString before.multiline).isEmpty) "multiline fixture was not cleared"
    let expected ← if System.Platform.isLinux then do
      expectError (← inputCommand session field supplied) .draftMismatch
      pure ""
    else do
      input session field supplied
      pure expected
    let after ← fresh session
    check (after.multiline == expected) s!"expected multiline text {repr expected}, got {repr after.multiline}"
    check (after.multilineTypingKeys == before.multilineTypingKeys) "multiline input typed into the fixture"
    check (after.active == field.identifier && (← frontPid) == session.stand.chrome)
      "multiline input lost its focused foreground target"

private def foreground (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  focus session draft
  let before ← awaitState session.stand s!"focus on {draft.identifier}" (·.active == draft.identifier)
  check ((toString before.secondary).isEmpty) "Secondary must start empty"
  withForeignEditor session.bin session.stand fun foreignPid => do
    check (foreignPid != session.stand.chrome && (← frontPid) == foreignPid)
      "the foreign editor must take the foreground before input"
    let secondary ← byId session "secondary-field"
    let text := "Foreground input witness"
    input session secondary text
    let after ← fresh session
    check (after.secondary == text && after.active == secondary.identifier) "input did not reach its focused target"
    check (after.draft == before.draft && after.backgroundWrites == before.backgroundWrites)
      "input changed the original field or wrote while Chrome was in the background"
    check ((← frontPid) == session.stand.chrome) "Chrome was not foreground after input"

private def inputLosesFocus (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let secondary ← byId session "secondary-field"
  input session draft ""
  let text := String.join (List.replicate 128 "abcdefghijklmnopqrstuvwxyz0123456789 ")
  setMode session.stand .shiftFocus
  try
    let before ← snapshot session.stand
    check (before.draft == "" && before.active == draft.identifier) "Draft must start empty and focused"
    check before.focusShiftAt.isNone "the focus fixture shifted before typing began"
    let out ← inputCommand session draft text
    expectRefusal out
    let after ← fresh session
    let atShift ← require after.focusShiftAt "the fixture did not move focus after typing began"
    let entered := toString atShift
    check (entered.length >= 3 && entered.length < text.length && text.startsWith entered)
      "the fixture did not observe an incomplete prefix at the focus change"
    check (after.draft == atShift) "the CLI kept writing to Draft after focus moved"
    check (after.active == secondary.identifier && (← frontPid) == session.stand.chrome)
      "the fixture must keep Secondary focused in the same foreground window"
  finally
    setMode session.stand .normal

private def hover (session : Session) : IO Unit := do
  activate session
  let pad ← byId session "pointer-probe"
  let draft ← draftField session
  check ((← boundsOf pad).center != (← boundsOf draft).center)
    "Draft needs a different center from the pointer probe"
  pathAction (← chrome session ["hover", "--path", toString draft.path]) draft.path
  let beforeHover ← fresh session
  pathAction (← chrome session ["hover", "--path", toString pad.path]) pad.path
  let afterHover ← awaitState session.stand "pointer move after hover" (·.moves > beforeHover.moves)
  check (afterHover.downs == beforeHover.downs) "positive hover caused a pointer down"

private def windows (session : Session) : IO (List Row) := do
  let outline ← tree session ["--depth", "64", "--max-nodes", "10000"]
  check (!outline.truncated) "could not check all Chrome windows"
  let draft ← single (outline.rows.filter (·.identifier == "draft-field")) "Draft in Chrome tree"
  let branch ← require ((toString draft.path).splitOn ".").head? "missing window path above Draft"
  check (!branch.isEmpty) "Draft must be inside a browser window"
  let window ← require (outline.rows.find? (fun row => toString row.path == branch)) "missing Draft's window"
  return outline.rows.filter fun row => row.path != "" && Outline.parent row.path == "" && row.role == window.role

private def checkWitnessPoint (target witness : Session) (point : Float × Float) : IO Unit := do
  let frame ← boundsOf (← single (← windows witness) "pointer witness window")
  let (x, y) := point
  check (frame.x < x && x < frame.x + frame.width && frame.y < y && y < frame.y + frame.height)
    "test point must be inside the witness window"
  let targetWindows ← windows target
  check (!targetWindows.isEmpty) "target Chrome has no windows"
  for row in targetWindows do
    let bounds ← boundsOf row
    check (bounds.x + bounds.width <= frame.x) "target and witness Chrome windows must sit side by side"

private def click (session : Session) (point : Float × Float) : IO IO.Process.Output :=
  chrome session ["click", "--x", toString point.1, "--y", toString point.2]

private def checkClickConfirmation (confirmed : Bool) (message : String) : IO Unit := do
  unless confirmed do
    logStep s!"click confirmation failed: {message}"
    fail message

private def awaitSecondaryClick (witness : Session) (before : State) : IO State := do
  let point := (← boundsOf (← byId witness "secondary-field")).center
  okOnly (← click witness point)
  let after ← awaitState witness.stand "click on witness Secondary" (·.clicks > before.clicks)
  checkClickConfirmation (after.secondaryClicks == before.secondaryClicks + 1)
    "witness did not confirm a click on Secondary"
  return after

private def foreignClick (session : Session) : IO Unit :=
  withStand session.witness .right fun stand => do
    let witness : Session := ⟨session.bin, stand, session.witness⟩
    check (stand.chrome != session.stand.chrome) "pointer witness must have a different PID"
    activate witness
    let probe ← draftField witness
    let point := (← boundsOf probe).center
    let secondaryPoint := (← boundsOf (← byId witness "secondary-field")).center
    check (secondaryPoint != point) "Draft and Secondary need distinct click points"
    checkWitnessPoint session witness point
    let initial ← fresh witness
    okOnly (← click witness point)
    let clickedDraft ← awaitState witness.stand "click on witness Draft" (·.clicks > initial.clicks)
    checkClickConfirmation (clickedDraft.focusedDraftClicks == initial.focusedDraftClicks + 1)
      "witness did not confirm one click and focus at the test point"
    let ready ← awaitSecondaryClick witness clickedDraft
    checkClickConfirmation (ready.clicks == initial.clicks + 2) "witness received an extra control click"

    activate session
    checkWitnessPoint session witness point
    let before ← fresh witness
    expectError (← click session point) .clickOutsideTarget
    check ((← frontPid) == session.stand.chrome) "the refused click moved the foreground away from the target"

    activate witness
    let marker := (← boundsOf (← send witness)).center
    check (marker != point && marker != secondaryPoint) "the control click must use a different point"
    okOnly (← click witness marker)
    let clickedSend ← awaitState witness.stand "control click on witness Send" (·.clicks > before.clicks)
    checkClickConfirmation (clickedSend.presses == before.presses + 1) "witness Send button did not confirm the control click"
    let after ← awaitSecondaryClick witness clickedSend
    checkClickConfirmation (after.clicks == before.clicks + 2 && after.downs == before.downs + 2)
      "witness received pointer activity from the refused click"

private def draftGuards (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let secondary ← byId session "secondary-field"
  let button ← send session
  let current := "Current draft"
  input session draft current
  let checkBoth (text : String) (checkError : IO.Process.Output → IO Unit) : IO Unit := do
    for run in [guardPress session button draft text, guardKey session draft text] do
      let before ← fresh session
      check (before.draft == current) "guard fixture did not hold the expected draft"
      checkError (← run)
      let after ← fresh session
      check (after.presses == before.presses && after.keyDowns == before.keyDowns)
        "a guarded press or key ran after refusal"
  awaitCondition session.stand s!"focus on {draft.identifier}" (·.active == draft.identifier)
  checkBoth "Different draft" (expectError · .draftMismatch)
  focus session secondary
  awaitCondition session.stand s!"focus on {secondary.identifier}" (·.active == secondary.identifier)
  checkBoth current expectRefusal
  focus session draft
  awaitCondition session.stand s!"focus on {draft.identifier}" (·.active == draft.identifier)
  withStand session.witness .right fun stand => do
    let witness : Session := ⟨session.bin, stand, session.witness⟩
    check (stand.chrome != session.stand.chrome) "foreground witness must have a different PID"
    activate witness
    let before ← fresh witness
    checkBoth current expectRefusal
    let after ← fresh witness
    check (after.keyDowns == before.keyDowns) "guarded input sent a key to the foreign app"
  activate session
  for text in [current, "a"] do
    input session draft text
    let before ← fresh session
    pathAction (← guardPress session button draft text) button.path
    let after ← fresh session
    check (after.presses == before.presses + 1) "matching guard did not send exactly once"
    focus session draft
    let beforeKey ← fresh session
    okOnly (← guardKey session draft text)
    let afterKey ← awaitState session.stand "guarded Return keydown" (·.keyDowns > beforeKey.keyDowns)
    check (afterKey.keyDowns == beforeKey.keyDowns + 1) "matching guard did not send exactly one key"

private def pressMatchingDescription (session : Session) (button : Row) (previous : UInt64) : IO Unit := do
  let description := toString button.description
  check (!description.isEmpty) "Chrome did not expose a description for Send"
  let needle := (description.take 8).toString
  pathAction (← chrome session ["press", "--path", toString button.path, "--expect-description", needle]) button.path
  let after ← fresh session
  check (after.presses == previous + 1) "description substring check did not allow the press"

private def pressChecks (session : Session) : IO Unit := do
  activate session
  let button ← send session
  let start ← fresh session
  pathAction (← chrome session ["press", "--path", toString button.path]) button.path
  let before ← fresh session
  check (before.presses == start.presses + 1) "unguarded press did not press exactly once"
  let wrongDescription := toString button.description ++ " [outside the observed description]"
  let mismatch ← chrome session ["press", "--path", toString button.path, "--expect-description", wrongDescription]
  expectError mismatch .targetMismatch
  let afterMismatch ← fresh session
  check (afterMismatch.presses == before.presses) "press ran despite a mismatched description"
  pressMatchingDescription session button afterMismatch.presses

private def assertNoPassword (out : IO.Process.Output) : IO Unit := do
  for stream in [out.stdout, out.stderr] do
    check (!(stream.contains fakePassword)) "password value escaped to process output"

private def password (session : Session) : IO Unit := do
  activate session
  let probe (args : Args) := invokeRaw session.bin args (·.replace fakePassword "<redacted>")
  let found ← probe ["find", "--identifier", "password-field", "--depth", "64"]
  assertNoPassword found
  let searched ← parse (← success found)
  let row ← single searched.rows "password field"
  check (row.identifier == "password-field" && row.redacted && row.value.isNone)
    "password search must emit value=<redacted>"
  let tree ← probe ["tree", "--pid", toString session.stand.chrome, "--path", toString row.path, "--depth", "0"]
  assertNoPassword tree
  let rendered ← parse (← success tree)
  check ((← single rendered.rows "password tree row").redacted) "tree did not redact the password"
  let focusedAction ← probe ["focus", "--pid", toString session.stand.chrome, "--path", toString row.path]
  assertNoPassword focusedAction
  pathAction focusedAction row.path
  awaitCondition session.stand s!"focus on {row.identifier}" (·.active == row.identifier)
  let focused ← probe [
    "find", "--pid", toString session.stand.chrome, "--identifier", toString row.identifier, "--focused", "--depth", "64"
  ]
  assertNoPassword focused
  let rendered ← parse (← success focused)
  let focusedRow ← single rendered.rows "focused password"
  check (focusedRow.redacted && focusedRow.flags.contains .focused)
    "find --focused did not return the redacted password field"
  let byValue ← probe ["find", "--value", fakePassword, "--depth", "64"]
  assertNoPassword byValue
  let matchedRows ← parse (← success byValue)
  check (matchedRows.rows.isEmpty) "password contents were usable by the value filter"
  let denied ← probe ["input", "--pid", toString session.stand.chrome, "--path", toString row.path, "--text", "replacement"]
  assertNoPassword denied
  expectError denied .notWritable
  check (← (·.passwordUnchanged) <$> fresh session) "password changed after refusal"

private inductive ClipboardChange where
  | unchanged | foreignWrite

private def verifyPaste (session : Session) (mode : FixtureMode) (text : String)
    (enter : IO Unit) : IO Unit := do
  try
    setMode session.stand mode
    let before ← snapshot session.stand
    enter
    let after ← fresh session
    check (after.pastes == before.pastes + 1) "stand did not receive exactly one paste"
    check (after.draft == text) s!"page received {repr after.draft}, expected {repr text}"
  finally
    warnCleanup "reset paste fixture mode" (setMode session.stand .normal)

private def withWindowsTextClipboard (run : WindowsClipboard.Request → IO α) : IO α :=
  WindowsClipboard.withClipboard fun request => do
    let .ofString original := originalClipboard
    check ((← request ("text " ++ original)).text == original) "could not seed the Windows clipboard"
    run request

private def observePaste (stand : Stand) (capture : IO WindowsClipboard.Snapshot) (run : IO Unit) :
    IO WindowsClipboard.Snapshot := do
  let observed ← IO.mkRef none
  withPasteObserver stand (do observed.set (some (← capture.toBaseIO))) run
  IO.ofExcept (← require (← observed.get) "stand did not observe the clipboard during paste")

private def verifyForeignWrite (stand : Stand) (request : WindowsClipboard.Request) (text : String)
    (run : IO Unit) : IO Unit := do
  let .ofString foreign := foreignClipboard
  let state ← observePaste stand (request ("foreign " ++ foreign)) run
  check (state.text == text) s!"foreign write observed clipboard text {repr state.text} during paste"

private def clipboardCase (session : Session) (change : ClipboardChange) : IO Unit := do
  activate session
  let draft ← draftField session
  let (mode, text, expected, writes, restored) := match change with
    | .unchanged => (FixtureMode.paste, "Exact restored paste 915", originalClipboard, (0 : UInt64), true)
    | .foreignWrite => (.foreignPaste, "Exact foreign paste 914", foreignClipboard, 1, false)
  let test := fun readClipboard => do
    let changes ← session.stand.clipboardChanges.get
    verifyPaste session mode text (input session draft text (some restored))
    check ((← session.stand.clipboardChanges.get) == changes + writes)
      "clipboard fixture did not observe the expected foreign change"
    check ((← readClipboard) == expected) "clipboard contents differ from the expected post-paste value"
  if System.Platform.isWindows then
    withWindowsTextClipboard fun request => do
      let readClipboard := return ClipboardText.ofString (← request "read").text
      if mode == .foreignPaste then
        verifyForeignWrite session.stand request text (test readClipboard)
      else
        test readClipboard
  else
    let start ← clipboard
    try
      copy originalClipboard
      test clipboard
    finally
      warnCleanup "restore macOS clipboard" (copy start)

private def windowsPasteText := "Exact paste ЖЫЁЩ 🙂"

private def windowsImageClipboard (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  WindowsClipboard.withClipboard fun request => do
    let seeded ← request "image"
    let pixels := some #["2", "1", "FFFF0000", "FF0000FF"]
    check (seeded.image == pixels && seeded.text.isEmpty) s!"could not seed clipboard bitmap: {repr seeded}"
    verifyPaste session .paste windowsPasteText (input session draft windowsPasteText (some true))
    let actual ← request "read"
    check (actual.image == pixels && actual.text.isEmpty) s!"clipboard bitmap was not restored: {repr actual}"

private def windowsTypePreservesBitmap (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  input session draft ""
  focus session draft
  let before ← fresh session
  check (before.active == draft.identifier && before.draft == "") "Draft must start empty and focused"
  WindowsClipboard.withClipboard fun request => do
    let seeded ← request "image"
    check (seeded.image == some #["2", "1", "FFFF0000", "FF0000FF"] && seeded.text.isEmpty)
      s!"could not seed clipboard bitmap: {repr seeded}"
    let original ← request "image-bytes"
    let bytes ← require original.bitmapBytes "could not serialize the seeded clipboard bitmap"
    check (!bytes.isEmpty) "seeded clipboard bitmap had no bytes"
    okOnly (← chrome session ["type", "--text", windowsPasteText])
    let after ← awaitTypedText session.stand (·.draft) windowsPasteText
    check (after.pastes == before.pastes) "stand received a paste during type"
    let actual ← request "image-bytes"
    check (actual.bitmapBytes == some bytes) "type changed the clipboard bitmap bytes"
    check (actual.formats == original.formats && actual.text == original.text)
      s!"type changed the clipboard formats or text: {repr actual}"

private def windowsInputFormats (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let .ofString original := originalClipboard
  withWindowsTextClipboard fun request => do
    let published ← observePaste session.stand (request "read") do
      verifyPaste session .paste windowsPasteText (input session draft windowsPasteText (some true))
    check (published.text == windowsPasteText)
      s!"temporary clipboard text was unavailable during input paste, observed {repr published.text}"
    check (published.formats.contains "Text") s!"clipboard did not advertise CF_TEXT: {repr published.formats}"
    check (published.formats.contains "ExcludeClipboardContentFromMonitorProcessing")
      s!"clipboard did not advertise the Windows history exclusion format: {repr published.formats}"
    check ((← request "read").text == original) "input did not restore the original clipboard text"

private def windowsNotepadUnicode (session : Session) : IO Unit :=
  withForeignEditor session.bin session.stand fun pid => do
    WindowsClipboard.withClipboard fun _ => do
      let emptyDocument ← WindowsClipboard.notepadText pid
      check (["", "\r", "\n", "\r\n"].contains emptyDocument) "Notepad must start with an empty document"
      let expected := windowsPasteText ++ emptyDocument
      okOnly (← invoke session.bin ["type", "--pid", toString pid, "--text", windowsPasteText])
      let actual ← try WindowsClipboard.notepadText pid (some expected) catch error =>
        fail s!"waiting for exact Notepad text {repr expected}: {error}"
      check (actual == expected) s!"Notepad received {repr actual}, expected {repr expected}"

private def x11Keycodes (output : CapturedText) : IO (List (String × List String)) := do
  check (!output.lines.isEmpty) "xmodmap did not report any keycodes"
  output.lines.mapM fun line => do
    let tokens := (toString line).split Char.isWhitespace |>.toStringList |>.filter (!·.isEmpty)
    let "keycode" :: code :: "=" :: symbols := tokens | fail s!"invalid xmodmap line: {line}"
    return (code, symbols)

private def linuxTextEntry (session : Session) : IO Unit := do
  activate session
  let field ← byId session "secondary-field"
  input session field ""
  let before ← fresh session
  check (before.secondary == "" && before.active == field.identifier) "Secondary must start empty and focused"
  let keycodes ← x11Keycodes (← system "/usr/bin/xmodmap" ["-pke"])
  let layout ← system "/usr/bin/setxkbmap" ["-query"]
  let checkKeymap := fun (operation : String) => do
    let current ← x11Keycodes (← system "/usr/bin/xmodmap" ["-pke"])
    check (keycodes.map Prod.fst == current.map Prod.fst) s!"{operation} changed the X11 keycode range"
    for ((code, old), (_, new)) in keycodes.zip current do
      check (old == new || old.all (· == "NoSymbol"))
        s!"{operation} changed occupied X11 keycode {code} from {repr old} to {repr new}"
    check ((← system "/usr/bin/setxkbmap" ["-query"]) == layout) s!"{operation} changed the X11 layout"
  okOnly (← chrome session ["key", "--key", "a"])
  okOnly (← chrome session ["type", "--text", "bcXYZ"])
  discard <| awaitTypedText session.stand (·.secondary) "abcXYZ"
  checkKeymap "Latin typing"
  let unicode := "яä€"
  input session field unicode
  let entered ← fresh session
  check (entered.secondary == unicode) s!"Secondary received {repr entered.secondary}, expected {repr unicode}"
  checkKeymap "Unicode input"

private def equivalentDrafts (session : Session) : IO Unit := do
  activate session
  let draft ← draftField session
  let button ← send session
  let nfc := "Café"
  let nfd := "Cafe" ++ String.singleton (Char.ofNat 0x301)
  check (nfc != nfd) "normalization fixtures have identical code points"
  for entered in [nfc, nfd] do
    input session draft entered
    let before ← fresh session
    check ([nfc, nfd].contains (toString before.draft) && before.active == draft.identifier)
      "input did not leave a canonically equivalent focused draft"
    let equivalent := if before.draft == nfc then nfd else nfc
    expectError (← guardPress session button draft "Cafè") .draftMismatch
    let refused ← fresh session
    check (refused.presses == before.presses) "Send counter changed after a refused press"
    pathAction (← guardPress session button draft equivalent) button.path
    let after ← fresh session
    check (after.presses == before.presses + 1) "canonically equivalent draft did not send exactly once"

private def scroll (session : Session) : IO Unit := do
  activate session
  let button ← send session
  let pad ← byId session "pointer-probe"
  let (x, y) := (← boundsOf pad).center
  pathAction (← chrome session ["hover", "--path", toString button.path]) button.path
  let before ← fresh session
  pathAction (← chrome session ["scroll", "--path", toString pad.path, "--direction", "down"]) pad.path
  let after ← awaitState session.stand "wheel event at the pointer probe" (·.wheels > before.wheels)
  check ((after.wheelX - x).abs <= 2 && (after.wheelY - y).abs <= 2)
    "scroll wheel event was not at the element's center"
  for direction in ["up", "left", "right"] do
    pathAction (← chrome session ["scroll", "--path", toString pad.path, "--direction", direction, "--amount", "3"]) pad.path

private def actionResponses (session : Session) : IO Unit := do
  activate session
  let permission ← action (← invoke session.bin ["request-permission"])
  checkFields permission ["ok", "granted"]
  let .decoded granted ← field permission "granted"
  check granted.getBool?.isOk "granted must be a Boolean"
  let secondary ← byId session "secondary-field"
  input session secondary ""
  okOnly (← chrome session ["type", "--text", "Typed 42"])
  okOnly (← chrome session ["key", "--key", "space"])
  discard <| awaitTypedText session.stand (·.secondary) "Typed 42 "
  let button ← send session
  let point := (← boundsOf button).center
  let before ← fresh session
  okOnly (← click session point)
  let after ← awaitState session.stand "click on Send" (·.presses > before.presses)
  check (after.presses == before.presses + 1) "click at Send's center did not press it once"

private def advertisedActions (session : Session) : IO Unit := do
  activate session
  let pad ← byId session "pointer-probe"
  let fixture ← tree session ["--path", toString pad.path, "--depth", "64"]
  for command in [AccessibilityAction.scrollTo, .showMenu] do
    match fixture.rows.find? (·.actions.contains command) with
    | some row =>
      pathAction (← chrome session [toString command, "--path", toString row.path]) row.path
      if command == .showMenu then okOnly (← chrome session ["key", "--key", "Escape"])
    | none => IO.println s!"SKIP {command} success: Chrome fixture did not advertise the action"

private def fixtureTests (session : Session) (witnessTest : Test) : List Test := [
  ⟨"Render tree fields, paths, and indentation", outlines session⟩,
  ⟨"Filter by exact ID and role, including the search root", searches session⟩,
  ⟨"Exit successfully with no output when find has no matches", findNoMatches session⟩,
  ⟨"Find focused elements within the requested depth", findFocused session⟩,
  ⟨"Emit no output when the subtree has no focused elements", findWithoutFocused session⟩,
  ⟨"Report truncation only when a limit omits elements", limits session⟩,
  ⟨"Reuse emitted paths and refuse a missing path", roundTrip session⟩,
  ⟨"Preserve whitespace, option-like text, and empty input", exactInput session⟩,
  ⟨"Handle multiline input with the available platform methods", multilineInput session⟩,
  ⟨"Activate the browser before entering text after the editor takes focus", foreground session⟩,
  ⟨"Stop typing when the target field loses focus", inputLosesFocus session⟩,
  witnessTest,
  ⟨"Move the pointer without pressing", hover session⟩,
  ⟨"Require a matching focused draft in the foreground for press and key", draftGuards session⟩,
  ⟨"Allow press only when the description matches", pressChecks session⟩,
  ⟨"Hide password values and refuse input to password fields", password session⟩
]

def run (bin : System.FilePath) (smoke := false) : IO (List TestName) := do
  let addresses ← loadAddresses
  withStand addresses.primary .left fun stand => do
    let session := ⟨bin, stand, addresses.witness⟩
    let witnessTest : Test := ⟨"Refuse a click in the second Chrome window", foreignClick session⟩
    if smoke then return ← runTests [witnessTest]
    let clipboardTests : List Test := if System.Platform.isOSX || System.Platform.isWindows then [
      ⟨"Restore an unchanged clipboard after paste", clipboardCase session .unchanged⟩,
      ⟨"Preserve a foreign clipboard write and report clipboardRestored=false", clipboardCase session .foreignWrite⟩
    ] else []
    let platformTests : List Test := if System.Platform.isWindows then [
      ⟨"Restore the clipboard bitmap after input", windowsImageClipboard session⟩,
      ⟨"Preserve clipboard bitmap bytes and deliver no paste during type", windowsTypePreservesBitmap session⟩,
      ⟨"Publish CF_TEXT and the Windows history exclusion format during input paste", windowsInputFormats session⟩,
      ⟨"Type Cyrillic and emoji into Notepad exactly", windowsNotepadUnicode session⟩
    ] else if System.Platform.isLinux then [
      ⟨"Type Latin text and input Unicode while preserving occupied X11 keycodes and layout", linuxTextEntry session⟩
    ] else if System.Platform.isOSX then [
      ⟨"Return accessible elements from tree and find by Finder PID", finderQueries bin⟩,
      ⟨"Find the window of a launching browser without a timeout", launchQueries bin⟩
    ] else []
    runTests (fixtureTests session witnessTest ++ clipboardTests ++ platformTests ++ [
      ⟨"Match NFC and NFD forms of the same focused draft", equivalentDrafts session⟩,
      ⟨"Scroll at the element center and return its path", scroll session⟩,
      ⟨"Return exact success responses for permission, type, key, and click", actionResponses session⟩,
      ⟨"Return exact success responses for advertised scroll-to and show-menu actions", advertisedActions session⟩
    ])

end Tests.Live
