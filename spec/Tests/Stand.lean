import Tests.Config
import Std.Async.Timer
import Std.Http.Server
import Std.Sync.Channel

namespace Tests.Stand

open Lean Std

inductive FixtureMode where
  | normal | paste | foreignPaste | shiftFocus
  deriving BEq, Inhabited

instance : ToString FixtureMode where
  toString
    | .normal => "normal"
    | .paste => "paste"
    | .foreignPaste => "foreign-paste"
    | .shiftFocus => "shift-focus"

instance : FromJson FixtureMode where
  fromJson? json := do
    let value ← json.getStr?
    let modes : List FixtureMode := [.normal, .paste, .foreignPaste, .shiftFocus]
    match modes.find? (fun mode => toString mode == value) with
    | some mode => pure mode
    | none => .error s!"unknown fixture mode {value}"

instance : ToJson FixtureMode := ⟨fun mode => toJson (toString mode)⟩

local instance (priority := high) : FromJson UInt64 where
  fromJson? json := do
    let value ← json.getNat?
    if value < UInt64.size then pure value.toUInt64 else .error "fixture counter exceeds UInt64"

local instance (priority := high) : ToJson UInt64 := ⟨fun value => toJson value.toNat⟩

structure State where
  tick : UInt64
  ticket : Option UInt64
  mode : FixtureMode
  draft : FieldText
  secondary : FieldText
  multiline : FieldText
  active : ElementId
  focusShiftAt : Option FieldText
  presses : UInt64
  clicks : UInt64
  focusedDraftClicks : UInt64
  secondaryClicks : UInt64
  moves : UInt64
  downs : UInt64
  wheels : UInt64
  wheelX : Float
  wheelY : Float
  keyDowns : UInt64
  multilineTypingKeys : UInt64
  pastes : UInt64
  backgroundWrites : UInt64
  passwordUnchanged : Bool
  deriving Inhabited, FromJson

private structure SnapshotRequest where
  ticket : UInt64
  mode : FixtureMode
  deriving ToJson

private inductive Event where
  | reported (state : State)
  | fixtureFailed (error : IO.Error)

private structure Fixture where
  mode : IO.Ref FixtureMode
  requests : CloseableChannel SnapshotRequest
  updates : CloseableChannel Event
  state : IO.Ref (Option State)
  failure : IO.Ref (Option IO.Error)
  ticket : IO.Ref UInt64
  clipboardChanges : IO.Ref UInt64
  pasteObserver : IO.Ref (Option (IO Unit))

structure Stand where
  chrome : UInt32
  private fixture : Fixture
  private exit : Task (Except IO.Error UInt32)

def Stand.clipboardChanges (stand : Stand) : IO.Ref UInt64 :=
  stand.fixture.clipboardChanges

def withPasteObserver (stand : Stand) (observe : IO Unit) (run : IO α) : IO α := do
  stand.fixture.pasteObserver.set (some observe)
  try run
  finally stand.fixture.pasteObserver.set none

inductive ClipboardText where
  | ofString (value : String)
  deriving BEq

def clipboard : IO ClipboardText := do
  return .ofString (toString (← system "/usr/bin/pbpaste" (.ofList [])))

def copy (value : ClipboardText) : IO Unit := do
  let .ofString text := value
  let output ← IO.Process.run { cmd := "/usr/bin/pbcopy" } (some text)
  check output.isEmpty "pbcopy wrote unexpected output"

def originalClipboard : ClipboardText := .ofString "blindly4-original-clipboard"
def foreignClipboard : ClipboardText := .ofString "blindly4-foreign-clipboard"
def fakePassword := "Blindly4-Fake-Secret-7291"

private def macAppInfo (key application : String) : IO String := do
  let out ← system "/usr/bin/lsappinfo" ["info", "-only", key, application]
  let [_, value] := (toString out).trimAscii.toString.splitOn "=" | fail s!"could not read {key} for {application}"
  return String.ofList (value.trimAscii.toString.toList.filter (· != '"'))

private def frontInfo (key : String) : IO String := do
  let front ← system "/usr/bin/lsappinfo" ["front"]
  macAppInfo key (toString front).trimAscii.toString

private def parsePid (value : String) : Option UInt32 := do
  let pid ← value.trimAscii.toString.toNat?
  if 0 < pid && pid < UInt32.size then some pid.toUInt32 else none

def activateFinder : IO UInt32 := do
  let output ← system "/usr/bin/open" ["-a", "Finder"]
  check (toString output).isEmpty "open Finder wrote unexpected output"
  require (parsePid (← macAppInfo "pid" "com.apple.finder")) "could not read the Finder PID"

private def x11WindowIds (property : String) : List String :=
  match property.splitOn "#" with
  | [_, value] =>
    let windows := (value.splitOn ",").map (·.trimAscii.toString)
    windows.filter (fun window => window.startsWith "0x" && window != "0x0")
  | _ => []

private def x11WindowPid (window : String) : IO (Option UInt32) := do
  let result ← raw "/usr/bin/xprop" ["-id", window, "_NET_WM_PID"]
  if result.exitCode != 0 then
    check ((result.stderr.splitOn "BadWindow").length > 1) result.stderr
    return none
  let [_, pid] := result.stdout.splitOn "=" | return none
  return parsePid pid

private def x11FrontPid : IO (Option UInt32) := do
  let active ← system "/usr/bin/xprop" ["-root", "_NET_ACTIVE_WINDOW"]
  let [window] := x11WindowIds (toString active) | return none
  x11WindowPid window

private def frontPid? : IO (Option UInt32) := do
  if System.Platform.isWindows then
    let output ← system (← Windows.powershell) (.ofList (Windows.shellArgs Windows.foregroundScript).toList)
    return parsePid (toString output)
  if System.Platform.isLinux then x11FrontPid else return parsePid (← frontInfo "pid")

def frontPid : IO UInt32 := do
  require (← frontPid?) "could not read the foreground PID"

private def chromeExited (result : Except IO.Error UInt32) : IO α := do
  let status ← IO.ofExcept result
  fail s!"Chrome exited {status}"

private def checkFixture (stand : Stand) : IO Unit := do
  if ← stand.fixture.updates.isClosed then chromeExited (← IO.wait stand.exit)
  if let some error ← stand.fixture.failure.get then throw error

private def withEventStream (owner : Option Stand) (command : String) (args : Array String)
    (run : IO String → IO α) : IO α := do
  let listener ← IO.Process.spawn {
    cmd := command, args, stdin := .null, stdout := .piped, stderr := .inherit
  }
  let exit ← IO.asTask listener.wait .dedicated
  try
    match owner with
    | none => run listener.stdout.getLine
    | some stand =>
      let browserExited ← IO.mapTask chromeExited stand.exit (sync := true)
      run do
        checkFixture stand
        let line ← IO.asTask listener.stdout.getLine .dedicated
        IO.ofExcept (← IO.waitAny [browserExited, line])
  finally
    logStep s!"wait for event listener {command} pid={listener.pid} to exit"
    warnCleanup s!"stop event listener {command} pid={listener.pid}" (stopChild listener exit)

private def withForegroundEvent (owner : Option Stand) (run : (String → IO Bool → IO Unit) → IO α) : IO α := do
  let linux := System.Platform.isLinux
  let command := if linux then "/usr/bin/xprop" else "/usr/bin/lsappinfo"
  let args := if linux then #["-spy", "-root", "_NET_ACTIVE_WINDOW"]
    else #["listen", "+becameFrontmost", "--", "front", "forever"]
  withEventStream owner command args fun receive => do
    let marker := if linux then "_NET_ACTIVE_WINDOW" else "ASN:"
    let source := if linux then "X11 _NET_ACTIVE_WINDOW" else "macOS becameFrontmost"
    logStep s!"wait for initial {source} notification"
    let initial ← receive
    check (initial.startsWith marker) s!"could not subscribe to foreground notifications: {repr initial}"
    run fun target isFront => do
      repeat
        logStep s!"wait for {source}: {target} in foreground"
        if ← isFront then break
        let notification ← receive
        check (!notification.isEmpty) "foreground notification stream closed"

def awaitActivation (stand : Stand) (activate : IO Unit) : IO Unit := do
  if System.Platform.isWindows then
    checkFixture stand
    activate
    logStep s!"verify Windows foreground window for Chrome pid={stand.chrome}"
    check ((← frontPid?) == some stand.chrome) s!"Chrome pid={stand.chrome} did not take the foreground"
    return ← checkFixture stand
  withForegroundEvent (some stand) fun awaitFront => do
    checkFixture stand
    activate
    awaitFront s!"Chromium pid={stand.chrome}" (return (← frontPid?) == some stand.chrome)
    checkFixture stand

private def awaitX11Window (stand : Stand) : IO Unit :=
  withEventStream (some stand) "/usr/bin/xprop" #["-spy", "-root", "_NET_CLIENT_LIST"] fun receive => do
    logStep s!"wait for initial X11 _NET_CLIENT_LIST for Chromium pid={stand.chrome}"
    let initial ← receive
    check (initial.startsWith "_NET_CLIENT_LIST") s!"could not subscribe to X11 client list: {repr initial}"
    let mut clients := toString (← system "/usr/bin/xprop" ["-root", "_NET_CLIENT_LIST"])
    repeat
      if ← (x11WindowIds clients).anyM (fun window => return (← x11WindowPid window) == some stand.chrome) then break
      logStep s!"wait for a window for Chromium pid={stand.chrome} in X11 _NET_CLIENT_LIST"
      clients ← receive
      check (!clients.isEmpty) "X11 client list notification stream closed"
    checkFixture stand

private def awaitWindowsWindow (stand : Stand) (pid : UInt32) : IO Unit := do
  let script := Windows.windowScript pid ++ "[Console]::WriteLine('ready')"
  withEventStream (some stand) (← Windows.powershell).toString (Windows.shellArgs script) fun receive => do
    logStep s!"wait for Windows input-idle and a main window for pid={pid}"
    let ready ← receive
    check (ready.trimAscii.toString == "ready") s!"could not verify a Windows main window for pid={pid}"
    checkFixture stand

private def bringTextEdit (file : System.FilePath) : IO Unit :=
  withForegroundEvent none fun awaitFront => do
    let output ← system "/usr/bin/open" ["-a", "TextEdit", file.toString]
    check (toString output).isEmpty "open TextEdit wrote unexpected output"
    awaitFront "TextEdit" (return (← frontInfo "bundleID") == "com.apple.TextEdit")

private def checkExit (process : String) (exit : Task (Except IO.Error UInt32)) : IO Unit := do
  let status ← IO.ofExcept (← IO.wait exit)
  check (status == 0) s!"{process} exited with status {status}"

private def removeTemporaryDirectory (path : System.FilePath) : IO Unit :=
  warnCleanup s!"remove temporary directory {path}" (IO.FS.removeDirAll path)

private def withEditorProcess (launch : IO.Process.SpawnArgs) (run : UInt32 → IO α) : IO α := do
  let editor ← IO.Process.spawn { launch with stdin := .null, stdout := .inherit, stderr := .inherit }
  let exit ← IO.asTask editor.wait .dedicated
  try
    run editor.pid
  finally
    let process := s!"{launch.cmd} pid={editor.pid}"
    warnCleanup s!"stop {process}" do
      if System.Platform.isWindows then
        unless ← IO.hasFinished exit do
          logStep s!"stop Notepad process tree pid={editor.pid} with taskkill"
          let output ← system (← Windows.powershell) (Windows.shellArgs (Windows.stopProcessTreeScript editor.pid)).toList
          unless (toString output).isEmpty do logStep (toString output)
        checkExit process exit
      else
        stopChild editor exit

def withForeignEditor (bin : System.FilePath) (stand : Stand) (run : UInt32 → IO α) : IO α := do
  if System.Platform.isWindows then
    let systemDir ← Windows.system32
    return ← withEditorProcess { cmd := (systemDir / "notepad.exe").toString, cwd := some systemDir } fun pid => do
      awaitWindowsWindow stand pid
      okOnly (← invoke bin ["activate", "--pid", toString pid])
      logStep s!"verify Windows foreground window for Notepad pid={pid}"
      check ((← frontPid?) == some pid) "Notepad did not take the foreground"
      run pid
  let dir ← IO.FS.createTempDir
  try
    let file := dir / "Blindly4 Acceptance Stand.txt"
    IO.FS.writeFile file "Blindly4 foreground witness.\n"
    if System.Platform.isLinux then
      withForegroundEvent (some stand) fun awaitFront => do
        withEditorProcess { cmd := "/usr/bin/gedit", args := #["--standalone", file.toString] } fun pid => do
          awaitFront s!"gedit pid={pid}" (return (← frontPid?) == some pid)
          run pid
    else
      bringTextEdit file
      run (← frontPid)
  finally
    removeTemporaryDirectory dir

private def nextState (stand : Stand) (event : String) (deadline : Option Nat := none) : IO State := do
  let source := s!"POST /state from Chromium pid={stand.chrome}: {event}"
  logStep s!"wait for {source}"
  try
    checkFixture stand
    let update ← match deadline with
      | none => stand.fixture.updates.sync.recv
      | some deadline => Async.Async.block do
        let remaining := deadline - (← IO.monoMsNow)
        let error := IO.userError s!"timed out waiting for {source}"
        if remaining == 0 then throw error
        let timer ← Async.Selector.sleep (.ofNat remaining)
        Async.Selectable.one #[
          .case stand.fixture.updates.recvSelector pure,
          .case timer (fun _ => throw error)
        ]
    match update with
    | some (.reported state) =>
      checkFixture stand
      let ticket := state.ticket.map toString |>.getD "none"
      logStep s!"received {source} (tick={state.tick}, ticket={ticket}, clicks={state.clicks}, downs={state.downs}, presses={state.presses}, focusedDraftClicks={state.focusedDraftClicks}, secondaryClicks={state.secondaryClicks})"
      return state
    | some (.fixtureFailed error) => throw error
    | none => chromeExited (← IO.wait stand.exit)
  catch error =>
    if ← stand.fixture.updates.isClosed then
      match ← IO.wait stand.exit with
      | .ok status => logStep s!"process exited (status={status}) while waiting for {source} ({error})"
      | .error exitError => logStep s!"error waiting for {source} (process exit: {exitError})"
    else
      logStep s!"error waiting for {source} ({error})"
    throw error

def snapshot (stand : Stand) : IO State := do
  checkFixture stand
  require (← stand.fixture.state.get) "no state received from Chrome fixture"

def fresh (stand : Stand) (event : String := "snapshot reply") (deadline : Option Nat := none) : IO State := do
  let ticket ← stand.fixture.ticket.modifyGet fun current => (current + 1, current + 1)
  let request : SnapshotRequest := ⟨ticket, ← stand.fixture.mode.get⟩
  stand.fixture.requests.sync.send request
  repeat
    let state ← nextState stand s!"{event} (ticket={request.ticket}, mode={request.mode})" deadline
    if state.ticket == some ticket then return state

private def awaitValue (stand : Stand) (event : String) (select : State → Option α) : IO α := do
  if let some result := select (← fresh stand event) then return result
  repeat
    if let some result := select (← nextState stand event) then return result

def awaitState (stand : Stand) (event : String) (condition : State → Bool) : IO State :=
  awaitValue stand event fun state => if condition state then some state else none

def awaitCondition (stand : Stand) (event : String) (condition : State → Bool) : IO Unit :=
  awaitValue stand event fun state => if condition state then some () else none

def awaitTypedText (stand : Stand) (field : State → FieldText) (expected : String) : IO State := do
  let deadline := some ((← IO.monoMsNow) + textDeliveryTimeoutMs)
  let event := s!"exact typed text {repr expected}"
  let mut state ← fresh stand event deadline
  while field state != expected do
    state ← nextState stand s!"{event} (last text: {repr (field state)})" deadline
  return state

def setMode (stand : Stand) (mode : FixtureMode) : IO Unit := do
  stand.fixture.mode.set mode
  let state ← fresh stand
  check (state.mode == mode) s!"fixture did not enter mode {mode}"

private def reportFailure (fixture : Fixture) (error : IO.Error) : IO Unit := do
  fixture.failure.set (some error)
  discard <| fixture.updates.trySend (.fixtureFailed error)

private def recordState (fixture : Fixture) (body : String) : IO Unit := do
  let state ← IO.ofExcept ((Json.parse body).bind (fromJson? (α := State)))
  fixture.state.set (some state)
  discard <| fixture.updates.trySend (.reported state)

private def handler (fixture : Fixture) (html : String) : Http.Server.StatelessHandler :=
  Http.Server.Handler.ofFn fun request => do
    try
      match request.line.method, toString request.line.uri with
      | .get, "/" => Http.Response.ok |>.html html
      | .get, "/snapshot" =>
        match ← Async.Async.ofTask (← fixture.requests.recv) with
        | some command => Http.Response.ok |>.json (toJson command).compress
        | none => Http.Response.withStatus .gone |>.text ""
      | .post, "/state" =>
        let body : String ← request.body.readAll (some 8192)
        recordState fixture body
        Http.Response.ok |>.text ""
      | .post, "/failure" =>
        let body : String ← request.body.readAll (some 8192)
        reportFailure fixture (IO.userError body)
        Http.Response.ok |>.text ""
      | .post, "/paste" =>
        let observer ← fixture.pasteObserver.get
        if let some observe := observer then observe
        if (← fixture.mode.get) == .foreignPaste then
          if observer.isNone then copy foreignClipboard
          fixture.clipboardChanges.modify (· + 1)
        Http.Response.ok |>.text ""
      | _, _ => Http.Response.notFound |>.text ""
    catch error =>
      reportFailure fixture (IO.userError s!"Chrome fixture: {error}")
      Http.Response.internalServerError |>.text ""

private def acceptFixture (socket : Async.TCP.Socket.Server) (stop : CancellationContext) :
    Async.Async (Option Async.TCP.Socket.Client) := do
  try
    Async.Selectable.one #[
      .case stop.doneSelector (fun _ => pure none),
      .case socket.acceptSelector (fun client => pure (some client))
    ]
  catch
    | error@(.resourceBusy 4082 _) =>
      if System.Platform.isWindows && (← stop.isCancelled) then pure none else throw error
    | error => throw error

private def withFixtureServer (address : Net.SocketAddressV4) (fixture : Fixture)
    (html : String) (run : IO α) : IO α := do
  let stopAccept ← CancellationContext.new
  let stopConnections ← CancellationContext.new
  let connections ← IO.mkRef (#[] : Array (Async.AsyncTask Unit))
  let activeHandlers ← Mutex.new (0 : Nat)
  let handlersDone ← IO.Promise.new (α := Unit)
  let handle := handler fixture html
  let tracked := Http.Server.Handler.ofFn fun request => do
    let started ← activeHandlers.atomically do
      if ← stopConnections.isCancelled then return false
      modify (· + 1)
      return true
    if !started then
      Http.Response.withStatus .gone |>.text ""
    else
      try handle.onRequest request
      finally
        activeHandlers.atomically do
          modify (· - 1)
          if (← get) == 0 && (← stopConnections.isCancelled) then handlersDone.resolve ()

  logStep s!"wait for fixture HTTP server to listen on {address}"
  let accepting ← do
    let socket ← Async.TCP.Socket.Server.mk
    socket.bind (.v4 address)
    socket.listen 1024
    socket.noDelay
    let loop : Async.Async Unit := do
      try
        while !(← stopAccept.isCancelled) do
          let some client ← acceptFixture socket stopAccept | break
          if ← stopAccept.isCancelled then break
          let pending ← (← connections.get).filterM fun task => return !(← IO.hasFinished task)
          let task ← (Http.Server.serveConnection client tracked {}).runIn stopConnections |>.asTask
          connections.set (pending.push task)
      catch error =>
        reportFailure fixture error
        throw error
    loop.asTask
  try run
  finally
    warnCleanup s!"stop fixture HTTP server on {address}" do
      logStep s!"stop accepting fixture HTTP connections on {address}"
      stopAccept.cancel .shutdown
      try IO.ofExcept (← IO.wait accepting)
      finally
        logStep s!"wait for fixture HTTP handlers on {address} to finish"
        try
          unless ← fixture.requests.isClosed do fixture.requests.close
        finally
          stopConnections.cancel .shutdown
          for task in ← connections.get do discard <| IO.wait task
          unless ← activeHandlers.atomically (return (← get) == 0) do
            IO.wait handlersDone.result!

structure Addresses where
  primary : Net.SocketAddressV4
  witness : Net.SocketAddressV4

def loadAddresses : IO Addresses := do
  let host ← fixtureHost
  let primary ← fixturePort "BLINDLY4_STAND_PORT"
  let witness ← fixturePort "BLINDLY4_WITNESS_PORT"
  check (primary != witness) "stand and witness ports must differ"
  return ⟨⟨host, primary⟩, ⟨host, witness⟩⟩

inductive WindowSide where
  | left | right

private def spawnChrome (chromePath profile : System.FilePath) (address : Net.SocketAddressV4)
    (side : WindowSide) :=
  let origin := "http://" ++ toString address ++ "/"
  let windowArgs := match System.Platform.isWindows, side with
    | true, .left => #["--window-position=0,40", "--window-size=500,650"]
    | true, .right => #["--window-position=520,40", "--window-size=500,650"]
    | false, .left => #["--window-position=20,40", "--window-size=720,820"]
    | false, .right => #["--window-position=760,40", "--window-size=500,820"]
  let platformArgs := if System.Platform.isLinux then
    #["--no-sandbox", "--ozone-platform=x11", "--disable-background-networking", "--disable-gpu",
      "--disable-dev-shm-usage"]
    else if System.Platform.isWindows then #["--disable-background-mode"] else #[]
  let page := if System.Platform.isOSX then s!"--app={origin}" else origin
  IO.Process.spawn {
    cmd := chromePath.toString
    args := #[
      s!"--user-data-dir={profile}", "--no-first-run", "--no-default-browser-check",
      "--disable-extensions", "--force-renderer-accessibility", "--test-type"
    ] ++ platformArgs ++ windowArgs.push page
    setsid := System.Platform.isLinux
    stdin := .null, stdout := .inherit, stderr := if System.Platform.isOSX then .null else .inherit
  }

private def stopChrome (child : IO.Process.Child cfg) (exit : Task (Except IO.Error UInt32))
    (chromePath profile : System.FilePath) : IO Unit := do
  let process := s!"{chromePath} pid={child.pid}"
  if System.Platform.isLinux then
    try child.kill catch
      | .noSuchThing .. => pure ()
      | error => throw error
    warnCleanup s!"wait for {process}" (checkExit process exit)
    logStep s!"wait for Chromium session {child.pid} processes to exit"
    let result ← raw "/usr/bin/pidwait" ["--session", toString child.pid]
    check (result.exitCode <= 1 && result.stderr.isEmpty)
      s!"pidwait failed for Chromium session {child.pid} ({result.exitCode}), stdout={repr result.stdout}, stderr={repr result.stderr}"
  else if System.Platform.isWindows then
    let output ← system (← Windows.powershell) (Windows.shellArgs (Windows.stopChromeScript child.pid profile)).toList
    unless (toString output).isEmpty do logStep (toString output)
    warnCleanup s!"wait for {process}" (checkExit process exit)
  else
    stopChild child exit

private def withChrome (fixture : Fixture) (chromePath : System.FilePath)
    (address : Net.SocketAddressV4) (side : WindowSide) (run : Stand → IO α) : IO α := do
  let profile ← IO.FS.createTempDir
  let child ← try spawnChrome chromePath profile address side catch error =>
    removeTemporaryDirectory profile
    throw error
  let exit ← IO.asTask (try child.wait finally fixture.updates.close) .dedicated
  let stand : Stand := ⟨child.pid, fixture, exit⟩
  try
    let ready ← nextState stand "initial page snapshot"
    check (ready.ticket.isNone && ready.mode == .normal) "invalid first snapshot from Chrome fixture"
    if System.Platform.isLinux then awaitX11Window stand
    if System.Platform.isWindows then awaitWindowsWindow stand child.pid
    run stand
  finally
    logStep s!"wait for Chromium pid={child.pid} to exit before removing {profile}"
    warnCleanup s!"stop Chromium pid={child.pid} and remove {profile}" do
      stopChrome child exit chromePath profile
      logStep s!"remove Chromium profile {profile}"
      removeTemporaryDirectory profile

def withStand (address : Net.SocketAddressV4) (side : WindowSide) (run : Stand → IO α) : IO α := do
  let chromePath ← fixtureBrowser
  let html ← IO.FS.readFile ("stand" / "index.html" : System.FilePath)
  let fixture : Fixture := {
    mode := ← IO.mkRef .normal, requests := ← CloseableChannel.new
    updates := ← CloseableChannel.new, state := ← IO.mkRef none, failure := ← IO.mkRef none, ticket := ← IO.mkRef 0
    clipboardChanges := ← IO.mkRef 0, pasteObserver := ← IO.mkRef none
  }
  withFixtureServer address fixture html (withChrome fixture chromePath address side run)

end Tests.Stand
