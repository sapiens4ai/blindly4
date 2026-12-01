import Tests.Cli
import Tests.Live

open Tests

private inductive Suite where
  | cli | live

private def selectedSuite : IO Suite := do
  let live ← IO.getEnv "BLINDLY4_LIVE"
  return if live == some "1" then .live else .cli

def main : IO UInt32 := do
  try
    let bin ← requireEnv "BLINDLY4_BIN"
    let smoke := (← IO.getEnv "BLINDLY4_SMOKE") == some "1"
    let failures ← match ← selectedSuite with
    | .live =>
      check (System.Platform.isOSX || System.Platform.isLinux || System.Platform.isWindows)
        "BLINDLY4_LIVE=1 requires macOS, Linux/X11, or Windows"
      Live.run bin smoke
    | .cli => runTests (if smoke then (Cli.tests bin).take 5 else Cli.tests bin)
    match failures with
    | [] => return 0
    | _ :: _ => return 1
  catch error =>
    IO.eprintln s!"{error}"
    return 1
