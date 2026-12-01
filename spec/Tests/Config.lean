import Tests.Harness
import Std.Net.Addr

namespace Tests

open Std

def fixtureHost : IO Net.IPv4Addr := do
  let value ← requireEnv "BLINDLY4_STAND_HOST"
  let host ← require (Net.IPv4Addr.ofString value.toString) "BLINDLY4_STAND_HOST must be an IPv4 address"
  check (host.octets[0] == 127) "BLINDLY4_STAND_HOST must be on the IPv4 loopback network"
  return host

def fixturePort (name : System.FilePath) : IO UInt16 := do
  let value ← requireEnv name
  let port ← require value.toString.toNat? s!"{name} must be a port number"
  check (0 < port && port <= 65535) s!"{name} must be between 1 and 65535"
  return port.toUInt16

def fixtureBrowser : IO System.FilePath := do
  if (← IO.getEnv "BLINDLY4_BROWSER").isSome then
    let binary ← requireEnv "BLINDLY4_BROWSER"
    check (← binary.pathExists) s!"BLINDLY4_BROWSER does not exist: {binary}"
    return binary
  if System.Platform.isWindows then
    for location in ["ProgramFiles", "ProgramFiles(x86)", "LOCALAPPDATA"] do
      if let some base ← IO.getEnv location then
        let path := System.FilePath.mk base / "Google" / "Chrome" / "Application" / "chrome.exe"
        if ← path.pathExists then return path
    return ← fail "Google Chrome must be installed on Windows or configured with BLINDLY4_BROWSER"
  if System.Platform.isLinux then
    let binary : System.FilePath := "/usr/bin/chromium"
    check (← binary.pathExists) "Install Chromium at /usr/bin/chromium or set BLINDLY4_BROWSER"
    return binary
  let relative : System.FilePath := "Google Chrome for Testing.app/Contents/MacOS/Google Chrome for Testing"
  let global : System.FilePath := "/Applications" / relative
  if ← global.pathExists then return global
  if let some home ← IO.getEnv "HOME" then
    let localPath := System.FilePath.mk home / "Applications" / relative
    if ← localPath.pathExists then return localPath
  fail "Chrome for Testing was not found in /Applications or ~/Applications. Set BLINDLY4_BROWSER to its executable."

end Tests
