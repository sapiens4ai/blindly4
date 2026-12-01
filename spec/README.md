# Blindly4 acceptance tests

Run from `spec/` with the Lean toolchain specified in `lean-toolchain`. Set
`BLINDLY4_BIN` to the absolute path of the compiled CLI.

Always run the executable under an **external timeout**. The harness waits
for browser, foreground, and process events. The outer runner supplies the
deadline for the entire suite, including fixture startup and cleanup. Use GNU
`timeout` (named `gtimeout` on macOS when installed with Homebrew), or set an
equivalent process-group timeout in CI.

Set `BLINDLY4_SMOKE=1` for the first five CLI tests or the single live test with
two Chrome windows. Run both smoke modes before setting `BLINDLY4_SMOKE=0`
for the full suites.

```sh
lake build
export BLINDLY4_BIN=/absolute/path/to/blindly4
gtimeout --kill-after=10s 10m env BLINDLY4_LIVE=0 .lake/build/bin/acceptance
```

The live suite uses two temporary browser profiles and distinct loopback TCP
ports. Each browser reports page readiness and subsequent events over its port.
Tree and find queries use the fixture's PID so paths refer to the same browser
while the foreground changes.
The pointer test checks the two windows' bounds after the target activates and
uses the witness page's click events to check that the refused click never
reached it.

Set `BLINDLY4_BROWSER` to the absolute path of the Chrome or Chromium executable
to use it for both windows. Leave it unset to use `/usr/bin/chromium` on Linux or
the standard Google Chrome installation on Windows. On macOS, the default is
`Google Chrome for Testing.app` in `/Applications` or `~/Applications`. In Docker,
pass the variable to the container and use a path visible inside it.

## macOS

Use Chrome for Testing, TextEdit, Accessibility permission for the CLI, and
enough desktop space for two side-by-side browser windows. Choose two free
ports.

```sh
export BLINDLY4_STAND_HOST=127.0.0.1
export BLINDLY4_STAND_PORT=43181
export BLINDLY4_WITNESS_PORT=43182
gtimeout --kill-after=10s 10m env BLINDLY4_LIVE=1 .lake/build/bin/acceptance
```

## Linux in Docker

Run these commands from the repository root. Mount a compiled Linux `blindly4`
for the image's CPU architecture at `/mnt/blindly4`.

```sh
docker build --target live -t blindly4-spec-live -f spec/stand/linux/Dockerfile .
docker run --rm --init -e BLINDLY4_BIN=/mnt/blindly4 \
  --mount type=bind,src=/absolute/path/to/linux/blindly4,dst=/mnt/blindly4,readonly \
  blindly4-spec-live
```

The image starts Xvfb, Openbox, and a D-Bus accessibility session. Chromium
serves as the browser fixture. The live suite uses gedit to take the
foreground and `xprop` to report focus changes. The Unicode typing test reads
the X11 keymap and layout with `xmodmap` and `setxkbmap`. The loopback ports
default to 43181 and 43182 and can be set with `BLINDLY4_STAND_PORT` and
`BLINDLY4_WITNESS_PORT`.

## Windows

Run from an agent in the VPS's interactive desktop session, with Google Chrome,
Notepad, and enough desktop space for two side-by-side windows. Use the compiled
Windows CLI and the external deadline described above.

The clipboard cases use Windows PowerShell in STA mode and Windows Forms to
check text, bitmap pixels, and the formats advertised during paste. The
history case checks the exclusion format on the temporary clipboard. The
Notepad case reads the editor through Windows UI Automation.

```powershell
Set-Location spec
lake build
$env:BLINDLY4_BIN = 'C:\path\to\blindly4.exe'
$env:BLINDLY4_STAND_HOST = '127.0.0.1'
$env:BLINDLY4_STAND_PORT = '43181'
$env:BLINDLY4_WITNESS_PORT = '43182'
$env:BLINDLY4_LIVE = '1'
& .\.lake\build\bin\acceptance.exe
```
