import Lean.Data.Json

namespace Tests.Windows

open Lean

def system32 : IO System.FilePath := do
  let some root ← IO.getEnv "SystemRoot" | throw (IO.userError "SystemRoot is required on Windows")
  return System.FilePath.mk root / "System32"

def powershell : IO System.FilePath := do
  return (← system32) / "WindowsPowerShell" / "v1.0" / "powershell.exe"

def shellArgs (command : String) : Array String :=
  #["-NoProfile", "-NonInteractive", "-Command", "$ErrorActionPreference = 'Stop'; " ++ command]

private def quoteArgument (argument : String) : String := Id.run do
  let mut quoted := "\""
  let mut backslashes := 0
  for char in argument.toList do
    if char == '\\' then
      backslashes := backslashes + 1
    else
      let count := if char == '"' then 2 * backslashes + 1 else backslashes
      quoted := (quoted ++ String.ofList (List.replicate count '\\')).push char
      backslashes := 0
  return (quoted ++ String.ofList (List.replicate (2 * backslashes) '\\')).push '"'

private def launchScript := "
$reader = [IO.StreamReader]::new([Console]::OpenStandardInput(), [Text.Encoding]::UTF8)
$payload = ConvertFrom-Json -InputObject ($reader.ReadToEnd())
$info = [Diagnostics.ProcessStartInfo]::new()
$info.FileName = $payload.exe
$info.Arguments = $payload.arguments
$info.UseShellExecute = $false
$info.CreateNoWindow = $true
$info.RedirectStandardOutput = $true
$info.RedirectStandardError = $true
$process = [Diagnostics.Process]::Start($info)
$stdout = $process.StandardOutput.BaseStream.CopyToAsync([Console]::OpenStandardOutput())
$stderr = $process.StandardError.BaseStream.CopyToAsync([Console]::OpenStandardError())
$process.WaitForExit()
[void]$stdout.GetAwaiter().GetResult()
[void]$stderr.GetAwaiter().GetResult()
exit $process.ExitCode
"

def runCli (bin : System.FilePath) (args : List String) : IO IO.Process.Output := do
  let payload := Json.mkObj [
    ("exe", toJson bin.toString),
    ("arguments", toJson (String.intercalate " " (args.map quoteArgument)))
  ]
  IO.Process.output { cmd := (← powershell).toString, args := shellArgs launchScript }
    (some payload.compress)

def foregroundScript := "
Add-Type -AssemblyName UIAutomationClient
$node = [System.Windows.Automation.AutomationElement]::FocusedElement
$root = [System.Windows.Automation.AutomationElement]::RootElement
$walker = [System.Windows.Automation.TreeWalker]::RawViewWalker
for ($depth = 0; $depth -lt 64 -and $null -ne $node; $depth++) {
    $parent = $walker.GetParent($node)
    if ($null -eq $parent -or $parent.Equals($root)) {
        if (!$node.Equals($root)) { [Console]::WriteLine($node.Current.ProcessId) }
        break
    }
    $node = $parent
}
"

def windowScript (pid : UInt32) :=
  s!"$process = Get-Process -Id {pid}\n" ++ "
if (!$process.WaitForInputIdle()) { throw 'Process did not become input-idle' }
$process.Refresh()
if ($process.MainWindowHandle -eq [IntPtr]::Zero) { throw 'Process has no main window' }
"

private def processTreeCommands := "
function Get-TrackedProcess([uint32]$processId) {
    $process = Get-Process -Id $processId -ErrorAction SilentlyContinue
    if ($process) {
        try { $null = $process.Handle; $process } catch { if (!$process.HasExited) { throw } }
    }
}
function Stop-TrackedTree($process) {
    if ($process.HasExited) { return }
    $ErrorActionPreference = 'Continue'
    $output = & ($env:SystemRoot + '/System32/taskkill.exe') /PID $process.Id /T /F 2>&1
    if ($LASTEXITCODE -ne 0 -and !$process.HasExited) {
        throw ('taskkill failed for fixture process ' + $process.Id + ': ' + ($output -join [Environment]::NewLine))
    }
    $process.WaitForExit()
}
"

def stopProcessTreeScript (pid : UInt32) :=
  processTreeCommands ++ s!"$process = Get-TrackedProcess {pid}\n" ++
  "if ($process) { Stop-TrackedTree $process }\n"

def stopChromeScript (pid : UInt32) (profile : System.FilePath) :=
  s!"$mainPid = {pid}\n$profile = '" ++ profile.toString.replace "'" "''" ++ "'\n" ++
  processTreeCommands ++ "
$owned = [Collections.Generic.HashSet[uint32]]::new()
[void]$owned.Add($mainPid)
function Get-TrackedProcesses {
    $records = @(Get-CimInstance Win32_Process)
    foreach ($record in $records) {
        if ($record.Name -in @('chrome.exe', 'chrome_crashpad_handler.exe') -and $record.CommandLine -and
            $record.CommandLine.IndexOf($profile, [StringComparison]::OrdinalIgnoreCase) -ge 0) {
            [void]$owned.Add($record.ProcessId)
        }
    }
    do {
        $count = $owned.Count
        foreach ($record in $records) {
            if ($owned.Contains($record.ParentProcessId)) { [void]$owned.Add($record.ProcessId) }
        }
    } while ($owned.Count -ne $count)
    foreach ($record in $records) {
        if ($owned.Contains($record.ProcessId)) { Get-TrackedProcess $record.ProcessId }
    }
}
$processes = @(Get-TrackedProcesses)
$browser = $processes | Where-Object { $_.Id -eq $mainPid }
if ($browser) { Stop-TrackedTree $browser }
foreach ($process in $processes) { Stop-TrackedTree $process }
foreach ($process in (Get-TrackedProcesses)) { Stop-TrackedTree $process }
"

end Tests.Windows
