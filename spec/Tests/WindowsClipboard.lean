import Tests.Harness

namespace Tests.WindowsClipboard

open Lean

structure Snapshot where
  text : String
  image : Option (Array String)
  formats : Array String
  bitmapBytes : Option String
  deriving FromJson, Repr

private def script := "
[Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)
Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing
function Set-ClipboardData($data) {
    [Windows.Forms.Clipboard]::SetDataObject($data, $true, 0, 0)
}
function Set-Text([string]$text) {
    $data = [Windows.Forms.DataObject]::new()
    $data.SetData([Windows.Forms.DataFormats]::UnicodeText, $false, $text)
    Set-ClipboardData $data
}
function Set-Image {
    $bitmap = [Drawing.Bitmap]::new(2, 1)
    try {
        $bitmap.SetPixel(0, 0, [Drawing.Color]::Red)
        $bitmap.SetPixel(1, 0, [Drawing.Color]::Blue)
        $data = [Windows.Forms.DataObject]::new()
        $data.SetImage($bitmap)
        Set-ClipboardData $data
    } finally { $bitmap.Dispose() }
}
function Read-Clipboard([bool]$includeBitmapBytes = $false) {
    $data = [Windows.Forms.Clipboard]::GetDataObject()
    $state = @{text = ''; image = $null; formats = @(); bitmapBytes = $null}
    if ($null -eq $data) { return $state }
    $state.formats = @($data.GetFormats($false))
    $state.text = [string]($data.GetData([Windows.Forms.DataFormats]::UnicodeText, $false))
    $image = $data.GetData([Windows.Forms.DataFormats]::Bitmap, $true)
    if ($null -ne $image) {
        try {
            $state.image = @($image.Width.ToString(), $image.Height.ToString())
            if ($image.Width -eq 2 -and $image.Height -eq 1) {
                $state.image += $image.GetPixel(0, 0).ToArgb().ToString('X8')
                $state.image += $image.GetPixel(1, 0).ToArgb().ToString('X8')
            }
            if ($includeBitmapBytes) {
                $stream = [IO.MemoryStream]::new()
                try {
                    $image.Save($stream, [Drawing.Imaging.ImageFormat]::Bmp)
                    $state.bitmapBytes = [Convert]::ToBase64String($stream.ToArray())
                } finally { $stream.Dispose() }
            }
        } finally { $image.Dispose() }
    }
    return $state
}
$original = [Windows.Forms.Clipboard]::GetDataObject()
try {
    [Console]::WriteLine('ready')
    while ($null -ne ($line = [Console]::ReadLine())) {
        $verb, $text = $line -split ' ', 2
        switch ($verb) {
            'read' { $state = Read-Clipboard }
            'image-bytes' { $state = Read-Clipboard $true }
            'text' { Set-Text $text; $state = Read-Clipboard }
            'image' { Set-Image; $state = Read-Clipboard }
            'foreign' { $state = Read-Clipboard; Set-Text $text }
            'stop' { return }
            default { throw ('Unknown clipboard request: ' + $verb) }
        }
        [Console]::WriteLine((ConvertTo-Json -InputObject $state -Compress))
    }
} finally {
    if ($null -eq $original) { [Windows.Forms.Clipboard]::Clear() }
    else { Set-ClipboardData $original }
}
"

abbrev Request := String → IO Snapshot

def withClipboard (run : Request → IO α) : IO α := do
  let shell ← Windows.powershell
  let (input, child) ← (← IO.Process.spawn {
    cmd := shell.toString, args := #["-Sta"] ++ Windows.shellArgs script
    stdin := .piped, stdout := .piped, stderr := .piped
  }).takeStdin
  let stderr ← IO.asTask child.stderr.readToEnd .dedicated
  let exit ← IO.asTask child.wait .dedicated
  let checkExit : IO Unit := do
    let status ← IO.ofExcept (← IO.wait exit)
    let errors ← IO.ofExcept (← IO.wait stderr)
    check (status == 0) s!"Windows clipboard PowerShell exited {status}: {errors}"
  let send := fun (command : String) => do
    input.putStrLn command
    input.flush
  let receive : IO String := do
    let line ← child.stdout.getLine
    if line.isEmpty then checkExit
    check (!line.isEmpty) "Windows clipboard PowerShell closed its output"
    return line.trimAscii.toString
  try
    check ((← receive) == "ready") "Windows clipboard PowerShell did not start"
    run fun command => do
      send command
      let line ← receive
      IO.ofExcept ((Json.parse line).bind fromJson?)
  finally
    warnCleanup "restore Windows clipboard and stop PowerShell" do
      unless ← IO.hasFinished exit do
        try send "stop"
        catch error =>
          checkExit
          throw error
      checkExit

def notepadText (pid : UInt32) (expected : Option String := none) : IO String := do
  let bytes := String.intercalate "," ((expected.getD "").toUTF8.data.toList.map toString)
  let expectedText := if expected.isSome then s!"[Text.Encoding]::UTF8.GetString([byte[]]@({bytes}))" else "$null"
  let command := s!"$editorPid = {pid}\n$expectedText = {expectedText}\n" ++ r#"
[Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)
Add-Type -Namespace Win32 -Name Notepad -MemberDefinition @'
public delegate bool ChildProc(IntPtr window, IntPtr parameter);
[DllImport("user32.dll", ExactSpelling = true)] public static extern bool EnumChildWindows(IntPtr parent, ChildProc callback, IntPtr parameter);
[DllImport("user32.dll", CharSet = CharSet.Unicode, ExactSpelling = true)] public static extern int GetClassNameW(IntPtr window, System.Text.StringBuilder name, int capacity);
[DllImport("user32.dll", CharSet = CharSet.Unicode, ExactSpelling = true)] public static extern IntPtr SendMessageW(IntPtr window, uint message, UIntPtr wParam, System.Text.StringBuilder text);
'@
$parent = (Get-Process -Id $editorPid).MainWindowHandle
if ($parent -eq [IntPtr]::Zero) { throw ('Notepad has no main window for PID ' + $editorPid) }
$editor = [IntPtr[]]::new(1)
[void][Win32.Notepad]::EnumChildWindows($parent, [Win32.Notepad+ChildProc]{
    param($window, $unused)
    $name = [Text.StringBuilder]::new(256)
    if ([Win32.Notepad]::GetClassNameW($window, $name, $name.Capacity) -ne 0 -and
        $name.ToString() -in @('Edit', 'RichEditD2DPT')) { $editor[0] = $window }
    return $editor[0] -eq [IntPtr]::Zero
}, [IntPtr]::Zero)
if ($editor[0] -eq [IntPtr]::Zero) { throw ('Notepad has no Edit or RichEditD2DPT descendant for PID ' + $editorPid) }
$clock = [Diagnostics.Stopwatch]::StartNew()
do {
    $length = [Win32.Notepad]::SendMessageW($editor[0], 0x000E, [UIntPtr]::Zero, $null).ToInt32()
    $text = [Text.StringBuilder]::new($length + 1)
    [void][Win32.Notepad]::SendMessageW($editor[0], 0x000D, [UIntPtr]::new([uint32]$text.Capacity), $text)
    if ($null -eq $expectedText -or $text.ToString().Equals($expectedText) -or $clock.ElapsedMilliseconds -gt 1950) { break }
    Start-Sleep -Milliseconds 50
} while ($clock.ElapsedMilliseconds -lt 2000)
[Console]::WriteLine((ConvertTo-Json -InputObject ($text.ToString()) -Compress))
"#
  let output ← system (← Windows.powershell) (Windows.shellArgs command).toList
  IO.ofExcept ((Json.parse (toString output)).bind Json.getStr?)

end Tests.WindowsClipboard
