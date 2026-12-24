# Temporary: show what std.gui programs look like on a real Windows. The
# pictures go to the log as base64.
Add-Type -AssemblyName System.Drawing
Add-Type -AssemblyName System.Windows.Forms
Add-Type -ReferencedAssemblies System.Drawing @"
using System;
using System.Drawing;
using System.Runtime.InteropServices;
public static class Shot {
  [StructLayout(LayoutKind.Sequential)] public struct R { public int L, T, Rt, B; }
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr FindWindow(string c, string t);
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out R r);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
  [DllImport("user32.dll")] public static extern bool SetCursorPos(int x, int y);
  [DllImport("user32.dll")] public static extern void mouse_event(int f, int x, int y, int d, IntPtr e);
  [DllImport("user32.dll")] public static extern bool SetProcessDPIAware();
}
"@
[Shot]::SetProcessDPIAware() | Out-Null
(Get-CimInstance Win32_OperatingSystem).Caption
function Take($name, $r) {
  $w = $r.Rt - $r.L; $t = $r.B - $r.T
  $bmp = New-Object System.Drawing.Bitmap $w, $t
  $g = [System.Drawing.Graphics]::FromImage($bmp)
  $g.CopyFromScreen($r.L, $r.T, 0, 0, $bmp.Size)
  $ms = New-Object System.IO.MemoryStream
  $bmp.Save($ms, [System.Drawing.Imaging.ImageFormat]::Png)
  $b = [Convert]::ToBase64String($ms.ToArray())
  for ($i = 0; $i -lt $b.Length; $i += 4000) {
    Write-Host "SHOT $name $($b.Substring($i, [Math]::Min(4000, $b.Length - $i)))"
  }
}
$runs = Get-Content tools-tmp/runs.json | ConvertFrom-Json
foreach ($run in $runs) {
  $name = $run.program
  if (-not (Test-Path "$name.exe")) { & target\debug\klassic.exe build "tools-tmp\$name.kl" -o "$name.exe" }
  $env:THEME = $run.theme
  $p = Start-Process ".\$name.exe" -PassThru -RedirectStandardOutput "$name.log" -RedirectStandardError "$name.err"
  Start-Sleep -Seconds 3
  $h = [Shot]::FindWindow("KlassicWindow", $run.title)
  [Shot]::SetForegroundWindow($h) | Out-Null
  $n = 0
  foreach ($step in $run.steps) {
    $a = $step -split ' ', 3
    $r = New-Object Shot+R
    [Shot]::GetWindowRect($h, [ref]$r) | Out-Null
    if ($a[0] -eq 'key') { [System.Windows.Forms.SendKeys]::SendWait($a[1]) }
    elseif ($a[0] -ne 'none') {
      [Shot]::SetCursorPos($r.L + [int]$a[1], $r.T + [int]$a[2]) | Out-Null
      Start-Sleep -Milliseconds 100
      if ($a[0] -eq 'click') { [Shot]::mouse_event(2,0,0,0,0); [Shot]::mouse_event(4,0,0,0,0) }
      if ($a[0] -eq 'double') { [Shot]::mouse_event(2,0,0,0,0); [Shot]::mouse_event(4,0,0,0,0); [Shot]::mouse_event(2,0,0,0,0); [Shot]::mouse_event(4,0,0,0,0) }
      if ($a[0] -eq 'right') { [Shot]::mouse_event(8,0,0,0,0); [Shot]::mouse_event(16,0,0,0,0) }
    }
    Start-Sleep -Milliseconds 700
    [Shot]::GetWindowRect($h, [ref]$r) | Out-Null
    Take "$($run.tag)$n" $r
    $n++
  }
  Stop-Process -Id $p.Id -Force -ErrorAction SilentlyContinue
  Start-Sleep -Milliseconds 300
  Get-Content "$name.log", "$name.err"
}
