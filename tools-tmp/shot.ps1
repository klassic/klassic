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
  [DllImport("user32.dll")] public static extern bool SetProcessDpiAwarenessContext(IntPtr c);
  [DllImport("user32.dll")] static extern int GetDisplayConfigBufferSizes(uint f, out uint p, out uint m);
  [DllImport("user32.dll")] static extern int QueryDisplayConfig(uint f, ref uint p, byte[] ps, ref uint m, byte[] ms, IntPtr t);
  [DllImport("user32.dll")] static extern int DisplayConfigGetDeviceInfo(byte[] i);
  [DllImport("user32.dll")] static extern int DisplayConfigSetDeviceInfo(byte[] i);
  [DllImport("user32.dll")] public static extern uint GetDpiForWindow(IntPtr h);
  [DllImport("user32.dll")] public static extern void keybd_event(byte k, byte s, int f, IntPtr e);
  public static string Dense(bool most) {
    uint p, m; GetDisplayConfigBufferSizes(2, out p, out m);
    byte[] ps = new byte[72 * p], ms = new byte[64 * m];
    int a = QueryDisplayConfig(2, ref p, ps, ref m, ms, IntPtr.Zero);
    byte[] g = new byte[32]; BitConverter.GetBytes(-3).CopyTo(g, 0); BitConverter.GetBytes(32).CopyTo(g, 4); Array.Copy(ps, 0, g, 8, 12);
    int b = DisplayConfigGetDeviceInfo(g);
    int lo = BitConverter.ToInt32(g, 20), cur = BitConverter.ToInt32(g, 24), hi = BitConverter.ToInt32(g, 28);
    byte[] t = new byte[24]; BitConverter.GetBytes(-4).CopyTo(t, 0); BitConverter.GetBytes(24).CopyTo(t, 4); Array.Copy(ps, 0, t, 8, 12);
    BitConverter.GetBytes(most ? hi : 0).CopyTo(t, 20);
    int c = DisplayConfigSetDeviceInfo(t);
    return "paths " + p + " query " + a + " get " + b + " lo " + lo + " cur " + cur + " hi " + hi + " set " + c;
  }
}
"@
[Shot]::SetProcessDpiAwarenessContext([IntPtr](-4)) | Out-Null
try { Set-DisplayResolution -Width 1920 -Height 1080 -Force } catch { "resolution: $_" }
Start-Sleep 2
[Shot]::Dense($true); Start-Sleep 2; [Shot]::Dense($true)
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
  "dpi $([Shot]::GetDpiForWindow($h))"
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

function Press($x,$y) { [Shot]::SetCursorPos($x,$y) | Out-Null; Start-Sleep -Milliseconds 100; [Shot]::mouse_event(2,0,0,0,0); [Shot]::mouse_event(4,0,0,0,0); Start-Sleep 1 }
function Center { [Shot]::keybd_event(0x5B,0,0,0); [Shot]::keybd_event(0x4E,0,0,0); [Shot]::keybd_event(0x4E,0,2,0); [Shot]::keybd_event(0x5B,0,2,0); Start-Sleep -Seconds 3 }
$r = New-Object Shot+R; $r.L = 960; $r.T = 0; $r.Rt = 1920; $r.B = 1080
Center
Press 1848 414
Center
$p = Start-Process ".\note2.exe" -PassThru -RedirectStandardOutput note2.log
Start-Sleep -Seconds 2
Take "banner" $r
Start-Sleep -Seconds 8
Center
Take "center" $r
Stop-Process $p
Get-Content note2.log
