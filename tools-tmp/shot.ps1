# Temporary: show what std.gui programs look like on a real Windows. The
# pictures go to the log as base64.
Add-Type -AssemblyName System.Drawing
Add-Type -ReferencedAssemblies System.Drawing @"
using System;
using System.Drawing;
using System.Runtime.InteropServices;
public static class Shot {
  [StructLayout(LayoutKind.Sequential)] public struct R { public int L, T, Rt, B; }
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr FindWindow(string c, string t);
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out R r);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
  [DllImport("user32.dll")] public static extern bool SetProcessDPIAware();
}
"@
[Shot]::SetProcessDPIAware() | Out-Null
foreach ($pair in @(@("examples\gui_canvas","gui_canvas","Sketch"), @("examples\gui_canvas","canvas2","Sketch"))) {
  $source, $name, $title = $pair
  & target\debug\klassic.exe build "$source.kl" -o "$name.exe"
  $p = Start-Process ".\$name.exe" -PassThru
  Start-Sleep -Seconds 4
  $h = [Shot]::FindWindow("KlassicWindow", $title)
  [Shot]::SetForegroundWindow($h) | Out-Null
  Start-Sleep -Seconds 1
  $r = New-Object Shot+R
  [Shot]::GetWindowRect($h, [ref]$r) | Out-Null
  $w = $r.Rt - $r.L; $t = $r.B - $r.T
  Write-Host "$name window $w x $t"
  $bmp = New-Object System.Drawing.Bitmap $w, $t
  $g = [System.Drawing.Graphics]::FromImage($bmp)
  $g.CopyFromScreen($r.L, $r.T, 0, 0, $bmp.Size)
  $ms = New-Object System.IO.MemoryStream
  $bmp.Save($ms, [System.Drawing.Imaging.ImageFormat]::Png)
  $b = [Convert]::ToBase64String($ms.ToArray())
  for ($i = 0; $i -lt $b.Length; $i += 4000) {
    Write-Host "SHOT $name $($b.Substring($i, [Math]::Min(4000, $b.Length - $i)))"
  }
  Stop-Process -Id $p.Id -Force
}
