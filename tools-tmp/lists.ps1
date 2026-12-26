# Temporary: how a rich edit control counts nested lists.
Add-Type -AssemblyName System.Drawing, System.Windows.Forms
Add-Type @"
using System; using System.Runtime.InteropServices;
public static class PF {
  [DllImport("user32.dll")] static extern IntPtr SendMessage(IntPtr h, int m, IntPtr w, byte[] l);
  public static void Set(IntPtr h, int kind, int level, int start, int style) {
    byte[] b = new byte[188];
    BitConverter.GetBytes(188).CopyTo(b, 0);
    BitConverter.GetBytes(1 + 4 + 8 + 32 + 8192 + 16384 + 32768).CopyTo(b, 4);
    b[8] = (byte)kind; BitConverter.GetBytes(360 * level).CopyTo(b, 12);
    BitConverter.GetBytes(kind == 0 ? 0 : 360).CopyTo(b, 20); b[24] = 1;
    if (kind != 0) { BitConverter.GetBytes((short)start).CopyTo(b, 176); BitConverter.GetBytes((ushort)style).CopyTo(b, 178); BitConverter.GetBytes((short)360).CopyTo(b, 180); }
    SendMessage(h, 1095, IntPtr.Zero, b);
  }
}
"@
$f = New-Object System.Windows.Forms.Form; $f.Width = 1000; $f.Height = 420; $f.StartPosition = 'Manual'; $f.TopMost = $true
# kind, level, number wanted
$lines = @(2,0,1),@(2,0,2),@(2,1,1),@(2,1,2),@(2,0,3),@(1,1,0),@(2,0,4),@(0,0,0),@(2,0,1),@(1,0,0),@(2,0,1),@(2,0,2),@(2,1,1),@(2,0,3),@(0,0,0),@(2,0,1),@(2,1,1),@(2,2,1),@(2,2,2),@(2,1,2),@(2,0,2),@(2,0,3)
foreach ($way in 0..2) {
  $t = New-Object System.Windows.Forms.RichTextBox; $t.Left = 10 + 320 * $way; $t.Top = 5; $t.Width = 300; $t.Height = 360; $f.Controls.Add($t)
  $null = $t.Handle
  $t.Text = ($lines | ForEach-Object { "kind $($_[0]) level $($_[1]) wants $($_[2])" }) -join "`n"
  $first = 1; $before = $null
  for ($i = 0; $i -lt $lines.Count; $i++) {
    $l = $lines[$i]
    $fresh = $before -eq $null -or $before[0] -ne $l[0] -or $before[1] -ne $l[1]
    if ($fresh) { $first = $l[2] }
    $before = $l
    $t.Select($t.GetFirstCharIndexFromLine($i), 0)
    [PF]::Set($t.Handle, $l[0], $l[1], $(if ($way -eq 1) { $l[2] } elseif ($way -eq 0 -or $fresh) { $first } else { 1 }), $(if ($way -eq 1 -or $fresh) { 0x8200 } else { 0x200 }))
  }
  "class way $way"
}
$f.Show(); $f.Activate(); [System.Windows.Forms.Application]::DoEvents(); Start-Sleep 1; [System.Windows.Forms.Application]::DoEvents()
$bmp = New-Object System.Drawing.Bitmap 1000, 420
[System.Drawing.Graphics]::FromImage($bmp).CopyFromScreen(0, 0, 0, 0, $bmp.Size)
$ms = New-Object System.IO.MemoryStream; $bmp.Save($ms, [System.Drawing.Imaging.ImageFormat]::Png)
$b = [Convert]::ToBase64String($ms.ToArray())
for ($i = 0; $i -lt $b.Length; $i += 4000) { Write-Host "SHOT lists $($b.Substring($i, [Math]::Min(4000, $b.Length - $i)))" }
