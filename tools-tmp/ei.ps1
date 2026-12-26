Add-Type @"
using System;
using System.Text;
using System.Runtime.InteropServices;
public static class E {
  [DllImport("kernel32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr LoadLibrary(string n);
  [DllImport("user32.dll", CharSet=CharSet.Unicode, SetLastError=true)] public static extern IntPtr CreateWindowEx(int x, string c, string t, int s, int a, int b, int w, int h, IntPtr p, IntPtr m, IntPtr i, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr a, string b);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr a, IntPtr b);
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr SendMessage(IntPtr h, int m, int[] a, StringBuilder b);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr a, int[] b);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr a, byte[] b);
  [DllImport("shlwapi.dll", CharSet=CharSet.Unicode)] public static extern int SHCreateStreamOnFileEx(string f, int m, int a, bool c, IntPtr t, out IntPtr s);
  [DllImport("shlwapi.dll")] public static extern IntPtr SHCreateMemStream(byte[] b, int n);
  public static string Codes(IntPtr h) {
    int[] g = new int[8]; g[0] = 400; g[1] = 4; g[2] = 1200;
    var sb = new StringBuilder(200); long n = SendMessage(h, 1118, g, sb).ToInt64();
    var o = new StringBuilder(n + ":"); foreach (char c in sb.ToString()) o.Append(" " + ((int)c).ToString("X4")); return o.ToString();
  }
  public static string Try(string path, bool mem, int style, bool parent, int type) {
    int[] pw = new int[1];
    IntPtr top = parent ? CreateWindowEx(0, "STATIC", "top", 0x00CF0000, 0, 0, 500, 400, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero) : IntPtr.Zero;
    IntPtr h = CreateWindowEx(0, "RICHEDIT50W", "", style | (parent ? 0x50000000 : 0), 0, 0, 400, 300, top, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero);
    SendMessage(h, 194, IntPtr.Zero, "a\uFFFCb\uF8FCc");
    string r = "win " + h + " [" + Codes(h) + "] ";
    SendMessage(h, 1079, IntPtr.Zero, new int[] { 3, 4 });
    IntPtr s; int hr = 0;
    if (mem) { byte[] b = System.IO.File.ReadAllBytes(path); s = SHCreateMemStream(b, b.Length); } else hr = SHCreateStreamOnFileEx(path, 0x20, 0, false, IntPtr.Zero, out s);
    byte[] q = new byte[32]; BitConverter.GetBytes(1000).CopyTo(q, 0); BitConverter.GetBytes(1000).CopyTo(q, 4); BitConverter.GetBytes(type).CopyTo(q, 12); BitConverter.GetBytes(s.ToInt64()).CopyTo(q, 24);
    long k = SendMessage(h, 1338, IntPtr.Zero, q).ToInt64();
    return r + "stream " + hr.ToString("X") + " insert " + k.ToString("X") + " [" + Codes(h) + "]";
  }
}
"@
[E]::LoadLibrary("Msftedit.dll")
$full = (Resolve-Path tests/gui/checks.png).Path
foreach ($t in 24, 0, 8) {
  "type $t rel  " + [E]::Try("tests\gui\checks.png", $false, 4, $true, $t)
  "type $t full " + [E]::Try($full, $false, 4, $true, $t)
  "type $t mem  " + [E]::Try($full, $true, 4, $true, $t)
}
"mine full " + [E]::Try($full, $false, 0x2111C4 -bor 0x1000, $true, 24)
"slash     " + [E]::Try("tests/gui/checks.png", $false, 4, $true, 24)
