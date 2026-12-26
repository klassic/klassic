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
  [StructLayout(LayoutKind.Sequential, CharSet=CharSet.Unicode)] public struct P { public int w, h, a, t; [MarshalAs(UnmanagedType.LPWStr)] public string alt; public IntPtr s; }
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr SendMessage(IntPtr h, int m, IntPtr a, ref P b);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, int m, byte[] a, byte[] b);
  [DllImport("ole32.dll")] public static extern int OleInitialize(IntPtr z);
  public static IntPtr Make() {
    IntPtr top = CreateWindowEx(0, "STATIC", "top", 0x00CF0000, 0, 0, 500, 400, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero);
    IntPtr h = CreateWindowEx(0, "RICHEDIT50W", "", 0x50000004, 0, 0, 400, 300, top, IntPtr.Zero, IntPtr.Zero, IntPtr.Zero);
    SendMessage(h, 194, IntPtr.Zero, "ab\uF8FCc"); return h;
  }
  public static string Try(string path, string alt, int ascent, int type, int sel) {
    IntPtr h = Make();
    SendMessage(h, 1079, IntPtr.Zero, new int[] { 2, 2 + sel });
    byte[] b = System.IO.File.ReadAllBytes(path);
    P p = new P(); p.w = 1000; p.h = 1000; p.a = ascent; p.t = type; p.alt = alt; p.s = SHCreateMemStream(b, b.Length);
    long k = SendMessage(h, 1338, IntPtr.Zero, ref p).ToInt64();
    return "insert " + (k & 0xffffffff).ToString("X") + " [" + Codes(h) + "]";
  }
  public static string Rtf(string path, string kind) {
    IntPtr h = Make(); SendMessage(h, 1079, IntPtr.Zero, new int[] { 2, 3 });
    string hex = BitConverter.ToString(System.IO.File.ReadAllBytes(path)).Replace("-", "");
    byte[] rtf = Encoding.ASCII.GetBytes("{\\rtf1{\\pict\\" + kind + "\\picw1000\\pich1000\\picwgoal600\\pichgoal600 " + hex + "}}\0");
    byte[] st = new byte[8]; BitConverter.GetBytes(2).CopyTo(st, 0); BitConverter.GetBytes(0).CopyTo(st, 4);
    long k = SendMessage(h, 1121, st, rtf).ToInt64();
    return "rtf " + k + " [" + Codes(h) + "]";
  }
}
"@
[E]::LoadLibrary("Msftedit.dll")
(Get-Item C:\Windows\System32\msftedit.dll).VersionInfo.FileVersion
"apartment " + [System.Threading.Thread]::CurrentThread.GetApartmentState()
"ole " + [E]::OleInitialize([IntPtr]::Zero)
$full = (Resolve-Path tests/gui/checks.png).Path
$pic = (Resolve-Path tools-tmp/pic.png).Path
foreach ($f in $full, $pic) { foreach ($alt in $null, "x") { foreach ($a in 0, 1000) { foreach ($t in 24, 0, 8) { foreach ($s in 0, 1) {
  "alt '$alt' ascent $a type $t sel $s " + [E]::Try($f, $alt, $a, $t, $s)
} } } } }
"png " + [E]::Rtf($full, "pngblip")
"png " + [E]::Rtf($pic, "pngblip")
