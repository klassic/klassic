# Temporary: what screen readers are told about each window of a program.
Add-Type @"
using System; using System.Text; using System.Collections.Generic; using System.Runtime.InteropServices;
[ComImport, Guid("30cbe57d-d9d0-452a-ab13-7ac5ac4825ee"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IUia { void a(); void b(); void c(); IElem ElementFromHandle(IntPtr h); }
[ComImport, Guid("d22108aa-8ac5-49a5-837b-37bbb3d7591e"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
public interface IElem { void a(); void b(); void c(); void d(); void e(); void f(); void g(); [return: MarshalAs(UnmanagedType.Struct)] object Get(int id); }
public static class Look {
  delegate bool Each(IntPtr h, IntPtr l);
  [DllImport("user32.dll")] static extern bool EnumChildWindows(IntPtr p, Each e, IntPtr l);
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern IntPtr FindWindow(string c, string t);
  [DllImport("user32.dll", CharSet=CharSet.Unicode)] static extern int GetClassName(IntPtr h, StringBuilder b, int n);
  [DllImport("oleacc.dll")] static extern int AccessibleObjectFromWindow(IntPtr h, uint id, ref Guid g, [MarshalAs(UnmanagedType.IDispatch)] out object o);
  static object Ask(object o, string what) { try { return o.GetType().InvokeMember(what, System.Reflection.BindingFlags.GetProperty, null, o, new object[] { 0 }); } catch (Exception e) { return "?" + e.GetType().Name; } }
  public static void Tell(IntPtr top) {
    var uia = (IUia)Activator.CreateInstance(Type.GetTypeFromCLSID(new Guid("ff48dba4-60ef-4201-aa87-54103eef594e")));
    var all = new List<IntPtr> { top };
    EnumChildWindows(top, (h, l) => { all.Add(h); return true; }, IntPtr.Zero);
    foreach (var h in all) {
      var b = new StringBuilder(80); GetClassName(h, b, 80);
      string line = b.ToString();
      try { var e = uia.ElementFromHandle(h); line += " | UIA " + e.Get(30004) + " (" + e.Get(30003) + ") name='" + e.Get(30005) + "' value='" + e.Get(30045) + "'"; } catch (Exception x) { line += " | UIA " + x.Message; }
      var g = new Guid("618736e0-3c3d-11cf-810c-00aa00389b71"); object o;
      if (AccessibleObjectFromWindow(h, 0xFFFFFFFC, ref g, out o) == 0) line += " | MSAA role " + Ask(o, "accRole") + " name='" + Ask(o, "accName") + "' value='" + Ask(o, "accValue") + "'";
      Console.WriteLine(line);
    }
  }
}
"@
$p = Start-Process $args[0] -PassThru
Start-Sleep 4
$h = [Look]::FindWindow("KlassicWindow", "Names")
"window $h"
[Look]::Tell($h)
Stop-Process -Id $p.Id
