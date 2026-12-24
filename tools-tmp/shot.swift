// Temporary: pictures of std.gui programs on a real macOS, as base64 in the log.
import AppKit
struct Run: Decodable { let program, theme, tag: String; let steps: [String] }
func sh(_ path: String, _ args: [String]) { let p = Process(); p.executableURL = URL(fileURLWithPath: path); p.arguments = args; try! p.run(); p.waitUntilExit() }
func bounds(_ pid: Int32) -> CGRect {
  let all = CGWindowListCopyWindowInfo([.optionOnScreenOnly], kCGNullWindowID) as! [[String: Any]]
  var best = CGRect.zero
  for w in all where (w[kCGWindowOwnerPID as String] as? Int32) == pid {
    let r = CGRect(dictionaryRepresentation: w[kCGWindowBounds as String] as! CFDictionary)!
    if (w[kCGWindowLayer as String] as? Int) == 0 && r.width * r.height > best.width * best.height { best = r }
  }
  return best
}
func mouse(_ t: CGEventType, _ p: CGPoint, _ b: CGMouseButton = .left, _ n: Int64 = 1) {
  let e = CGEvent(mouseEventSource: nil, mouseType: t, mouseCursorPosition: p, mouseButton: b)!
  e.setIntegerValueField(.mouseEventClickState, value: n); e.post(tap: .cghidEventTap); usleep(40000)
}
func key(_ code: CGKeyCode, _ flags: CGEventFlags = []) {
  for d in [true, false] { let e = CGEvent(keyboardEventSource: nil, virtualKey: code, keyDown: d)!; e.flags = flags; e.post(tap: .cghidEventTap); usleep(30000) }
}
func type(_ s: String) {
  for u in s.utf16 { for d in [true, false] { let e = CGEvent(keyboardEventSource: nil, virtualKey: 0, keyDown: d)!; var c = u; e.keyboardSetUnicodeString(stringLength: 1, unicodeString: &c); e.post(tap: .cghidEventTap); usleep(15000) } }
}
setbuf(stdout, nil)
print("trusted", AXIsProcessTrusted(), "screen", CGDisplayBounds(CGMainDisplayID()), CGPreflightScreenCaptureAccess())
let runs = try! JSONDecoder().decode([Run].self, from: Data(contentsOf: URL(fileURLWithPath: CommandLine.arguments[1])))
for run in runs {
  let p = Process(); p.executableURL = URL(fileURLWithPath: "./\(run.program)")
  var env = ProcessInfo.processInfo.environment; env["THEME"] = run.theme; p.environment = env
  try! p.run(); sleep(3)
  var n = 0
  for step in run.steps {
    let a = step.split(separator: " ", maxSplits: 2).map(String.init)
    let r = bounds(p.processIdentifier)
    func at() -> CGPoint { CGPoint(x: r.minX + Double(a[1])!, y: r.minY + Double(a[2])!) }
    switch a[0] {
      case "click": mouse(.mouseMoved, at()); mouse(.leftMouseDown, at()); mouse(.leftMouseUp, at())
      case "double": for i in 1...2 { mouse(.leftMouseDown, at(), .left, Int64(i)); mouse(.leftMouseUp, at(), .left, Int64(i)) }
      case "right": mouse(.rightMouseDown, at(), .right); mouse(.rightMouseUp, at(), .right)
      case "move": mouse(.mouseMoved, at())
      case "bar": let q = CGPoint(x: Double(a[1])!, y: 12); mouse(.mouseMoved, q); mouse(.leftMouseDown, q); mouse(.leftMouseUp, q)
      case "type": type(a[1])
      case "key": key(CGKeyCode(UInt16(a[1])!), a.count > 2 && a[2] == "cmd" ? .maskCommand : [])
      case "dragfiles":
        let q = Process(); q.executableURL = URL(fileURLWithPath: "./source"); try! q.run(); sleep(2)
        let f = bounds(q.processIdentifier); let from = CGPoint(x: f.midX, y: f.midY + 10); let to = CGPoint(x: r.midX, y: r.midY)
        print("drag", from, to)
        mouse(.mouseMoved, from); mouse(.leftMouseDown, from); usleep(200000)
        for i in 1...25 { let t = Double(i) / 25; mouse(.leftMouseDragged, CGPoint(x: from.x + (to.x - from.x) * t, y: from.y + (to.y - from.y) * t)); usleep(30000) }
        usleep(500000); mouse(.leftMouseUp, to); sleep(1); q.terminate()
      default: break
    }
    usleep(700000)
    let s = bounds(p.processIdentifier)
    let whole = a.last == "all" || a[0] == "bar"
    let area = whole ? CGRect(x: 0, y: 0, width: 1920, height: 760) : s.insetBy(dx: -24, dy: -24)
    let file = "/tmp/\(run.tag)\(n).png"
    sh("/usr/sbin/screencapture", ["-x", "-R", "\(max(area.minX, 0)),\(max(area.minY, 0)),\(area.width),\(area.height)", file])
    if let d = try? Data(contentsOf: URL(fileURLWithPath: file)) {
      let b = Array(d.base64EncodedString()); var i = 0
      while i < b.count { print("SHOT \(run.tag)\(n) \(String(b[i..<min(i + 4000, b.count)]))"); i += 4000 }
    } else { print("no picture", run.tag, n) }
    print("step", run.tag, n, step, "window", s, "alive", p.isRunning)
    n += 1
  }
  p.terminate(); usleep(300000)
}
