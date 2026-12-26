import AppKit
let a = CommandLine.arguments; let q = CGPoint(x: Double(a[2])!, y: Double(a[3])!)
func m(_ t: CGEventType) { CGEvent(mouseEventSource: nil, mouseType: t, mouseCursorPosition: q, mouseButton: .left)!.post(tap: .cghidEventTap); usleep(60000) }
m(.mouseMoved); if a[1] == "click" { m(.leftMouseDown); m(.leftMouseUp) }
