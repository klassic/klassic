import AppKit
class V: NSView, NSDraggingSource {
  override func acceptsFirstMouse(for e: NSEvent?) -> Bool { true }
  func draggingSession(_ s: NSDraggingSession, sourceOperationMaskFor c: NSDraggingContext) -> NSDragOperation { .copy }
  func draggingSession(_ s: NSDraggingSession, endedAt p: NSPoint, operation o: NSDragOperation) { print("source: ended with", o.rawValue); fflush(stdout) }
  override func mouseDown(with e: NSEvent) {}
  override func mouseDragged(with e: NSEvent) {
    let items = ["/tmp/a b.txt", "/etc/hosts"].map { p -> NSDraggingItem in
      let i = NSDraggingItem(pasteboardWriter: URL(fileURLWithPath: p) as NSURL); i.setDraggingFrame(NSRect(x: 0, y: 0, width: 32, height: 32), contents: NSImage(named: NSImage.folderName)); return i }
    beginDraggingSession(with: items, event: e, source: self)
  }
}
let app = NSApplication.shared; app.setActivationPolicy(.regular)
let w = NSWindow(contentRect: NSRect(x: 20, y: 300, width: 120, height: 120), styleMask: [.titled], backing: .buffered, defer: false)
w.contentView = V(); w.makeKeyAndOrderFront(nil); app.activate(ignoringOtherApps: true); app.run()
