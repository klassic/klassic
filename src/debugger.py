"""Shows the values of Klassic programs in gdb and lldb.

`klassic debug` loads this file. In a debugger that runs already,
`source FILE` (gdb) or `command script import FILE` (lldb) does the same, where
`klassic debug --script` prints the name of the file.

The program's debug information describes each type; members whose names begin
with `$` are parts of values that the language has a notation for. A reference
in an object is a word of the collector: 0 is null, an odd number is twice the
address of a constant, and any other counts from the start of the heap in its
upper 48 bits. Most numbers stand in place of a reference to them: such a word
has bit 62 set, which no address has. All of this is worked out by reading memory, so nothing runs in
the program.
"""

import struct

# `klassic` fills these in: where, from the start of an object, there is a word
# that tells whether the collector has moved it, and what its lower half is then.
MOVED_WORD = 0
MOVED = 0

MOST_ELEMENTS = 200
MOST_TEXT = 1000
MOST_BYTES = 100000
DEEPEST = 12


class Unreadable(Exception):
    pass


class Shape:
    """A type: `kind` is one of `int`, `double`, `boolean`, `reference`. The
    last leads to `target`, a number's Shape or an Object. `form` is what
    `struct` calls a number in memory; those in arrays can be short."""

    def __init__(self, kind, name, form=None, target=None, native=None):
        self.kind = kind
        self.form = form
        self.name = name
        self.target = target
        self.native = native


class Object:
    """What a reference leads to. A member is (name, offset, shape), and the
    variants of an enum have an Object for a shape."""

    def __init__(self, name):
        self.name = name
        self.members = []

    def get(self, name):
        for member in self.members:
            if member[0] == name:
                return member
        return None

    def has(self, name):
        return self.get(name) is not None


class Memory:
    """Reads values. `read` is a function of an address and a size."""

    def __init__(self, read, heap_base):
        self.read = read
        self.heap_base = heap_base

    def word(self, address):
        return struct.unpack("<Q", self.read(address, 8))[0]

    def number(self, address):
        return struct.unpack("<q", self.read(address, 8))[0]

    def moved(self, address):
        """Where the object at `address` is now."""
        base = self.heap_base
        if base and 0 <= address - base < 1 << 47:
            try:
                word = self.word(address + MOVED_WORD)
            except Unreadable:
                return address
            if word & 0xFFFF == MOVED:
                return base + (word >> 16)
        return address

    def member(self, address):
        """The address that the reference stored at `address` stands for."""
        word = self.word(address)
        if word == 0:
            return 0
        if word & 1:
            return word >> 1
        return self.moved(self.heap_base + (word >> 16))


def in_place(address):
    """Whether this is a number rather than the address of one."""
    return address >> 62 == 1


def number_bytes(memory, shape, address):
    """The eight bytes of the number that a reference leads to, or is
    (`emit_box_scalar` in the generator makes such words)."""
    if not in_place(address):
        return memory.read(address, struct.calcsize(shape.form))
    if shape.kind == "double":
        sign = (address >> 61 & 1) << 63
        return struct.pack("<Q", sign | (address & (1 << 61) - 1) + (0b011 << 60))
    value = address & (1 << 62) - 1
    return struct.pack("<q", value - (value >> 61 << 62))


class Part:
    """A value inside of another one. A number is at `address`; a reference
    leads there."""

    def __init__(self, name, shape, address):
        self.name = name
        self.shape = shape
        self.address = address


def part_at(memory, name, shape, address):
    if isinstance(shape, Shape) and shape.kind == "reference":
        return Part(name, shape, memory.member(address))
    return Part(name, shape, address)


def list_parts(memory, shape, address):
    _, head, element = shape.target.get("$head")
    _, tail, _ = shape.target.get("$tail")
    at = 0
    while address:
        yield part_at(memory, "[%d]" % at, element, address + head)
        address = memory.member(address + tail)
        at += 1


def table_counts(memory, shape, address):
    _, offset, counts = shape.target.get("$counts")
    if counts.kind != "reference":
        return memory.word(address + offset)
    word = memory.member(address + offset)
    return struct.unpack("<Q", number_bytes(memory, counts.target, word))[0]


def table_items(memory, shape, address):
    """The addresses of a map's or a set's items, in their order."""
    if address == 0:
        return
    depth = table_counts(memory, shape, address) >> 56
    _, offset, _ = shape.target.get("$items")

    def walk(node, level):
        if node == 0:
            return
        if level == 0:
            yield node
            return
        for branch in range(8):
            for item in walk(memory.member(node + 8 * branch), level - 1):
                yield item

    for item in walk(memory.member(address + offset), depth):
        yield item


def table_parts(memory, shape, address):
    item_type = shape.target.get("$items")[2].target
    key = item_type.get("$key")
    value = item_type.get("$value")
    for at, item in enumerate(table_items(memory, shape, address)):
        found = part_at(memory, "[%d]" % at, value[2], item + value[1])
        if key is None:
            yield None, found
        else:
            yield part_at(memory, "key", key[2], item + key[1]), found


def table_size(memory, shape, address):
    if address == 0:
        return 0
    return table_counts(memory, shape, address) & ((1 << 28) - 1)


def array_parts(memory, shape, address):
    storage_type = shape.target.get("$storage")
    size = array_size(memory, shape, address)
    storage = memory.member(address + storage_type[1])
    if storage == 0:
        return
    _, first, element = storage_type[2].target.get("$first")
    capacity = memory.number(storage)
    width = struct.calcsize(element.form) if element.form else 8
    for at in range(min(size, capacity)):
        yield part_at(memory, "[%d]" % at, element, storage + first + width * at)


def array_size(memory, shape, address):
    # The high 32 bits hold the revision used by array views.
    return memory.number(address + shape.target.get("$size")[1]) & 0xffffffff


def variant(memory, shape, address):
    """The name and the Object of the variant that an enum's value has."""
    variants = [m for m in shape.target.members if m[0] != "$tag"]
    tag = memory.word(address)
    if tag >= len(variants):
        raise Unreadable()
    return variants[tag]


def text_of(memory, address):
    size = memory.word(address)
    shown = min(size, MOST_TEXT)
    text = memory.read(address + 8, shown) if shown else b""
    if shown < size:
        # Not in the midst of a character.
        while text and text[-1] & 0xC0 == 0x80:
            text = text[:-1]
        if text and text[-1] & 0x80:
            text = text[:-1]
    return text.decode("utf-8", "replace"), shown < size


ESCAPES = {'"': '\\"', "\\": "\\\\", "\n": "\\n", "\t": "\\t", "\r": "\\r"}


def quoted(text):
    out = []
    for char in text:
        if char in ESCAPES:
            out.append(ESCAPES[char])
        elif ord(char) < 32 or ord(char) == 127:
            out.append("\\u%04x" % ord(char))
        else:
            out.append(char)
    return '"' + "".join(out) + '"'


def number_text(memory, shape, address):
    if shape.kind == "boolean" and not in_place(address):
        return "true" if memory.read(address, 1) != b"\0" else "false"
    found = number_bytes(memory, shape, address)
    if shape.kind == "boolean":
        return "true" if found[0] else "false"
    if shape.kind == "double":
        value = struct.unpack(shape.form, found)[0]
        if value != value:
            return "NaN"
        if value in (float("inf"), float("-inf")):
            return "Infinity" if value > 0 else "-Infinity"
        return repr(value)
    return str(struct.unpack(shape.form, found)[0])


class Writer:
    """Writes values as the program could have them."""

    def __init__(self, memory):
        self.memory = memory
        self.left = MOST_ELEMENTS

    def value(self, part, depth=0):
        shape, address = part.shape, part.address
        try:
            if isinstance(shape, Object):
                return "..."
            if shape.kind != "reference":
                return number_text(self.memory, shape, address)
            if isinstance(shape.target, Shape):
                if address == 0:
                    return "null"
                return number_text(self.memory, shape.target, address)
            return self.object(shape, address, depth)
        except Unreadable:
            return "<no value>"

    def parts(self, parts, depth, write=None, between=", "):
        out = []
        for part in parts:
            if self.left <= 0:
                out.append("...")
                break
            self.left -= 1
            out.append(write(part) if write else self.value(part, depth + 1))
        return between.join(out)

    def object(self, shape, address, depth):
        memory, target = self.memory, shape.target
        if depth > DEEPEST:
            return "..."
        if target.has("$head"):
            return "[%s]" % self.parts(list_parts(memory, shape, address), depth)
        if target.has("$counts"):
            is_map = shape.target.get("$items")[2].target.has("$key")

            def write(item):
                key, value = item
                if key is None:
                    return self.value(value, depth + 1)
                return "%s: %s" % (self.value(key, depth + 1), self.value(value, depth + 1))

            items = self.parts(table_parts(memory, shape, address), depth, write)
            return ("%%[%s]" if is_map else "%%(%s)") % items
        if address == 0:
            return "()" if target.name == "Unit" else "null"
        if target.has("$length"):
            text, cut = text_of(memory, address)
            return quoted(text) + ("..." if cut else "")
        if target.has("$value"):
            _, offset, inner = target.get("$value")
            return self.value(part_at(memory, "", inner, address + offset), depth)
        if target.has("$size"):
            return "Array#fromList([%s])" % self.parts(array_parts(memory, shape, address), depth)
        if target.has("$tag"):
            name, _, _ = variant(memory, shape, address)
            fields = self.parts(object_parts(memory, shape, address), depth)
            return "%s(%s)" % (name, fields) if fields or not name else name
        if target.has("$function"):
            return "<function>"
        if not target.members:
            return "()" if target.name == "Unit" else "<value>"
        fields = object_parts(memory, shape, address)
        if target.name.startswith("record {"):
            named = lambda part: "%s: %s" % (part.name, self.value(part, depth + 1))
            return "record { %s }" % self.parts(fields, depth, named, "; ")
        named = lambda part: "%s = %s" % (part.name, self.value(part, depth + 1))
        shown = self.parts(fields, depth, named, "; ")
        return "%s { %s }" % (target.name, shown) if shown else target.name + " {}"


def object_parts(memory, shape, address):
    """The parts of any value, as a tree of values shows them."""
    target = shape.target
    if isinstance(target, Shape):
        return
    if target.has("$head"):
        for part in list_parts(memory, shape, address):
            yield part
    elif target.has("$counts"):
        for key, value in table_parts(memory, shape, address):
            if key is not None:
                value.name = "[%s]" % Writer(memory).value(key)
            yield value
    elif address == 0 or target.has("$length") or target.has("$function"):
        return
    elif target.has("$value"):
        _, offset, inner = target.get("$value")
        if inner.kind == "reference":
            for part in object_parts(memory, inner, memory.member(address + offset)):
                yield part
    elif target.has("$size"):
        for part in array_parts(memory, shape, address):
            yield part
    else:
        offset = 0
        if target.has("$tag"):
            _, offset, target = variant(memory, shape, address)
        for name, at, inner in target.members:
            yield part_at(memory, name, inner, address + offset + at)


def summary(memory, shape, address):
    """Beside a tree of values: what the value is."""
    target = shape.target
    if isinstance(target, Object):
        if target.has("$head"):
            size = sum(1 for _ in zip(range(MOST_BYTES), list_parts(memory, shape, address)))
            return "%s, size %d" % (target.name, size)
        if target.has("$counts"):
            return "%s, size %d" % (target.name, table_size(memory, shape, address))
        if target.has("$size") and address:
            return "%s, size %d" % (target.name, array_size(memory, shape, address))
    return Writer(memory).value(Part("", shape, address))


class Shapes:
    """The Shapes of a debugger's types. `look` is a function that answers what
    a type is: one of
      (kind, name) for a number,
      ("pointer", type),
      ("name", name, type),
      ("struct", name, [(name, offset, type)]) and None for anything else.
    An object's struct has the name of its type, `#` and a number, so that each
    has another name."""

    def __init__(self, look):
        self.look = look
        self.known = {}

    def key(self, native):
        names = []
        while True:
            seen = self.look(native)
            if seen is None:
                return None
            named = seen[:2] if seen[0] in ("name", "struct") else seen
            names.append(seen[0] if seen[0] == "pointer" else named)
            if seen[0] not in ("name", "pointer"):
                return tuple(names)
            native = seen[-1]

    def of(self, native):
        """The Shape of a type of the program's, or None."""
        key = self.key(native)
        if key is None:
            return None
        if key in self.known:
            return self.known[key]
        seen = self.look(native)
        shape = None
        if seen is None:
            pass
        elif seen[0] in ("int", "double", "boolean"):
            shape = Shape(*seen)
        elif seen[0] == "name":
            inner = self.look(seen[2])
            if inner is not None and inner[0] == "pointer":
                target = self.look(inner[1])
                if target is None:
                    pass
                elif target[0] in ("int", "double", "boolean"):
                    shape = Shape("reference", seen[1], target=Shape(*target))
                elif target[0] == "struct" and target[1].startswith(seen[1] + "#"):
                    shape = Shape("reference", seen[1], target=Object(seen[1]))
                    self.known[key] = shape
                    self.fill(shape.target, target[2])
        elif seen[0] == "pointer":
            target = self.look(seen[1])
            if target is not None and target[0] in ("int", "double", "boolean"):
                shape = Shape("reference", target[1], target=Shape(*target))
        if shape is not None:
            shape.native = native
        self.known[key] = shape
        return shape

    def fill(self, target, members):
        for name, offset, native in members:
            seen = self.look(native)
            if seen is not None and seen[0] == "struct":
                inner = Object(seen[1])
                self.fill(inner, seen[2])
            else:
                inner = self.of(native)
            target.members.append((name, offset, inner))


BASES = {
    "Int": "int",
    "Int8": "int",
    "Int16": "int",
    "Long": "int",
    "Byte": "unsigned",
    "UInt16": "unsigned",
    "UInt32": "unsigned",
    "Double": "double",
    "Float": "double",
    "Boolean": "boolean",
}


def number_type(kind, name, size):
    """What `look` answers for a number of `size` bytes."""
    if kind == "boolean":
        return (kind, name, "<B")
    if kind == "double":
        return (kind, name, "<f" if size == 4 else "<d")
    form = "<" + {1: "b", 2: "h", 4: "i", 8: "q"}[size]
    return ("int", name, form.upper() if kind == "unsigned" else form)


def load_in_gdb(gdb):
    def look(native):
        if native.code == gdb.TYPE_CODE_TYPEDEF:
            return ("name", native.name, native.target())
        if native.code == gdb.TYPE_CODE_PTR:
            return ("pointer", native.target())
        if native.code == gdb.TYPE_CODE_STRUCT:
            members = [(f.name or "", f.bitpos // 8, f.type) for f in native.fields()]
            return ("struct", native.name or "", members)
        kind = BASES.get(native.name)
        return number_type(kind, native.name, native.sizeof) if kind else None

    shapes = Shapes(look)

    def read(address, size):
        try:
            return bytes(gdb.selected_inferior().read_memory(address, size))
        except (gdb.error, OverflowError, ValueError):
            raise Unreadable()

    def memory():
        try:
            runtime = gdb.lookup_static_symbol("__klassic_runtime")
            base = int(runtime.value().dereference()["heap_base"]) if runtime else 0
        except gdb.error:
            base = 0
        return Memory(read, base)

    def is_ours():
        return gdb.lookup_static_symbol("__klassic_runtime") is not None

    class Trees(gdb.Parameter):
        """Whether values are shown as trees, which is what an editor wants,
        rather than in one line."""

        set_doc = "Set whether Klassic's values are shown as trees."
        show_doc = "Show whether Klassic's values are shown as trees."

        def __init__(self):
            super(Trees, self).__init__("klassic-trees", gdb.COMMAND_DATA, gdb.PARAM_BOOLEAN)
            self.value = False

        def get_set_string(self):
            return ""

    trees = Trees()

    def printable(text):
        """gdb does not print what the terminal's encoding lacks."""
        try:
            charset = gdb.host_charset()
        except AttributeError:
            charset = gdb.parameter("host-charset")
        try:
            return text.encode(charset, "backslashreplace").decode(charset)
        except LookupError:
            return text

    class Printer(object):
        def __init__(self, shape, address):
            self.memory = memory()
            self.shape = shape
            self.address = self.memory.moved(address)

        def to_string(self):
            if trees.value:
                try:
                    return printable(summary(self.memory, self.shape, self.address))
                except Unreadable:
                    return "<no value>"
            return printable(Writer(self.memory).value(Part("", self.shape, self.address)))

    class TreePrinter(Printer):
        def children(self):
            try:
                parts = object_parts(self.memory, self.shape, self.address)
                for _, part in zip(range(MOST_ELEMENTS), parts):
                    if part.shape is None:
                        continue
                    pointer = gdb.Value(part.address)
                    if part.shape.kind == "reference":
                        yield printable(part.name), pointer.cast(part.shape.native)
                    else:
                        number = part.shape.native.pointer()
                        yield printable(part.name), pointer.cast(number).dereference()
            except Unreadable:
                return

    def has_parts(shape):
        target = shape.target
        return isinstance(target, Object) and not target.has("$length") and target.members

    def printer(value):
        native = value.type
        if native.code != gdb.TYPE_CODE_TYPEDEF and native.code != gdb.TYPE_CODE_PTR:
            return None
        if not is_ours():
            return None
        shape = shapes.of(native.unqualified())
        if shape is None or shape.kind != "reference":
            return None
        tree = trees.value and has_parts(shape)
        return (TreePrinter if tree else Printer)(shape, int(value))

    printer.__name__ = "klassic"
    known = [p for p in gdb.pretty_printers if getattr(p, "__name__", "") != "klassic"]
    gdb.pretty_printers[:] = [printer] + known

    def stopped(event):
        """A run-time error is shown where it happened."""

        def show():
            try:
                frame = gdb.newest_frame()
                if frame.name() == "klassic.error" and frame.older() is not None:
                    gdb.execute("up")
            except gdb.error:
                pass

        gdb.post_event(show)

    gdb.events.stop.connect(stopped)


def load_in_lldb(lldb, debugger):
    kinds = {
        lldb.eBasicTypeLongLong: "int",
        lldb.eBasicTypeLong: "int",
        lldb.eBasicTypeInt: "int",
        lldb.eBasicTypeShort: "int",
        lldb.eBasicTypeSignedChar: "int",
        lldb.eBasicTypeChar: "int",
        lldb.eBasicTypeUnsignedInt: "unsigned",
        lldb.eBasicTypeUnsignedShort: "unsigned",
        lldb.eBasicTypeUnsignedChar: "unsigned",
        lldb.eBasicTypeFloat: "double",
        lldb.eBasicTypeDouble: "double",
        lldb.eBasicTypeBool: "boolean",
    }

    def look(native):
        kind = native.GetTypeClass()
        if kind == lldb.eTypeClassTypedef:
            return ("name", native.GetName(), native.GetTypedefedType())
        if kind == lldb.eTypeClassPointer:
            return ("pointer", native.GetPointeeType())
        if kind == lldb.eTypeClassStruct:
            fields = [native.GetFieldAtIndex(at) for at in range(native.GetNumberOfFields())]
            members = [(f.GetName() or "", f.GetOffsetInBytes(), f.GetType()) for f in fields]
            return ("struct", native.GetName() or "", members)
        if kind == lldb.eTypeClassBuiltin:
            number = kinds.get(native.GetBasicType())
            return number_type(number, native.GetName(), native.GetByteSize()) if number else None
        return None

    shapes = {}

    def shape_of(value):
        target = value.GetTarget()
        if not target.FindFirstGlobalVariable("__klassic_runtime").IsValid():
            return None
        # The types belong to the program that is loaded.
        program = str(target.GetExecutable())
        if program not in shapes:
            shapes[program] = Shapes(look)
        native = value.GetType()
        if native.GetTypeClass() == lldb.eTypeClassTypedef or native.IsPointerType():
            shape = shapes[program].of(native)
            if shape is not None and shape.kind == "reference":
                return shape
        return None

    def memory_of(value):
        process = value.GetProcess()

        def read(address, size):
            error = lldb.SBError()
            found = process.ReadMemory(address, size, error)
            if not error.Success() or found is None or len(found) != size:
                raise Unreadable()
            return found

        runtime = value.GetTarget().FindFirstGlobalVariable("__klassic_runtime")
        runtime = runtime.GetNonSyntheticValue().Dereference().GetNonSyntheticValue()
        base = runtime.GetChildMemberWithName("heap_base").GetNonSyntheticValue()
        return Memory(read, base.GetValueAsUnsigned(0))

    def klassic_summary(value, _):
        value = value.GetNonSyntheticValue()
        shape = shape_of(value)
        if shape is None:
            return ""
        memory = memory_of(value)
        address = memory.moved(value.GetValueAsUnsigned(0))
        text = Writer(memory).value(Part("", shape, address))
        # lldb-dap puts the summary behind the value that lldb shows itself.
        return "" if text == value.GetValue() else text

    class KlassicParts:
        """The parts of a value, for the tree that an editor shows."""

        def __init__(self, value, _):
            self.value = value
            self.parts = []

        def update(self):
            self.parts = []
            shape = shape_of(self.value)
            if shape is None:
                return False
            memory = memory_of(self.value)
            address = memory.moved(self.value.GetValueAsUnsigned(0))
            try:
                for _, part in zip(range(MOST_ELEMENTS), object_parts(memory, shape, address)):
                    if part.shape is not None:
                        self.parts.append(part)
            except Unreadable:
                pass
            return False

        def num_children(self):
            return len(self.parts)

        def has_children(self):
            return bool(self.parts)

        def get_child_index(self, name):
            names = [part.name for part in self.parts]
            return names.index(name) if name in names else -1

        def get_child_at_index(self, at):
            if not 0 <= at < len(self.parts):
                return None
            part = self.parts[at]
            native = part.shape.native
            if part.shape.kind != "reference":
                return self.value.CreateValueFromAddress(part.name, part.address, native)
            target = self.value.GetTarget()
            order, size = target.GetByteOrder(), target.GetAddressByteSize()
            data = lldb.SBData.CreateDataFromUInt64Array(order, size, [part.address])
            return self.value.CreateValueFromData(part.name, data, native)

    class KlassicErrors:
        """A run-time error is shown where it happened."""

        def __init__(self, target, _arguments, _):
            pass

        def handle_stop(self, context, _):
            thread = context.GetThread()
            frame = thread.GetFrameAtIndex(0)
            if frame.GetFunctionName() == "klassic.error" and thread.GetNumFrames() > 1:
                thread.SetSelectedFrame(1)
            return True

    globals().update(
        klassic_summary=klassic_summary,
        KlassicParts=KlassicParts,
        KlassicErrors=KlassicErrors,
    )
    for command in [
        "type summary add -v -w klassic -x ^.*$ -F %s.klassic_summary" % __name__,
        "type synthetic add -w klassic -x ^.*$ -l %s.KlassicParts" % __name__,
        "type category enable klassic",
        "target stop-hook add -P %s.KlassicErrors" % __name__,
    ]:
        debugger.HandleCommand(command)


def __lldb_init_module(debugger, _):
    import lldb

    load_in_lldb(lldb, debugger)


try:
    import gdb
except ImportError:
    gdb = None

if gdb is not None:
    load_in_gdb(gdb)
