//! The C side of a foreign call: the types of its parameters, and where a
//! calling convention puts them.

/// A C type, as the signature of `__extern` writes it.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum CType {
    Integer {
        bytes: u32,
        signed: bool,
    },
    Single,
    Double,
    /// `const char *`
    Text,
    /// `const char *` as a result that tells `NULL` from an empty text.
    TextOrNull,
    Unit,
    /// The record of this name, by value.
    Record(String),
    Function(Vec<CType>, Box<CType>),
}

impl CType {
    fn from_letter(letter: char) -> Option<Self> {
        let bytes = match letter.to_ascii_lowercase() {
            'b' => 1,
            'h' => 2,
            'i' => 4,
            'l' => 8,
            'f' => return Some(Self::Single),
            'd' => return Some(Self::Double),
            's' if letter == 'S' => return Some(Self::TextOrNull),
            's' => return Some(Self::Text),
            'v' => return Some(Self::Unit),
            _ => return None,
        };
        let signed = letter.is_ascii_lowercase();
        Some(Self::Integer { bytes, signed })
    }

    /// The type a record's field was declared with.
    pub(crate) fn of_field(annotation: &str) -> Option<Self> {
        Self::from_letter(match annotation.trim() {
            "Int8" => 'b',
            "UInt8" | "Byte" => 'B',
            "Int16" => 'h',
            "UInt16" => 'H',
            "Int32" | "Int" => 'i',
            "UInt32" => 'I',
            "Int64" | "Long" => 'l',
            "UInt64" => 'L',
            "Float32" | "Float" => 'f',
            "Float64" | "Double" => 'd',
            _ => return None,
        })
    }

    /// The size of a number, which is its alignment too.
    pub(crate) fn bytes(&self) -> u32 {
        match self {
            Self::Integer { bytes, .. } => *bytes,
            Self::Single => 4,
            _ => 8,
        }
    }
}

/// A signature: parameters, `>`, result. `...` is a `.` between the
/// parameters.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Signature {
    pub(crate) parameters: Vec<CType>,
    /// How many of the parameters come before the `...`, when there is one.
    pub(crate) named: Option<usize>,
    pub(crate) result: CType,
}

impl Signature {
    pub(crate) fn parse(text: &str) -> Option<Self> {
        let mut rest = text;
        let mut parameters = Vec::new();
        let mut named = None;
        loop {
            if let Some(after) = rest.strip_prefix('>') {
                rest = after;
                break;
            }
            if let Some(after) = rest.strip_prefix('.') {
                named = Some(parameters.len());
                rest = after;
                continue;
            }
            parameters.push(Self::one(&mut rest)?);
        }
        let result = Self::one(&mut rest)?;
        rest.is_empty().then_some(Self {
            parameters,
            named,
            result,
        })
    }

    fn one(rest: &mut &str) -> Option<CType> {
        if let Some(after) = rest.strip_prefix('{') {
            let (name, after) = after.split_once('}')?;
            *rest = after;
            return Some(CType::Record(name.to_owned()));
        }
        if let Some(after) = rest.strip_prefix('(') {
            let (inner, after) = after.split_once(')')?;
            *rest = after;
            let inner = Self::parse(inner)?;
            return Some(CType::Function(inner.parameters, Box::new(inner.result)));
        }
        let letter = rest.chars().next()?;
        *rest = &rest[letter.len_utf8()..];
        CType::from_letter(letter)
    }
}

/// The numbers a structure consists of, with those of the structures in it.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct CStruct {
    pub(crate) size: u32,
    pub(crate) align: u32,
    pub(crate) leaves: Vec<(u32, CType)>,
}

impl CStruct {
    /// Append a number and answer its offset.
    pub(crate) fn add(&mut self, ty: &CType) -> u32 {
        let at = self.start(ty.bytes());
        self.leaves.push((at, ty.clone()));
        self.size = at + ty.bytes();
        at
    }

    /// Append a structure and answer its offset.
    pub(crate) fn add_struct(&mut self, inner: &CStruct) -> u32 {
        let at = self.start(inner.align);
        for (offset, ty) in &inner.leaves {
            self.leaves.push((at + offset, ty.clone()));
        }
        self.size = at + inner.size;
        at
    }

    fn start(&mut self, align: u32) -> u32 {
        self.align = self.align.max(align);
        self.size.next_multiple_of(align)
    }

    pub(crate) fn finish(&mut self) {
        self.size = self.size.next_multiple_of(self.align.max(1));
    }

    /// For arm64: a structure of one to four numbers of one floating point
    /// type travels in as many registers.
    fn uniform_floats(&self) -> Option<u32> {
        let (_, first) = self.leaves.first()?;
        let uniform = matches!(first, CType::Single | CType::Double)
            && self.leaves.len() <= 4
            && self.leaves.iter().all(|(_, ty)| ty == first);
        uniform.then(|| first.bytes())
    }

    /// For System V: whether the eight bytes from `start` hold floating point
    /// numbers only.
    fn floats_only(&self, start: u32) -> bool {
        self.leaves
            .iter()
            .filter(|(at, _)| (start..start + 8).contains(at))
            .all(|(_, ty)| matches!(ty, CType::Single | CType::Double))
    }
}

/// What a call passes. Every argument is one word on the stack before the
/// call: the number itself (`Single`: the bits of a C `float`), or the address
/// of the structure, a copy that belongs to the call.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum ForeignArg {
    /// An integer of that many bytes, extended to a word, or a pointer.
    Word(u32),
    Single,
    Double,
    Struct(CStruct),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Convention {
    SystemV,
    Windows,
    /// arm64 as on Linux.
    Arm,
    /// arm64 as on macOS: smaller numbers share a stack slot, and what
    /// follows `...` is on the stack.
    Darwin,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Place {
    /// The general register of that number among those for arguments.
    General(u32),
    Float(u32),
    /// So many bytes above the stack pointer at the call.
    Stack(u32),
}

/// One word on its way to where the function expects it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Move {
    pub(crate) argument: usize,
    /// The offset within the structure the argument points to; `None` for the
    /// argument word itself.
    pub(crate) within: Option<u32>,
    pub(crate) place: Place,
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Plan {
    pub(crate) moves: Vec<Move>,
    /// Bytes below the arguments, a multiple of 16.
    pub(crate) stack: u32,
    /// How many floating point registers are used.
    pub(crate) floats: u32,
}

/// Where a structure comes back.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum StructResult {
    /// The function writes it where it was told to. On x86-64 the address is
    /// a first argument that no one declared, on arm64 it is in x8.
    Memory,
    /// Offsets and the registers of results they come from.
    Registers(Vec<(u32, Place)>),
}

impl Convention {
    fn is_arm(self) -> bool {
        matches!(self, Self::Arm | Self::Darwin)
    }

    /// Whether structures of this size are passed as a pointer.
    fn passes_address(self, layout: &CStruct) -> bool {
        match self {
            Self::SystemV => false,
            Self::Windows => !matches!(layout.size, 1 | 2 | 4 | 8),
            Self::Arm | Self::Darwin => layout.size > 16 && layout.uniform_floats().is_none(),
        }
    }

    pub(crate) fn struct_result(self, layout: &CStruct) -> StructResult {
        if let Some(bytes) = layout.uniform_floats().filter(|_| self.is_arm()) {
            let count = layout.size / bytes;
            return StructResult::Registers(
                (0..count)
                    .map(|at| (at * bytes, Place::Float(at)))
                    .collect(),
            );
        }
        if self.passes_address(layout) || layout.size > 16 {
            return StructResult::Memory;
        }
        let (mut general, mut float) = (0, 0);
        StructResult::Registers(
            (0..layout.size)
                .step_by(8)
                .map(|at| {
                    let number = if self == Self::SystemV && layout.floats_only(at) {
                        float += 1;
                        Place::Float(float - 1)
                    } else {
                        general += 1;
                        Place::General(general - 1)
                    };
                    (at, number)
                })
                .collect(),
        )
    }

    /// Where the arguments go. `named` is their number before a `...`.
    pub(crate) fn plan(self, arguments: &[ForeignArg], named: Option<usize>) -> Plan {
        let (general_registers, float_registers) = match self {
            Self::SystemV => (6, 8),
            Self::Windows => (4, 4),
            Self::Arm | Self::Darwin => (8, 8),
        };
        let mut moves = Vec::new();
        let (mut general, mut float) = (0_u32, 0_u32);
        // Windows leaves room below the stacked arguments for the four passed
        // in registers.
        let mut stack = if self == Self::Windows { 32_u32 } else { 0 };
        for (argument, kind) in arguments.iter().enumerate() {
            let mut put = |within, place| {
                moves.push(Move {
                    argument,
                    within,
                    place,
                });
            };
            let variadic = named.is_some_and(|named| argument >= named);
            let stacked_only = variadic && self == Self::Darwin;
            // The pieces that go into registers, all of them or none.
            let pieces: Vec<(Option<u32>, bool)> = match kind {
                ForeignArg::Word(_) => vec![(None, false)],
                ForeignArg::Single | ForeignArg::Double => vec![(None, true)],
                ForeignArg::Struct(layout) if self.passes_address(layout) => vec![(None, false)],
                ForeignArg::Struct(layout) => match layout.uniform_floats() {
                    Some(bytes) if self.is_arm() => (0..layout.size)
                        .step_by(bytes as usize)
                        .map(|at| (Some(at), true))
                        .collect(),
                    _ => (0..layout.size)
                        .step_by(8)
                        .map(|at| (Some(at), self == Self::SystemV && layout.floats_only(at)))
                        .collect(),
                },
            };
            let floats = pieces.iter().filter(|(_, float)| *float).count() as u32;
            let words = pieces.len() as u32 - floats;
            if self == Self::Windows {
                // Position decides the register, whatever the type.
                let (within, is_float) = pieces[0];
                let at = argument as u32;
                if at >= general_registers {
                    put(within, Place::Stack(stack));
                    stack += 8;
                    continue;
                }
                if is_float {
                    put(within, Place::Float(at));
                    float = at + 1;
                }
                if !is_float || variadic {
                    put(within, Place::General(at));
                }
                continue;
            }
            let in_memory = self == Self::SystemV
                && matches!(kind, ForeignArg::Struct(layout) if layout.size > 16);
            if !stacked_only
                && !in_memory
                && general + words <= general_registers
                && float + floats <= float_registers
            {
                for (within, is_float) in pieces {
                    if is_float {
                        put(within, Place::Float(float));
                        float += 1;
                    } else {
                        put(within, Place::General(general));
                        general += 1;
                    }
                }
                continue;
            }
            if self.is_arm() && !stacked_only {
                // Later arguments do not go into the registers this one did
                // not fit into.
                if floats > 0 {
                    float = float_registers;
                } else {
                    general = general_registers;
                }
            }
            let (size, align) = match kind {
                ForeignArg::Struct(layout) if pieces[0].0.is_some() => (layout.size, layout.align),
                ForeignArg::Word(bytes) => (*bytes, *bytes),
                ForeignArg::Single => (4, 4),
                _ => (8, 8),
            };
            let (size, align) = if self == Self::Darwin && !variadic {
                (size, align)
            } else {
                (size.next_multiple_of(8), 8)
            };
            stack = stack.next_multiple_of(align);
            if pieces[0].0.is_some() {
                for at in (0..size).step_by(8) {
                    put(Some(at), Place::Stack(stack + at));
                }
            } else {
                put(None, Place::Stack(stack));
            }
            stack += size;
        }
        // Words are stored whole, in order, so one after the last may be
        // written too.
        if self == Self::Darwin && stack > 0 {
            stack += 8;
        }
        Plan {
            moves,
            stack: stack.next_multiple_of(16),
            floats: float,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn layout(letters: &str) -> CStruct {
        let mut layout = CStruct::default();
        for letter in letters.chars() {
            layout.add(&CType::from_letter(letter).unwrap());
        }
        layout.finish();
        layout
    }

    fn places(
        convention: Convention,
        arguments: &[ForeignArg],
        named: Option<usize>,
    ) -> Vec<Place> {
        let plan = convention.plan(arguments, named);
        plan.moves.iter().map(|step| step.place).collect()
    }

    #[test]
    fn signatures_are_read_back() {
        let signature = Signature::parse("l(ls>i).d{Point}>v").unwrap();
        assert_eq!(signature.named, Some(2));
        assert_eq!(signature.parameters.len(), 4);
        assert_eq!(signature.parameters[3], CType::Record("Point".to_owned()));
        assert_eq!(signature.result, CType::Unit);
        assert_eq!(Signature::parse("x>v"), None);
    }

    #[test]
    fn structures_are_laid_out_like_in_c() {
        let mixed = layout("bdh");
        assert_eq!((mixed.size, mixed.align), (24, 8));
        let offsets: Vec<u32> = mixed.leaves.iter().map(|(at, _)| *at).collect();
        assert_eq!(offsets, [0, 8, 16]);
        let mut outer = CStruct::default();
        outer.add(&CType::Single);
        assert_eq!(outer.add_struct(&mixed), 8);
        outer.finish();
        assert_eq!(outer.size, 32);
    }

    #[test]
    fn each_convention_has_its_places_for_structures() {
        use Convention::*;
        use Place::*;
        let mixed = ForeignArg::Struct(layout("dl"));
        assert_eq!(
            places(SystemV, std::slice::from_ref(&mixed), None),
            [Float(0), General(0)]
        );
        assert_eq!(
            places(Windows, std::slice::from_ref(&mixed), None),
            [General(0)]
        );
        assert_eq!(places(Arm, &[mixed], None), [General(0), General(1)]);
        let floats = ForeignArg::Struct(layout("fff"));
        assert_eq!(
            places(SystemV, std::slice::from_ref(&floats), None),
            [Float(0), Float(1)]
        );
        assert_eq!(places(Arm, &[floats], None), [Float(0), Float(1), Float(2)]);
        let large = ForeignArg::Struct(layout("lll"));
        assert_eq!(
            places(SystemV, &[large.clone(), ForeignArg::Word(8)], None),
            [Stack(0), Stack(8), Stack(16), General(0)]
        );
        assert_eq!(places(Darwin, &[large], None), [General(0)]);
        assert_eq!(SystemV.struct_result(&layout("lll")), StructResult::Memory);
        assert_eq!(
            Windows.struct_result(&layout("ii")),
            StructResult::Registers(vec![(0, General(0))])
        );
        assert_eq!(Windows.struct_result(&layout("iii")), StructResult::Memory);
    }

    #[test]
    fn what_follows_an_ellipsis_has_places_of_its_own() {
        use Place::*;
        let arguments = [ForeignArg::Word(8), ForeignArg::Double, ForeignArg::Word(4)];
        assert_eq!(
            places(Convention::Darwin, &arguments, Some(1)),
            [General(0), Stack(0), Stack(8)]
        );
        assert_eq!(
            places(Convention::Windows, &arguments, Some(1)),
            [General(0), Float(1), General(1), General(2)]
        );
    }

    #[test]
    fn small_numbers_share_stack_slots_on_macos() {
        let arguments = vec![ForeignArg::Word(4); 11];
        let stacked = |convention| places(convention, &arguments, None)[8..].to_vec();
        use Place::Stack;
        assert_eq!(stacked(Convention::Darwin), [Stack(0), Stack(4), Stack(8)]);
        assert_eq!(stacked(Convention::Arm), [Stack(0), Stack(8), Stack(16)]);
    }
}
