//! The sized numeric types: `Int8`..`Int64`, `UInt8`..`UInt64`, `Float32`,
//! `Float64`, and their aliases. Programs are compiled and run natively, and
//! results are compared with the same arithmetic done here in Rust.

use std::fs;
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{SystemTime, UNIX_EPOCH};

fn run(source: &str) -> Output {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system time should be after epoch")
        .as_nanos();
    let path = std::env::temp_dir().join(format!(
        "klassic_numeric_{}_{stamp}_{}.kl",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    fs::write(&path, source).expect("temp source should write");
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&path);
    output
}

fn stdout_of(source: &str) -> String {
    let output = run(source);
    assert!(
        output.status.success(),
        "{source}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).expect("output should be UTF-8")
}

fn assert_fails(source: &str, message: &str) {
    let output = run(source);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.code() == Some(1) && stderr.contains(message),
        "{source}\nexpected the error {message:?}, got status {:?}\nstdout:\n{}\nstderr:\n{stderr}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
    );
}

struct IntType {
    name: &'static str,
    convert: &'static str,
    suffix: &'static str,
    min: i128,
    max: i128,
}

const fn int_type(
    name: &'static str,
    convert: &'static str,
    suffix: &'static str,
    min: i128,
    max: i128,
) -> IntType {
    IntType {
        name,
        convert,
        suffix,
        min,
        max,
    }
}

const INT_TYPES: &[IntType] = &[
    int_type("Int8", "int8", "", i8::MIN as i128, i8::MAX as i128),
    int_type("Int16", "int16", "", i16::MIN as i128, i16::MAX as i128),
    int_type("Int32", "int32", "", i32::MIN as i128, i32::MAX as i128),
    int_type("Int64", "int64", "L", i64::MIN as i128, i64::MAX as i128),
    int_type("UInt8", "uint8", "B", 0, u8::MAX as i128),
    int_type("UInt16", "uint16", "", 0, u16::MAX as i128),
    int_type("UInt32", "uint32", "U", 0, u32::MAX as i128),
    int_type("UInt64", "uint64", "UL", 0, u64::MAX as i128),
];

impl IntType {
    fn holds(&self, value: i128) -> bool {
        (self.min..=self.max).contains(&value)
    }

    fn literal(&self, value: i128) -> String {
        format!("{value}{}", self.suffix)
    }

    fn samples(&self) -> Vec<i128> {
        let mut samples = vec![
            self.min,
            self.min + 1,
            self.min / 2,
            -1,
            0,
            1,
            7,
            100,
            self.max / 3,
            self.max - 1,
            self.max,
        ];
        samples.retain(|value| self.holds(*value));
        samples.dedup();
        samples
    }

    /// Functions, so that no operation has operands known while compiling.
    fn definitions(&self) -> String {
        let ty = self.name;
        let mut out = String::new();
        for (name, op) in [("add", "+"), ("sub", "-"), ("mul", "*"), ("div", "/")] {
            out += &format!("def {name}{ty}(a: {ty}, b: {ty}): {ty} = a {op} b\n");
        }
        out += &format!("def less{ty}(a: {ty}, b: {ty}): Boolean = a < b\n");
        for target in INT_TYPES {
            out += &format!(
                "def {ty}To{}(a: {ty}): {} = {}(a)\n",
                target.name, target.name, target.convert
            );
        }
        out
    }
}

/// Every operation on the edges of every integer type, checked against
/// 128-bit arithmetic. An operation whose result the type cannot hold is
/// returned instead of being run.
fn integer_matrix() -> (String, String, Vec<(usize, String)>) {
    let mut source = String::new();
    let mut expected = String::new();
    let mut overflowing = Vec::new();
    for ty in INT_TYPES {
        source += &ty.definitions();
    }
    for (index, ty) in INT_TYPES.iter().enumerate() {
        let mut check = |call: String, value: i128, target: &IntType| {
            if target.holds(value) {
                source += &format!("println({call})\n");
                expected += &format!("{value}\n");
            } else {
                overflowing.push((index, call));
            }
        };
        for a in ty.samples() {
            for target in INT_TYPES {
                let call = format!("{}To{}({})", ty.name, target.name, ty.literal(a));
                check(call, a, target);
            }
            for b in ty.samples() {
                let operands = format!("({}, {})", ty.literal(a), ty.literal(b));
                check(format!("add{}{operands}", ty.name), a + b, ty);
                check(format!("sub{}{operands}", ty.name), a - b, ty);
                // The square of the largest UInt64 does not fit i128 either.
                let product = a.saturating_mul(b);
                check(format!("mul{}{operands}", ty.name), product, ty);
                if b != 0 {
                    check(format!("div{}{operands}", ty.name), a / b, ty);
                }
            }
        }
        for a in ty.samples() {
            for b in ty.samples() {
                source += &format!(
                    "println(less{}({}, {}))\n",
                    ty.name,
                    ty.literal(a),
                    ty.literal(b)
                );
                expected += &format!("{}\n", a < b);
            }
        }
    }
    (source, expected, overflowing)
}

#[test]
fn integer_arithmetic_and_conversions_are_exact_at_the_edges() {
    let (source, expected, _) = integer_matrix();
    let actual = stdout_of(&source);
    for (line, (actual, expected)) in actual.lines().zip(expected.lines()).enumerate() {
        let call = source
            .lines()
            .filter(|text| text.starts_with("println"))
            .nth(line);
        assert_eq!(actual, expected, "{call:?}");
    }
    assert_eq!(actual.lines().count(), expected.lines().count());
}

#[test]
fn a_result_outside_the_type_is_an_error() {
    let (_, _, overflowing) = integer_matrix();
    assert!(overflowing.len() > 500);
    // A few per type and operation; each needs a program of its own.
    let mut seen = std::collections::HashSet::new();
    let calls: Vec<_> = overflowing
        .iter()
        .filter(|(_, call)| seen.insert(call.split('(').next().expect("a call").to_string()))
        .collect();
    std::thread::scope(|scope| {
        for chunk in calls.chunks(calls.len().div_ceil(4)) {
            scope.spawn(move || {
                for (index, call) in chunk {
                    let source = format!("{}println({call})\n", INT_TYPES[*index].definitions());
                    assert_fails(&source, "integer overflow");
                }
            });
        }
    });
}

#[test]
fn operations_known_while_compiling_are_checked_too() {
    for source in [
        "println(2147483647 + 1)",
        "println(-2147483647 - 2)",
        "println(65536 * 65536)",
        "println(9223372036854775807L + 1L)",
        "println(18446744073709551615UL + 1UL)",
        "println(0UL - 1UL)",
        "println(200B + 100B)",
        "val x: Int8 = -128\nprintln(-x)",
        "val x: Int16 = 32767\nprintln(x + 1)",
        "println(byte(300L))",
        "println(uint64(-1L))",
        "println(int(3000000000.0))",
        "println(Math#powInt(2, 31))",
        "println(abs(-2147483647 - 1))",
    ] {
        assert_fails(source, "integer overflow");
    }
    for source in ["println(1L / 0L)", "println(1UL / 0UL)", "println(1B / 0B)"] {
        assert_fails(source, "division by zero");
    }
}

#[test]
fn byte_literals_and_the_old_suffix() {
    let output = run("val b = 100B\n\
         val bytes: Array<UInt8> = Array#fromList([0B, b, 0b1111_1111B])\n\
         println(bytes[1] + 27B)\n\
         println(0x1B)\n\
         println(0xAB)\n");
    assert!(output.status.success(), "{output:?}");
    assert!(output.stderr.is_empty(), "{output:?}");
    assert_eq!(output.stdout, b"127\n27\n171\n");
    assert_fails("val b = 100B\nval n: Int = b", "expected Int, found Byte");
    assert_fails(
        "println(256B)",
        "integer literal 256 is out of range for Byte",
    );

    let old = run("// 42BY in a comment\n\
         println(100BY)\n\
         println(\"42BY #{0b11BY}\")\n");
    assert!(old.status.success(), "{old:?}");
    assert_eq!(old.stdout, b"100\n42BY 3\n");
    let stderr = String::from_utf8(old.stderr).unwrap();
    assert_eq!(stderr.matches("warning:").count(), 2, "{stderr}");
    for location in [":2:12:", ":3:21:"] {
        assert!(
            stderr.contains(&format!("{location} warning: `BY` is deprecated: use `B`")),
            "{stderr}"
        );
    }
}

#[test]
fn literals_take_the_type_they_are_used_at() {
    assert_eq!(
        stdout_of(
            "val a: UInt8 = 200\n\
             println(a + 55)\n\
             val b: Long = -9223372036854775808\n\
             println(b + 1)\n\
             val xs: List<Long> = [1, 2, 3000000000]\n\
             println(xs)\n\
             val f: Float = 0.1\n\
             println(f + 1)\n\
             def twice(x: UInt16): UInt16 = x * 2\n\
             println(twice(32767))\n\
             val o: Option<Long> = Some(5)\n\
             println(o match { case Some(v) => v + 3000000000; case None => 0 })\n\
             println((5L) match { case 5 => \"five\"; case _ => \"other\" })\n\
             println([1, 2L])\n\
             println(if (a == 200) 1 else b)\n\
             assertResult(200)(a)\n\
             println(0xFFFFFFFFU)\n\
             println(0xFFFF_FFFF_FFFF_FFFFUL)\n"
        ),
        "255\n-9223372036854775807\n[1, 2, 3000000000]\n1.1\n65534\n3000000005\nfive\n[1, 2]\n1\n\
         4294967295\n18446744073709551615\n"
    );
}

#[test]
fn values_display_as_their_own_type_everywhere() {
    assert_eq!(
        stdout_of(
            "record P { x: Long; y: Float; u: UInt64 }\n\
             enum E { case A(x: Long); case C(u: UInt64) }\n\
             val u = 18446744073709551615UL\n\
             println(P { x = 5L; y = 0.1F; u = u })\n\
             println(C(u))\n\
             println([u, 1UL])\n\
             println(%(0.1F, 0.2F))\n\
             println(%[\"a\": u])\n\
             println(\"u=\" + u + \", f=#{0.1F}\")\n\
             println(toString(u) + u.toString())\n\
             println([[0.1F], [0.2F, 1.0F]])\n"
        ),
        "P { x = 5; y = 0.1; u = 18446744073709551615 }\nC(18446744073709551615)\n[18446744073709551615, 1]\n\
         %(0.1, 0.2)\n%[a: 18446744073709551615]\nu=18446744073709551615, f=0.1\n\
         1844674407370955161518446744073709551615\n[[0.1], [0.2, 1.0]]\n"
    );
}

#[test]
fn generic_functions_methods_and_type_classes_follow_the_type() {
    assert_eq!(
        stdout_of(
            "import std.math\n\
             def add(x, y) = x + y\n\
             println(add(2147483647L, 1L))\n\
             println(add(0.1F, 0.2F))\n\
             println(add(200B, 55B))\n\
             println(add(1, 2))\n\
             typeclass Name<'a> where { name: ('a) => String }\n\
             instance Name<Int> where { def name(x: Int): String = \"Int #{x}\" }\n\
             instance Name<Long> where { def name(x: Long): String = \"Long #{x}\" }\n\
             instance Name<Float> where { def name(x: Float): String = \"Float #{x}\" }\n\
             println(name(1))\n\
             println(name(1L))\n\
             println(name(1.5F))\n\
             extension (this: UInt32) { def next(): UInt32 = this + 1U }\n\
             println(4294967294U.next())\n\
             println((-5000000000L).absValue())\n\
             println((-5).absValue())\n\
             println(foldLeft([1L, 3000000000L])(0L)((a, b) => a + b))\n"
        ),
        "2147483648\n0.3\n255\n3\nInt 1\nLong 1\nFloat 1.5\n4294967295\n5000000000\n5\n3000000001\n"
    );
    assert_fails(
        "def add(x, y) = x + y\nprintln(add(200B, 56B))",
        "integer overflow",
    );
}

#[test]
fn floating_point_values_convert_to_integers_in_range_only() {
    let definitions = "def i(a: Double): Int = int(a)\n\
         def l(a: Double): Long = long(a)\n\
         def u(a: Double): UInt64 = uint64(a)\n\
         def r(a: Double): Int = round(a)\n\
         def c(a: Double): Int = ceil(a)\n\
         def d(a: UInt64): Double = double(a)\n";
    assert_eq!(
        stdout_of(&format!(
            "{definitions}\
             println(i(2147483647.9))\nprintln(i(-2147483648.9))\n\
             println(l(-9223372036854775808.0))\nprintln(l(9223372036854774784.0))\n\
             println(u(18446744073709549568.0))\nprintln(u(0.9))\n\
             println(r(2.5))\nprintln(r(-2.5))\nprintln(r(0.49999999999999994))\n\
             println(c(2.1))\nprintln(c(-2.9))\n\
             println(d(18446744073709551615UL))\nprintln(d(9223372036854775809UL))\n"
        )),
        "2147483647\n-2147483648\n-9223372036854775808\n9223372036854774784\n\
         18446744073709549568\n0\n3\n-3\n0\n3\n-2\n1.8446744073709552e19\n9.223372036854776e18\n"
    );
    for call in [
        "i(2147483648.0)",
        "i(-2147483649.0)",
        "i(0.0 / 0.0)",
        "l(9223372036854775808.0)",
        "u(18446744073709551616.0)",
        "u(-1.0)",
        "r(2147483647.5)",
        "c(2147483647.5)",
    ] {
        assert_fails(
            &format!("{definitions}println({call})\n"),
            "integer overflow",
        );
    }
}

/// `Float` values only known at run time, against Rust's `f32`: arithmetic
/// rounded to 32 bits, and the shortest digits that read back the same.
#[test]
fn floats_compute_and_print_like_f32() {
    /// Rust's shortest digits, with an exponent where Klassic has one. Of two
    /// texts that are equally near Rust takes the greater one, and the even one,
    /// as Klassic does, when it is told how many digits to write.
    fn display(value: f32) -> String {
        let shortest = format!("{value:e}");
        let digits = shortest.split('e').next().unwrap_or(&shortest);
        let decimals = digits.split_once('.').map_or(0, |(_, after)| after.len());
        let scientific = format!("{value:.decimals$e}");
        let (digits, exponent) = scientific.split_once('e').unwrap_or((&scientific, "0"));
        let point = if digits.contains('.') { "" } else { ".0" };
        if value != 0.0 && !(-4..16).contains(&exponent.parse::<i32>().unwrap()) {
            format!("{digits}{point}e{exponent}")
        } else if value.fract() == 0.0 {
            format!("{value:.1}")
        } else {
            let decimals = value
                .to_string()
                .split_once('.')
                .map_or(0, |(_, after)| after.len());
            format!("{value:.decimals$}")
        }
    }
    let mut source = String::from(
        "def add(a: Float, b: Float): Float = a + b\n\
         def sub(a: Float, b: Float): Float = a - b\n\
         def mul(a: Float, b: Float): Float = a * b\n\
         def div(a: Float, b: Float): Float = a / b\n\
         def scale(a: Float, b: Double): Float = float(double(a) * b)\n",
    );
    let mut expected = String::new();
    let mut state = 12345u32;
    let mut next = || {
        state = state.wrapping_mul(1_103_515_245).wrapping_add(12_345);
        (state >> 8) % 2_000_000
    };
    for n in 0..400 {
        let a = next() as f32 / 1000.0;
        let b = next() as f32 / 64.0 + 0.5;
        let scales = [1.0e-44, 1.0e-39, 1.0e-20, 1.0e30, 0.1];
        let scale = scales[n % scales.len()];
        let (x, y) = (display(a), display(b));
        for (name, value) in [
            ("add", a + b),
            ("sub", a - b),
            ("mul", a * b),
            ("div", a / b),
        ] {
            source += &format!("println({name}({x}F, {y}F))\n");
            expected += &format!("{}\n", display(value));
        }
        source += &format!("println(scale({x}F, {scale:?}))\n");
        expected += &format!("{}\n", display((f64::from(a) * scale) as f32));
    }
    let actual = stdout_of(&source);
    let calls = source.lines().filter(|line| line.starts_with("println"));
    for ((actual, expected), call) in actual.lines().zip(expected.lines()).zip(calls) {
        assert_eq!(actual, expected, "{call}");
    }
    assert_eq!(actual.lines().count(), expected.lines().count());
}

#[test]
fn text_parses_in_the_range_of_its_type() {
    assert_eq!(
        stdout_of(
            "import std.string\n\
             def i(s: String): Int = String#parseInt(s)\n\
             def l(s: String): Long = String#parseLong(s)\n\
             def isI(s: String): Boolean = String#isInt(s)\n\
             def isL(s: String): Boolean = String#isLong(s)\n\
             println(i(\"-2147483648\"))\n\
             println(i(\"+0002147483647\"))\n\
             println(l(\"-9223372036854775808\"))\n\
             println(l(\"9223372036854775807\"))\n\
             println(isI(\"2147483648\"))\n\
             println(isI(\"-2147483648\"))\n\
             println(isL(\"9223372036854775808\"))\n\
             println(isL(\"-9223372036854775808\"))\n\
             println(\"9000000000\".toLong() + 1)\n\
             println(\"x\".toLongOr(7L))\n"
        ),
        "-2147483648\n2147483647\n-9223372036854775808\n9223372036854775807\n\
         false\ntrue\nfalse\ntrue\n9000000001\n7\n"
    );
    for (function, ty, text) in [
        ("String#parseInt", "Int", "2147483648"),
        ("String#parseInt", "Int", "-2147483649"),
        ("String#parseLong", "Long", "9223372036854775808"),
        ("String#parseLong", "Long", "99999999999999999999"),
    ] {
        assert_fails(
            &format!("def p(s: String): {ty} = {function}(s)\nprintln(p(\"{text}\"))\n"),
            &format!("{function} failed to parse"),
        );
    }
}

#[test]
fn types_do_not_mix_silently() {
    for (source, message) in [
        ("val a = 5\nval b: Byte = a", "expected Byte, found Int"),
        (
            "val a = 5\nval b = 6L\nprintln(a + b)",
            "expected Int, found Long",
        ),
        (
            "val a = 1.5F\nval b = 2.5\nprintln(a + b)",
            "expected Float, found Double",
        ),
        (
            "val a: UInt32 = 5\nprintln(-a)",
            "UInt32 has no negative values",
        ),
        (
            "val a: Byte = 256",
            "integer literal 256 is out of range for Byte",
        ),
        (
            "val a: Byte = -1",
            "integer literal -1 is out of range for Byte",
        ),
        (
            "println(2147483648)",
            "integer literal 2147483648 is out of range for Int; write `2147483648L` for a Long",
        ),
        (
            "val f: Float = 16777217",
            "Float cannot represent 16777217 exactly",
        ),
        (
            "val a: Short = 1",
            "the `Short` type was removed; use `Int16`",
        ),
        ("println(1S)", "the `S` literal suffix was removed"),
    ] {
        assert_fails(source, message);
    }
}
