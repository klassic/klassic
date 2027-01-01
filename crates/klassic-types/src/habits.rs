//! What to write instead of a name that other languages have.

use klassic_span::Diagnostic;
use klassic_syntax::Expr;

use crate::{ARRAY, Type, numeric};

/// Whether `name` reads or writes a file elsewhere.
pub(super) fn is_about_files(name: &str) -> bool {
    matches!(
        name,
        "readFile"
            | "readText"
            | "readFileSync"
            | "read_file"
            | "slurp"
            | "writeFile"
            | "writeText"
            | "writeFileSync"
            | "write_file"
            | "appendFile"
            | "appendText"
    )
}

/// For an undefined variable.
pub(super) fn variable(name: &str) -> Option<&'static str> {
    if name.starts_with('\'') {
        return Some("text stands in double quotes: `\"a\"`");
    }
    if is_about_files(name) {
        return Some(
            "`FileInput#all(path)` reads a file, `FileOutput#write(path, text)` writes one and \
             `FileOutput#append(path, text)` adds to it",
        );
    }
    Some(match name {
        "len" | "length" | "count" => "collections have `xs.size()`, a string has `s.length()`",
        "error" | "panic" | "raise" | "throw" | "failwith" | "die" => {
            "`fail(message)` of `std.result` stops with an error, `Err(message)` answers one"
        }
        "assertTrue" | "assertThat" | "expect" => {
            "`assert(condition)` stops the test, `std.test` has `assertEquals(a, b)`"
        }
        "assertThrows" | "assertRaises" => "`assertFails(() => ...)` of `std.test` wants an error",
        "printf" | "sprintf" | "puts" | "echo" | "console" | "System" => {
            "`println(\"x is #{x}\")` prints a line, `std.format` lays numbers out"
        }
        "input" | "readLine" | "readln" | "gets" | "readline" => {
            "`stdin()` is all of the input, `stdinLines()` a list of its lines"
        }
        "args" | "argv" | "sys" | "os" => "the arguments of the program are `CommandLine#args()`",
        "spawn" | "launch" | "thread" | "Thread" | "async" => {
            "`task(() => ...)` of `std.concurrent` starts work on another thread, \
             `t.await()` waits for its value"
        }
        "parseJson" | "parseJSON" | "JSON" | "json" | "fromJson" => {
            "`parse(text)` of `std.json` answers `Ok(value)` or `Err(message)`"
        }
        "toJson" | "toJSON" => "`stringify(value)` of `std.json` writes a `Json`",
        "getenv" => "it is `getEnv(name)`",
        "date" | "Date" | "DateTime" | "datetime" | "LocalDate" => {
            "`std.time` has times and dates in UTC, `std.zone` those of a time zone"
        }
        "PI" | "Pi" => "it is `pi()` of `std.math`",
        "nil" | "undefined" | "NULL" | "nullptr" => "the missing value is `null`",
        "self" => "in an `extension (this: T)` it is `this`",
        "str" => "`toString(x)` makes a string of any value",
        "True" => "it is `true`",
        "False" => "it is `false`",
        "Math" => "the functions have no prefix: `sqrt(x)`, `max(a, b)` of `std.math`",
        _ => return None,
    })
}

/// For `xs.foldLeft(0)(f)`, where `callee` is `xs.foldLeft(0)`: some languages
/// want the arguments in groups.
pub(super) fn curried_call(mut error: Diagnostic, callee: &Expr, rest: &[Expr]) -> Diagnostic {
    if let Expr::Call {
        type_args: _,
        callee: function,
        arguments: first,
        span,
    } = callee
        && error.span == Some(*span)
        && let wrong = format!(
            " expects {} arguments but got {}",
            first.len() + rest.len(),
            first.len()
        )
        && let Some(at) = error.message.find(&wrong)
    {
        let name = match function.as_ref() {
            // A function with the name of a builtin has an ending behind `$`.
            Expr::Identifier { name, .. } => name.split('$').next().unwrap_or(name),
            Expr::FieldAccess { field, .. } => field,
            _ => "f",
        };
        // What the method looks like says less than this.
        error.message.truncate(at + wrong.len());
        error.message += &format!("; they go into one pair of parentheses: `{name}(a, b)`");
    }
    error
}

/// For a method or field that `target` does not have.
pub(super) fn member(target: &Type, field: &str) -> Option<&'static str> {
    let is_array = matches!(target, Type::Enum(name, _) if name == ARRAY);
    let is_list = matches!(target, Type::List(_));
    let is_collection = is_array || is_list || matches!(target, Type::Map(..) | Type::Set(_));
    Some(match field {
        "length" | "len" | "count" if is_collection => "it is `size()`",
        "size" | "len" if *target == Type::String => "it is `length()`",
        "map" | "flatMap" | "filter" | "foreach" | "forEach" | "foldLeft" | "fold" | "reduce"
        | "any" | "all" | "zip" | "zipWithIndex" | "count" | "toList" | "toCharArray"
        | "characters"
            if *target == Type::String =>
        {
            "`foreach(c in text) { ... }` walks its characters, `text.chars()` of `std.string` is \
             a list of them"
        }
        "format" | "formatted" if *target == Type::String || target.is_numeric() => {
            "`std.format` lays numbers out: `x.toFixed(2)`; `\"7\".padStart(3, \"0\")` fills up"
        }
        "isDigit" | "isNumeric" | "isdigit" if *target == Type::String => {
            "`isDigits(text)` of `std.unicode` tells"
        }
        "isLetter" | "isAlpha" | "isAlphabetic" | "isalpha" if *target == Type::String => {
            "`isLetters(text)` of `std.unicode` tells"
        }
        "isSpace" | "isWhitespace" | "isspace" if *target == Type::String => {
            "`isSpaces(text)` of `std.unicode` tells"
        }
        "push" | "append" | "add" | "push_back" | "prepend" if is_list => {
            "a list never changes: `xs + [x]` is a new one; an `Array` has `push`"
        }
        "append" | "add" | "push_back" if is_array => "it is `push(x)`",
        "forEach" | "each" if is_collection => "write `foreach(x in xs) { ... }`",
        _ if matches!(target, Type::Enum(name, _) if name.starts_with("__Tuple")) => {
            "a tuple has `t._1`, `t._2` and so on, and is taken apart by `val (a, b) = t`"
        }
        _ => return None,
    })
}

/// For a type class that has no instance for `arguments`.
pub(super) fn instance(class: &str, arguments: &[Type]) -> Option<&'static str> {
    match arguments {
        [Type::Enum(name, _)]
            if klassic_syntax::written_name(class).ends_with("JsonForm")
                && klassic_syntax::written_name(name) == "Result" =>
        {
            Some(
                "; `decode` answers the value itself, `attempt(() => decode(text))` of \
             `std.result` a `Result`",
            )
        }
        _ => None,
    }
}

/// The method that does for `target` what `field` does elsewhere.
pub(super) fn method(target: &Type, field: &str) -> Option<&'static str> {
    Some(match target {
        Type::List(_) => match field {
            "forall" | "every" | "allMatch" => "all",
            "exists" | "some" | "anyMatch" => "any",
            "includes" => "contains",
            "joinToString" => "mkString",
            "chunked" | "grouped" => "chunk",
            "windowed" | "windows" => "sliding",
            "first" => "head",
            "enumerate" | "withIndex" => "zipWithIndex",
            "foldl" | "inject" => "foldLeft",
            "foldr" => "foldRight",
            "indexWhere" | "indexOfFirst" | "position" => "findIndex",
            "sortedBy" => "sortBy",
            "sortedWith" => "sortWith",
            "flat" | "concat" => "flatten",
            _ => return None,
        },
        Type::String => match field {
            "substr" | "slice" => "substring",
            "charAt" => "at",
            "toIntOption" | "toIntOpt" | "tryParseInt" | "parseIntOption" => "toIntOrNull",
            "toLongOption" => "toLongOrNull",
            "toDoubleOption" | "toFloatOrNull" => "toDoubleOrNull",
            "capitalize" => "capitalized",
            "indent" => "indented",
            "stripPrefix" | "removePrefix" => "withoutPrefix",
            "stripSuffix" | "removeSuffix" => "withoutSuffix",
            "strip" => "trim",
            "ljust" | "padRight" => "padEnd",
            "rjust" | "padLeft" => "padStart",
            "includes" => "contains",
            "find" => "indexOf",
            "isInt" | "isNumeric" | "isDigits" => "isInteger",
            "bytes" | "getBytes" | "encode" => "toBytes",
            _ => return None,
        },
        Type::Map(..) => match field {
            "has" | "contains" | "hasKey" => "containsKey",
            "set" | "insert" | "updated" | "add" => "put",
            "delete" | "removed" => "remove",
            "getOrDefault" => "getOrElse",
            "items" | "toList" => "pairs",
            _ => return None,
        },
        Type::Set(_) => match field {
            "has" | "includes" => "contains",
            "insert" | "put" => "add",
            "delete" => "remove",
            _ => return None,
        },
        Type::Enum(name, _) if name == "Option" => match field {
            "unwrapOr" | "orElseGet" => "getOrElse",
            _ => return None,
        },
        _ => return None,
    })
}

/// The name of a type that is written `name` elsewhere.
pub(super) fn type_name(name: &str) -> Option<&'static str> {
    Some(match name {
        "str" | "string" | "char" | "Char" | "Character" | "Text" | "text" => "String",
        "bool" | "boolean" => "Boolean",
        "int" | "integer" | "Integer" | "i32" => "Int",
        "long" | "i64" | "Int64_t" => "Long",
        "double" | "f64" | "number" | "Number" => "Double",
        "float" | "f32" => "Float",
        "u8" | "byte" => "Byte",
        "void" | "Void" | "unit" => "Unit",
        "list" | "Vec" | "Seq" | "ArrayList" => "List",
        "map" | "dict" | "Dict" | "HashMap" => "Map",
        "set" | "HashSet" => "Set",
        _ => return None,
    })
}

/// How to get from a value of type `found` to one of type `expected`.
pub(super) fn conversion(expected: &Type, found: &Type) -> Option<String> {
    match (numeric::type_name(expected), numeric::type_name(found)) {
        (Some(wanted), Some(_)) => Some(format!("`{}(x)` converts", wanted.to_lowercase())),
        (None, None)
            if matches!(expected, Type::Enum(name, _) if name == ARRAY)
                && matches!(found, Type::List(_)) =>
        {
            Some("a list never changes; `Array#fromList(xs)` makes an array, which can".to_string())
        }
        (None, None)
            if matches!(expected, Type::StructuralRecord(_) | Type::Record(..))
                && matches!(found, Type::Enum(name, _) if name.starts_with("__Tuple")) =>
        {
            Some("a record is no tuple, read its fields by name".to_string())
        }
        _ => None,
    }
}
