use super::{build, json_gc_summary, run_built, temp_path, write_source};
use std::fmt::Write;
use std::fs;
use std::path::PathBuf;
use std::time::Duration;

#[test]
fn native_second_worker_copies_young_referents_of_shared_captures() {
    // The direct backends expose shared aggregate bindings through
    // enums on x86-64 and nominal records on Mach-O.
    let (definition, constructor) = if cfg!(target_os = "macos") {
        (
            "record Entry { value: Int }\ndef get(item: Entry): Int = item.value\ndef made(value: Int): Entry = Entry { value }",
            "made",
        )
    } else {
        (
            "enum Entry { case Item(value: Int) }\ndef get(item: Entry): Int = item match { case Item(value) => value }",
            "Item",
        )
    };
    let mut source = format!(
        r#"{definition}
def double(input: String, rounds: Int): String =
  if (rounds <= 0) input else double(input + input, rounds - 1)
def churn(input: String, count: Int): Int = {{
  mutable n = 0
  mutable total = 0
  while (n < count) {{
    val part = input + input
    total += length(part)
    n += 1
  }}
  total
}}
"#
    );
    for index in 0..64 {
        writeln!(source, "mutable v{index} = {constructor}({index})").unwrap();
    }
    // Warm the heap first, then use a fresh mutator for each round.
    // Its updates remain reachable through the older shared boxes.
    source.push_str(
        r#"mutable published = 0
val seed = double("s", 13)
assert(churn(seed, 8000) == 131072000)
mutable total = 0
mutable current = 1
while (current <= 12) {
  val phase = current
  thread(() => {
"#,
    );
    for index in 0..64 {
        writeln!(source, "    v{index} = {constructor}(phase + {index})").unwrap();
    }
    source.push_str(
        r#"    published = phase
  })
  while (published != current) { sleep(1) }
  total += churn(seed, 3500)
  current += 1
}
println(total)
mutable values = 0
"#,
    );
    for index in 0..64 {
        writeln!(source, "values += get(v{index})").unwrap();
    }
    source.push_str("println(values)\n");

    let input = write_source("young_helper", &source);
    let output = temp_path("young_helper", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(&["--gc-log-format=json", "--gc-verify"], &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );

    // Each attempt must preserve the program. The two workers race to
    // claim the slots, so allow another attempt if the primary got all.
    let mut evidence = None;
    for _ in 0..3 {
        let run = run_built(&output, &[], Some(Duration::from_secs(45)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"688128000\n2784\n", "{stderr}");
        let gc = json_gc_summary(&stderr);
        assert!(gc["remset_flipped"] > 0, "{gc:?}");
        assert_eq!(gc["full_collections"], 0, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        let used_helper = gc["young_helper_survivors"] > 0;
        evidence = Some((used_helper, run.stderr));
        if used_helper {
            break;
        }
    }
    let _ = fs::remove_file(output);
    let (used_helper, summary) = evidence.expect("run the Young workload");
    if let Some(dir) = std::env::var_os("KLASSIC_GC_ACCEPTANCE_LOG_DIR").map(PathBuf::from) {
        fs::create_dir_all(&dir).expect("create GC acceptance artifact directory");
        fs::write(dir.join("young-helper.jsonl"), &summary)
            .expect("write Young relocation summary");
    }
    assert!(used_helper, "{}", String::from_utf8_lossy(&summary));
}
