use super::{build, json_gc_summary, run_built, temp_path, write_source};
use std::fmt::Write;
use std::fs;
use std::path::PathBuf;
use std::time::Duration;

fn capture_program() -> (String, &'static str) {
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
    let source = format!(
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
    (source, constructor)
}

#[test]
fn native_second_worker_copies_young_referents_of_shared_captures() {
    // Competing workers can claim an entire short batch before the
    // helper runs. Give it more independent young referents on a retry.
    // Every attempt must preserve the values of all the shared boxes.
    let mut evidence = None;
    for captures in [64, 192, 384] {
        let (mut source, constructor) = capture_program();
        for index in 0..captures {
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
        for index in 0..captures {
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
        for index in 0..captures {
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

        let run = run_built(&output, &[], Some(Duration::from_secs(45)));
        let _ = fs::remove_file(&output);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(
            run.stdout,
            format!(
                "688128000\n{}\n",
                captures * 12 + captures * (captures - 1) / 2
            )
            .as_bytes(),
            "{stderr}"
        );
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
    let (used_helper, summary) = evidence.expect("run the Young workload");
    if let Some(dir) = std::env::var_os("KLASSIC_GC_ACCEPTANCE_LOG_DIR").map(PathBuf::from) {
        fs::create_dir_all(&dir).expect("create GC acceptance artifact directory");
        fs::write(dir.join("young-helper.jsonl"), &summary)
            .expect("write Young relocation summary");
    }
    assert!(used_helper, "{}", String::from_utf8_lossy(&summary));
}

/// Give each mutator a separate, promoted capture. Leave just one Young
/// referent in each, with no further store before its owner blocks or exits.
/// No direct root should still keep a child value alive during the flips.
#[test]
fn partial_remembered_batches_survive_blocking_and_thread_exit() {
    let (mut source, constructor) = capture_program();
    source.push_str("val count = size(CommandLine#args())\nmutable start = false\n");
    for i in 0..8 {
        writeln!(source, "mutable v{i} = {constructor}(0)").unwrap();
    }
    writeln!(
        source,
        "def writeMain(): Unit = {{ v0 = {constructor}(1); () }}"
    )
    .unwrap();
    for i in 1..8 {
        let block = if i % 2 == 0 { "sleep(1)" } else { "()" };
        writeln!(
            source,
            r#"
mutable done{i} = false
if (count > {i}) thread(() => {{
    while (!start) {{ sleep(1) }}
    v{i} = {constructor}({i} + 1)
    {block}
    done{i} = true
}})"#
        )
        .unwrap();
    }
    source.push_str(
        r#"
val seed = double("s", 13)
assert(churn(seed, 8000) == 131072000)
start = true
writeMain()
"#,
    );
    for i in 1..8 {
        writeln!(source, "while (count > {i} && !done{i}) {{ sleep(1) }}").unwrap();
    }
    source.push_str("assert(churn(seed, 8000) == 131072000)\n");
    for i in 0..8 {
        writeln!(
            source,
            "assert(get(v{i}) == (if (count > {i}) {i} + 1 else 0))"
        )
        .unwrap();
    }
    source.push_str("println(count)\n");
    let input = write_source("partial_remembered", &source);
    let output = temp_path(
        "partial_remembered",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let built = build(&["--gc-log-format=json", "--gc-verify"], &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let runs = [1, 2, 8].map(|count| {
        run_built(
            &output,
            &vec!["worker"; count],
            Some(Duration::from_secs(30)),
        )
    });
    let _ = fs::remove_file(output);
    for (count, run) in [1, 2, 8].into_iter().zip(runs) {
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{count} owners: {stderr}");
        assert_eq!(run.stdout, format!("{count}\n").as_bytes());
        let gc = json_gc_summary(&stderr);
        assert_eq!(gc["full_collections"], 0, "{gc:?}");
        assert!(gc["remset_flipped"] >= count, "{gc:?}");
        assert_eq!(gc["remset_stale_dropped"], 0, "{gc:?}");
        assert_eq!(gc["remset_rerecorded"], 0, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
    }
}
