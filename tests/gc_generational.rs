//! Integration tests for the opt-in generational collector, including target
//! selection, output parity with the evaluator, and collection under load.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{SystemTime, UNIX_EPOCH};

fn klassic_bin() -> &'static str {
    env!("CARGO_BIN_EXE_klassic")
}

fn temp_path(tag: &str, extension: &str) -> PathBuf {
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system time should be after epoch")
        .as_nanos();
    let serial = COUNTER.fetch_add(1, Ordering::Relaxed);
    std::env::temp_dir().join(format!(
        "klassic_gcgen_{tag}_{}_{stamp}_{serial}.{extension}",
        std::process::id()
    ))
}

fn write_source(tag: &str, source: &str) -> PathBuf {
    let path = temp_path(tag, "kl");
    fs::write(&path, source).expect("temp source file should write");
    path
}

/// The heap of a test that does not choose one: small enough that the
/// programs here fill it and collect.
const TEST_HEAP: &str = "--gc-hard-max=201326592";

fn build(flags: &[&str], source: &Path, output: &Path) -> Output {
    let mut args: Vec<String> = flags.iter().map(|flag| flag.to_string()).collect();
    if !flags.contains(&"--gc=legacy")
        && !flags.iter().any(|flag| flag.starts_with("--gc-hard-max"))
    {
        args.push(TEST_HEAP.to_string());
    }
    args.push("build".to_string());
    args.push(source.display().to_string());
    args.push("-o".to_string());
    args.push(output.display().to_string());
    Command::new(klassic_bin())
        .args(&args)
        .output()
        .expect("klassic should run")
}

fn build_failure_stderr(tag: &str, flags: &[&str], source: &str) -> String {
    let source_path = write_source(tag, source);
    let output_path = temp_path(tag, "bin");
    let result = build(flags, &source_path, &output_path);
    let _ = fs::remove_file(&source_path);
    let _ = fs::remove_file(&output_path);
    assert!(
        !result.status.success(),
        "build with {flags:?} should fail\nstdout:\n{}",
        String::from_utf8_lossy(&result.stdout)
    );
    String::from_utf8_lossy(&result.stderr).into_owned()
}

#[allow(dead_code)]
fn gc_stats(stderr: &str) -> std::collections::HashMap<String, u64> {
    let line = stderr
        .lines()
        .find(|line| line.starts_with("gc[generational]:"))
        .unwrap_or_else(|| panic!("no generational --gc-log line in:\n{stderr}"));
    line["gc[generational]:".len()..]
        .split_whitespace()
        .map(|field| {
            let (name, value) = field.split_once('=').expect("name=value field");
            (name.to_string(), value.parse().expect("numeric field"))
        })
        .collect()
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn literals_and_captureless_functions_do_not_allocate_in_the_loop() {
    let source = write_source(
        "static_values",
        r#"
def chosen(flag: Boolean): (Int) => Int = if (flag) (x: Int) => x + 1 else (x: Int) => x - 1
def test(n: Int): Int = {
  mutable sum = 0
  mutable i = 0
  while (i < n) {
    val f = chosen(i % 2 == 0)
    val s = if (i % 2 == 0) "abc" else "def"
    sum += f(length(s))
    i += 1
  }
  sum
}
println(test(1000))
"#,
    );
    let binary = temp_path("static_values", if cfg!(windows) { "exe" } else { "bin" });
    for flags in [
        &["--gc=generational", "--gc-log", "--gc-verify"][..],
        &["--gc=legacy", "--gc-stress"],
    ] {
        let built = build(flags, &source, &binary);
        assert!(
            built.status.success(),
            "{}",
            String::from_utf8_lossy(&built.stderr)
        );
        let run = Command::new(&binary).output().expect("run static values");
        let _ = fs::remove_file(&binary);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"3000\n");
        if flags.contains(&"--gc-log") {
            assert_eq!(gc_stats(&stderr)["allocated_bytes"], 0, "{stderr}");
        }
    }
    let _ = fs::remove_file(source);
}

#[allow(dead_code)]
fn json_gc_summary(stderr: &str) -> std::collections::HashMap<&str, u64> {
    let fields = stderr
        .lines()
        .find_map(|line| line.strip_prefix(r#"{"collector":"generational","event":"summary","#))
        .and_then(|fields| fields.strip_suffix('}'))
        .unwrap_or_else(|| panic!("expected a JSON summary in:\n{stderr}"));
    let mut values = std::collections::HashMap::new();
    for field in fields.split(',') {
        let (key, value) = field.split_once(':').expect("JSON field");
        let key = key.strip_prefix('"').unwrap().strip_suffix('"').unwrap();
        let value: u64 = value.parse().expect("unsigned counter");
        assert!(values.insert(key, value).is_none(), "duplicate field {key}");
    }
    assert!(values["pauses"] > 0, "{stderr}");
    assert!(values["min_pause_ns"] <= values["max_pause_ns"], "{stderr}");
    values
}

fn assert_json_gc_summary(stderr: &str) {
    assert!(json_gc_summary(stderr)["collections"] > 0, "{stderr}");
}

fn assert_cycle_events(stderr: &str) {
    let summary = json_gc_summary(stderr);
    let events = stderr.lines().filter_map(|line| {
        line.strip_prefix(r#"{"collector":"generational","event":"cycle","version":1,"#)
            .and_then(|row| row.strip_suffix('}'))
            .map(|row| {
                row.split(',')
                    .map(|field| {
                        let (name, value) = field.split_once(':').expect("cycle field");
                        (name, value.parse::<u64>().expect("cycle field value"))
                    })
                    .collect::<std::collections::HashMap<_, _>>()
            })
    });
    let mut counts = [0; 3];
    let mut open = None;
    let mut last_timestamp = 0;
    let mut seen = 0;
    for event in events {
        let id = event[r#""cycle_id""#];
        let generation = event[r#""generation""#] as usize;
        let timestamp = event[r#""timestamp_ns""#];
        assert!(generation < counts.len());
        assert!(timestamp >= last_timestamp, "{event:?}");
        last_timestamp = timestamp;
        match event[r#""phase""#] {
            0 => {
                assert!(open.replace((id, generation)).is_none(), "{event:?}");
                counts[generation] += 1;
                assert_eq!(id, counts.iter().sum::<u64>());
            }
            1 => assert_eq!(open.take(), Some((id, generation))),
            phase => panic!("unknown cycle phase {phase}"),
        }
        seen += 1;
    }
    assert_eq!(summary["cycle_events_dropped"], 0);
    assert_eq!(summary["cycle_events"], seen);
    assert_eq!(summary["full_collections"], counts[2]);
    assert_eq!(summary["collections"], counts[0] + counts[2]);
    assert!(counts[1].abs_diff(summary["old_only_collections"]) <= 1);
}

#[allow(dead_code)]
fn assert_pause_samples(stderr: &str) -> u64 {
    let mut events = stderr.lines();
    let summary = json_gc_summary(events.next().expect("summary record"));
    let mut count = 0;
    let mut stopped = 0;
    let mut safepoint = 0;
    let mut parks = 0;
    let mut stalls = 0;
    let mut stall_total = 0;
    let mut stall_max = 0;
    for event in events {
        if event.starts_with(r#"{"collector":"generational","event":"cycle","#) {
            continue;
        }
        if let Some(stall) =
            event.strip_prefix(r#"{"collector":"generational","event":"stall","mutator_slot":"#)
        {
            let (slot, duration) = stall
                .strip_suffix('}')
                .and_then(|fields| fields.split_once(r#", "stall_ns":"#))
                .expect("allocation stall sample");
            assert!(slot.parse::<u64>().expect("mutator slot") < 64);
            let duration = duration.parse::<u64>().expect("stall duration");
            stalls += 1;
            stall_total += duration;
            stall_max = stall_max.max(duration);
            continue;
        }
        if let Some(park) =
            event.strip_prefix(r#"{"collector":"generational","event":"park","mutator_slot":"#)
        {
            let (slot, duration) = park
                .strip_suffix('}')
                .and_then(|fields| fields.split_once(r#", "park_ns":"#))
                .expect("park sample");
            assert!(slot.parse::<u64>().expect("mutator slot") < 64);
            // Start and end can fall on the same tick of the platform clock.
            duration.parse::<u64>().expect("park duration");
            parks += 1;
            continue;
        }
        let durations = event
            .strip_prefix(r#"{"collector":"generational","event":"pause","safepoint_ns":"#)
            .and_then(|rest| rest.strip_suffix('}'))
            .expect("pause record");
        let (safe, stop) = durations
            .split_once(r#", "stopped_ns":"#)
            .expect("pause durations");
        safepoint += safe.parse::<u64>().expect("safepoint duration");
        stopped += stop.parse::<u64>().expect("stopped duration");
        count += 1;
    }
    assert_eq!(summary["pause_samples_dropped"], 0);
    assert_eq!(summary["pause_samples"], count);
    assert_eq!(summary["global_stops"], count);
    assert_eq!(summary["safepoint_total_ns"], safepoint);
    assert_eq!(summary["stopped_total_ns"], stopped);
    assert_eq!(summary["park_samples_dropped"], 0);
    assert_eq!(summary["park_samples"], parks);
    assert_eq!(summary["stall_samples_dropped"], 0);
    assert_eq!(summary["stall_samples"], stalls);
    assert_eq!(summary["stalls"], stalls);
    assert_eq!(summary["total_stall_ns"], stall_total);
    assert_eq!(summary["max_stall_ns"], stall_max);
    assert!(count > 0);
    parks
}

#[test]
fn pause_samples_count_parks_shorter_than_the_clock_resolution() {
    let log = concat!(
        r#"{"collector":"generational","event":"summary","collections":1,"pauses":1,"min_pause_ns":4000,"max_pause_ns":4000,"#,
        r#""stall_samples_dropped":0,"stall_samples":1,"stalls":1,"total_stall_ns":15,"max_stall_ns":15,"#,
        r#""pause_samples":1,"pause_samples_dropped":0,"global_stops":1,"safepoint_total_ns":2000,"stopped_total_ns":4000,"park_samples":2,"park_samples_dropped":0}"#,
        "\n",
        r#"{"collector":"generational","event":"pause","safepoint_ns":2000, "stopped_ns":4000}"#,
        "\n",
        r#"{"collector":"generational","event":"park","mutator_slot":1, "park_ns":0}"#,
        "\n",
        r#"{"collector":"generational","event":"park","mutator_slot":2, "park_ns":5000}"#,
        "\n",
        r#"{"collector":"generational","event":"stall","mutator_slot":1, "stall_ns":15}"#,
        "\n",
    );
    assert_eq!(assert_pause_samples(log), 2);
}

const GC_JSON_SOURCE: &str = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
    def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
    def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
    println(total(build(8)))\n";

#[allow(dead_code)]
fn evaluate(tag: &str, source: &str) -> String {
    let source_path = write_source(tag, source);
    let result = Command::new(klassic_bin())
        .arg(&source_path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&source_path);
    assert!(
        result.status.success(),
        "the host build should run the program\nstderr:\n{}",
        String::from_utf8_lossy(&result.stderr)
    );
    String::from_utf8_lossy(&result.stdout).into_owned()
}

#[test]
fn unknown_gc_mode_is_rejected() {
    let stderr = build_failure_stderr("unknown_mode", &["--gc=bogus"], "println(1)\n");
    assert!(
        stderr.contains("unknown --gc mode 'bogus'"),
        "stderr:\n{stderr}"
    );
}

#[test]
fn gc_log_format_rejects_invalid_choices() {
    let stderr = build_failure_stderr("bad_gc_log_format", &["--gc-log-format=xml"], "1\n");
    assert!(stderr.contains("--gc-log-format=xml"), "{stderr}");
    let stderr = build_failure_stderr(
        "legacy_json_log",
        &["--gc=legacy", "--gc-log-format=json"],
        "1\n",
    );
    assert!(
        stderr.contains("requires a --gc=generational build"),
        "{stderr}"
    );
}

#[test]
fn gc_verify_requires_a_generational_build() {
    let stderr = build_failure_stderr("legacy_gc_verify", &["--gc=legacy", "--gc-verify"], "1\n");
    assert!(
        stderr.contains("--gc-verify requires a --gc=generational build"),
        "{stderr}"
    );
}

#[test]
fn gc_pause_samples_require_a_direct_generational_build() {
    let stderr = build_failure_stderr(
        "gc_pause_samples_mode",
        &["--gc=legacy", "--gc-pause-samples"],
        "1\n",
    );
    assert!(
        stderr.contains("--gc-pause-samples requires a direct --gc=generational build"),
        "{stderr}"
    );
}

#[cfg(all(target_os = "windows", target_arch = "x86_64"))]
#[test]
fn windows_generational_emits_a_json_summary() {
    let input = write_source("win_gc_json", GC_JSON_SOURCE);
    let output = temp_path("win_gc_json", "exe");
    let result = build(
        &[
            "--gc=generational",
            "--gc-log-format=json",
            "--gc-stress",
            "--gc-pause-samples",
        ],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = Command::new(&output)
        .output()
        .expect("the PE image should run");
    let _ = fs::remove_file(output);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout).trim(), "37");
    assert_pause_samples(&stderr);
    assert_cycle_events(&stderr);
}

/// Hold every worker slot until all checks have run. The limit is
/// independent of the number of processors and the order threads start.
#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn parallel_work_recovers_when_all_thread_slots_are_in_use() {
    let source = r#"
        import std.parallel
        import std.result.{attempt}
        mutable release = false
        mutable i = 0
        while(i < 63) {
          thread(() => { while(!release) sleep(10) })
          i += 1
        }
        if(!isEmpty(CommandLine#args())) thread(() => println("unexpected"))
        println(attempt(() => thread(() => println("unexpected"))))
        val seen = Array#new(4, 0)
        val result = [0, 2].parallelMap((start) => {
          [start, start + 1].parallelMap((n) => {
            seen[n] = seen[n] + 1
            n * 3
          }, 2)
        }, 2)
        println(result)
        println(Array#toList(seen))
        println(attempt(() => [1, 2].parallelMap((n) => if(n == 2) __fail("bad item") else n, 2)))
        release = true
    "#;
    let input = write_source("parallel_capacity", source);
    let output = temp_path("parallel_capacity", "exe");
    let result = build(&["--gc=generational"], &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let timeout = Some(std::time::Duration::from_secs(60));
    let handled = run_built(&output, &[], timeout);
    let unhandled = run_built(&output, &["unhandled"], timeout);
    let _ = fs::remove_file(output);
    assert!(handled.status.success(), "{handled:?}");
    assert!(handled.stderr.is_empty(), "{handled:?}");
    assert_eq!(
        String::from_utf8_lossy(&handled.stdout),
        "Err(too many threads)\n[[0, 3], [6, 9]]\n[1, 1, 1, 1]\nErr(bad item)\n"
    );
    assert_eq!(unhandled.status.code(), Some(1));
    assert!(unhandled.stdout.is_empty());
    assert_eq!(unhandled.stderr, b"klassic: too many threads\n");
}

#[cfg(all(target_os = "windows", target_arch = "x86_64"))]
#[test]
fn windows_mutators_inherit_literal_roots_and_finish_nested_threads() {
    let source = "
        enum Item { case Box(n: Int) }
        def value(x: Item): Int = x match { case Box(n) => n }
        def churn(i: Int): Int =
          if (i == 0) value(Box(i)) else value(Box(i)) + churn(i - 1)
        val items = [Box(churn(1)), Box(churn(2))]
        mutable result = 0
        thread(() => {
          val extra = Box(churn(3))
          thread(() => {
            val subtotal = churn(40)
            println(items.map((x) => value(x)))
            result = value(extra) + subtotal
          })
        })
        while (result == 0) { sleep(1) }
        println(result)
    ";
    let input = write_source("win_nested", source);
    let output = temp_path("win_nested", "exe");
    let result = build(
        &["--gc=generational", "--gc-stress", "--gc-verify"],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = run_built(&output, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(output);
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(run.stdout, b"[1, 3]\n826\n");
}

#[cfg(any(
    all(target_os = "windows", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64")
))]
#[test]
fn native_mutators_write_complete_heap_strings_concurrently() {
    let source = "
        def write(ch: String): Unit = {
          mutable text = ch
          mutable i = 0
          while (i < 16) { text = text + text; i += 1 }
          i = 0
          while (i < 8) { println(text); i += 1 }
          ()
        }
        thread(() => { write(\"x\") })
        write(\"y\")
    ";
    let input = write_source("native_output", source);
    let output = temp_path("native_output", if cfg!(windows) { "exe" } else { "bin" });
    let result = build(&["--gc=generational", "--gc-stress"], &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = run_built(&output, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(output);
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    for (byte, count) in [(b'x', 8 * 65536), (b'y', 8 * 65536), (b'\n', 16)] {
        assert_eq!(run.stdout.iter().filter(|&&b| b == byte).count(), count);
    }
    assert_eq!(run.stdout.len(), 16 * 65536 + 16);
}

#[cfg(any(
    target_os = "linux",
    all(target_os = "windows", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64")
))]
#[test]
fn heap_strings_use_scoped_pins_when_writing_a_regular_file() {
    let source = write_source(
        "pinned_regular_output",
        r#"
def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)
val seed = head(CommandLine#args())
thread(() => {
    println(dbl(seed, 18))
    println(dbl(seed, 16))
})
"#,
    );
    let binary = temp_path(
        "pinned_regular_output",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let stdout = temp_path("pinned_regular_output", "txt");
    let built = build(&["--gc-log", "--gc-verify"], &source, &binary);
    let _ = fs::remove_file(source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = Command::new(&binary)
        .arg("x")
        .stdout(fs::File::create(&stdout).expect("create regular output file"))
        .output()
        .expect("run the compiled program");
    let piped = Command::new(&binary)
        .arg("x")
        .output()
        .expect("run the compiled program with piped output");
    let actual = fs::read(&stdout).expect("read regular output file");
    let _ = fs::remove_file(stdout);
    let _ = fs::remove_file(binary);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    let mut expected = vec![b'x'; 1 << 18];
    expected.push(b'\n');
    expected.extend(vec![b'x'; 1 << 16]);
    expected.push(b'\n');
    assert_eq!(actual, expected);
    let stats = gc_stats(&stderr);
    assert!(stats["old_pins_acquired"] >= 4, "{stats:?}");
    assert_eq!(stats["old_pin_scopes"], 0, "{stats:?}");
    assert!(stats["young_pins_acquired"] > 0, "{stats:?}");
    assert_eq!(stats["young_pin_scopes"], 0, "{stats:?}");
    let pipe_stderr = String::from_utf8_lossy(&piped.stderr);
    assert!(piped.status.success(), "{pipe_stderr}");
    assert_eq!(piped.stdout, expected);
    let pipe_stats = gc_stats(&pipe_stderr);
    assert_eq!(pipe_stats["old_pins_acquired"], 0);
    assert_eq!(pipe_stats["young_pins_acquired"], 0);
}

#[test]
fn removed_backend_option_is_rejected() {
    for backend in ["llvm", "c"] {
        let stderr = build_failure_stderr("backend", &["--backend", backend], "println(1)\n");
        assert!(
            stderr.contains("--backend is no longer supported"),
            "backend {backend} stderr:\n{stderr}"
        );
    }
}

#[test]
fn generational_builds_for_every_direct_target() {
    // Every direct backend carries its generational runtime.
    for target in [
        "x86_64-unknown-linux-gnu",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
    ] {
        let source_path = write_source("target", "println(\"hi\")\n");
        let output_path = temp_path("target", "bin");
        let result = build(
            &[
                "--gc=generational",
                "--gc-log-format=json",
                "--target",
                target,
            ],
            &source_path,
            &output_path,
        );
        let _ = fs::remove_file(&source_path);
        let _ = fs::remove_file(&output_path);
        assert!(
            result.status.success(),
            "{target}: stderr:\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn generational_poison_exercises_slow_barriers_under_stress() {
    let input = write_source("gc_poison", GC_JSON_SOURCE);
    let output = temp_path("gc_poison", if cfg!(windows) { "exe" } else { "bin" });
    let result = build(
        &[
            "--gc=generational",
            "--gc-stress",
            "--gc-poison",
            "--gc-verify",
            "--gc-log",
        ],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = run_built(&output, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(output);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"37\n");
    let stats = gc_stats(&stderr);
    assert!(
        stats["collections"] > 0 && stats["slow_loads"] > 0,
        "{stderr}"
    );
}

#[test]
fn pre_touch_requires_a_direct_generational_build() {
    assert!(
        build_failure_stderr(
            "pre_touch_mode",
            &["--gc=legacy", "--gc-pre-touch"],
            "println(1)\n"
        )
        .contains("--gc-pre-touch requires a direct --gc=generational build")
    );
}

#[test]
fn gc_large_pages_require_a_direct_linux_generational_build() {
    for flags in [
        &["--gc=legacy", "--gc-large-pages=try"][..],
        &[
            "--gc=generational",
            "--gc-large-pages=required",
            "--target",
            "aarch64-apple-darwin",
        ],
    ] {
        let stderr = build_failure_stderr("hugetlb_mode", flags, "println(1)\n");
        assert!(
            stderr.contains("require a direct Linux x86-64 generational build"),
            "{stderr}"
        );
    }
    let stderr = build_failure_stderr("hugetlb_bad", &["--gc-large-pages=never"], "1\n");
    assert!(stderr.contains("--gc-large-pages=never"), "{stderr}");
}

#[test]
fn heap_options_reject_invalid_values_and_legacy_builds() {
    let stderr = build_failure_stderr(
        "heap_option_value",
        &["--gc=generational", "--gc-hard-max=abc"],
        "println(1)\n",
    );
    assert!(stderr.contains("invalid GC option value"), "{stderr}");

    let stderr = build_failure_stderr(
        "heap_option_backend",
        &["--gc=legacy", "--gc-min-heap=1048576"],
        "println(1)\n",
    );
    assert!(stderr.contains("require a generational build"), "{stderr}");
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
#[test]
fn collection_literal_roots_survive_recursive_relocation() {
    let source = "
            enum Item { case Box(n: Int) }
            def value(x: Item): Int = x match { case Box(n) => n }
            def sum(n: Int): Int = {
              val items = [Box(n), Box(n + 1), Box(n + 2)]
              val subtotal = if (n == 0) 0 else sum(n - 1)
              println(items.map((x) => value(x)))
              subtotal + 1
            }
            println(sum(30))
        ";
    let expected = evaluate("literal_recursion", source);
    let input = write_source("literal_recursion", source);
    let output = temp_path(
        "literal_recursion",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let result = build(
        &[
            "--gc=generational",
            "--gc-stress",
            "--gc-verify",
            "--gc-log",
        ],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = Command::new(&output)
        .output()
        .expect("native recursion fixture should run");
    let _ = fs::remove_file(output);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, expected.as_bytes());
    let stats = gc_stats(&stderr);
    assert!(stats["collections"] > 1, "{stats:?}");
    assert_eq!(stats["unmarked_copied"], 0, "{stats:?}");
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
/// Run a program until its statistics say that it `reached` what the test is
/// about, five times at most. For what depends on the order in which several
/// threads copy: the page of an object, say, and with it whether that page can
/// move. Every run must succeed and print the same.
fn run_until(
    path: &Path,
    args: &[&str],
    timeout: std::time::Duration,
    reached: impl Fn(&std::collections::HashMap<&str, u64>) -> bool,
) -> Output {
    let mut last: Option<Output> = None;
    for _ in 0..5 {
        let run = run_built(path, args, Some(timeout));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        if let Some(last) = &last {
            assert_eq!(run.stdout, last.stdout, "{stderr}");
        }
        let done = reached(&json_gc_summary(
            stderr.lines().next().expect("summary record"),
        ));
        last = Some(run);
        if done {
            break;
        }
    }
    last.expect("a run")
}

fn run_built(path: &Path, args: &[&str], timeout: Option<std::time::Duration>) -> Output {
    let mut command = Command::new(path);
    command.args(args);
    if let Some(timeout) = timeout {
        use std::io::Read;
        use std::process::Stdio;
        use std::time::{Duration, Instant};
        let mut child = command
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("compiled binary should run");
        fn drain(mut pipe: impl Read + Send + 'static) -> std::thread::JoinHandle<Vec<u8>> {
            std::thread::spawn(move || {
                let mut bytes = Vec::new();
                pipe.read_to_end(&mut bytes)
                    .expect("read compiled binary output");
                bytes
            })
        }
        let stdout = drain(child.stdout.take().expect("stdout pipe"));
        let stderr = drain(child.stderr.take().expect("stderr pipe"));
        let deadline = Instant::now() + timeout;
        let (status, timed_out) = loop {
            if let Some(status) = child.try_wait().expect("poll compiled binary") {
                break (status, None);
            }
            if Instant::now() >= deadline {
                let snapshot = || {
                    fs::read_dir(format!("/proc/{}/task", child.id()))
                        .into_iter()
                        .flatten()
                        .flatten()
                        .map(|thread| {
                            let path = thread.path();
                            let channel =
                                fs::read_to_string(path.join("wchan")).unwrap_or_default();
                            let syscall =
                                fs::read_to_string(path.join("syscall")).unwrap_or_default();
                            format!(
                                "{}: {} {}",
                                thread.file_name().to_string_lossy(),
                                channel.trim(),
                                syscall.trim()
                            )
                        })
                        .collect::<Vec<_>>()
                };
                let before = snapshot();
                let states = if before.is_empty() {
                    vec![before]
                } else {
                    std::thread::sleep(Duration::from_millis(100));
                    vec![before, snapshot()]
                };
                child.kill().expect("stop timed-out binary");
                break (child.wait().expect("reap timed-out binary"), Some(states));
            }
            std::thread::sleep(Duration::from_millis(10));
        };
        let stdout = stdout.join().expect("collect stdout");
        let stderr = stderr.join().expect("collect stderr");
        if let Some(states) = timed_out {
            let _ = fs::remove_file(path);
            panic!(
                "compiled binary {path:?} timed out with {args:?}, thread states {states:?}\nstdout:\n{}\nstderr:\n{}",
                String::from_utf8_lossy(&stdout),
                String::from_utf8_lossy(&stderr),
            );
        }
        Output {
            status,
            stdout,
            stderr,
        }
    } else {
        command.output().expect("compiled binary should run")
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn admission_control_reports_live_set_beyond_the_bound() {
    let program = r#"
def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)
val input = head(CommandLine#args())
val keep = dbl(input, 22)
val seed = dbl(input, 15)
mutable i = 0
mutable total = 0
while (i < 2400) {
    total += length(seed + seed)
    i += 1
}
println(length(keep) + total)
"#;
    let source = write_source("gc_assumptions", program);
    let executable = temp_path("gc_assumptions", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &[
            "--gc=generational",
            "--gc-log-format=json",
            "--gc-assume-live-bytes=1048576",
            "--gc-assume-young-bytes-per-ms=1",
        ],
        &source,
        &executable,
    );
    let _ = fs::remove_file(source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(
        &executable,
        &["s"],
        Some(std::time::Duration::from_secs(30)),
    );
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"161480704\n");
    let mut lines = stderr.lines();
    let stats = json_gc_summary(lines.next().expect("GC summary"));
    assert!(stats["assumption_violations"] >= 2, "{stderr}");
    assert!(
        stats["assumption_last_live_bytes"] >= 4 * 1024 * 1024,
        "{stderr}"
    );
    assert!(stats["assumption_last_young_bytes_per_ms"] > 1, "{stderr}");
    assert_eq!(
        lines.next(),
        Some(format!(
            r#"{{"collector":"generational","event":"assumption_violation","count":{},"live_bytes":{},"full_live_bytes":{},"young_bytes_per_ms":{},"allocation_bytes_per_ms":0}}"#,
            stats["assumption_violations"],
            stats["assumption_last_live_bytes"],
            stats["assumption_last_full_live_bytes"],
            stats["assumption_last_young_bytes_per_ms"],
        ).as_str())
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn admission_control_reports_direct_old_allocation_without_a_young_flip() {
    // Cross the Old mark watermark while keeping total allocation below one
    // Old half. Let the worker finish marking between Old allocations.
    let program = r#"
def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)
val seed = dbl(head(CommandLine#args()), 20)
mutable count = 0
mutable bytes = 0
while (count < 24) {
    bytes += length(seed + seed)
    count += 1
    sleep(2)
}
println(bytes)
"#;
    let source = write_source("gc_old_rate", program);
    let executable = temp_path("gc_old_rate", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &[
            "--gc=generational",
            "--gc-log",
            "--gc-assume-allocation-bytes-per-ms=1",
        ],
        &source,
        &executable,
    );
    let _ = fs::remove_file(source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(
        &executable,
        &["s"],
        Some(std::time::Duration::from_secs(30)),
    );
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"50331648\n");
    let stats = gc_stats(&stderr);
    assert_eq!(stats["collections"], 0, "{stderr}");
    assert!(stats["old_marks_completed"] > 0, "{stderr}");
    assert!(stats["assumption_violations"] > 0, "{stderr}");
    assert!(
        stats["assumption_last_allocation_bytes_per_ms"] > 1,
        "{stderr}"
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_old_mark_reuses_and_splits_large_extents() {
    let definitions = r#"
enum Holder { case Text(bytes: String) }
def dbl(s: String, n: Int): String = {
    mutable value = s
    mutable remaining = n
    while (remaining > 0) {
        value = value + value
        remaining -= 1
    }
    value
}
def churn(part: String): Int = {
    mutable total = 0
    mutable i = 0
    while (i < 2300) {
        val chunk = part + part
        total += length(chunk)
        i += 1
    }
    total
}
"#;
    let source = format!(
        r#"{definitions}
def abandoned(): Int = Text(dbl("d", 23)) match {{ case Text(bytes) => length(bytes) }}
val keep = dbl("kept", 20)
val dropped = abandoned()
val part = dbl("x", 15)
println(churn(part))
println(keep == dbl("kept", 20))
"#
    );
    let mut flags = vec!["--gc-log", "--gc-verify"];
    if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        flags.push("--gc-uncommit-delay-ms=0");
    }
    let run_fixture = |program: &str| {
        let input = write_source("old_extents", program);
        let executable = temp_path("old_extents", if cfg!(windows) { "exe" } else { "bin" });
        let result = build(&flags, &input, &executable);
        let _ = fs::remove_file(input);
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let _ = fs::remove_file(executable);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(
            run.status.success(),
            "{stderr}\n{}",
            String::from_utf8_lossy(&run.stdout)
        );
        (run.stdout, gc_stats(&stderr))
    };
    let (stdout, stats) = run_fixture(&source);
    assert_eq!(stdout, b"150732800\ntrue\n");
    assert_eq!(stats["full_collections"], 0, "{stats:?}");
    if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        let discarded = stats["discarded_dead_old_bytes"];
        let page = klassic_native::gc_abi::HEAP_PAGE_BYTES;
        assert!(
            discarded >= 7 * 1024 * 1024 && discarded.is_multiple_of(page),
            "{stats:?}"
        );
    }

    // Promote the two small strings before building the Old backing
    // strings. Keep every large operand live so no intermediate extent
    // can change where the later holes land.
    let backing_strings = r#"
val seed = dbl("s", 15)
val p0 = dbl("ppppppp", 14)
println(churn(seed))
val p1 = p0 + p0
val p2 = p1 + p1
val p3 = p2 + p2
val p4 = p3 + p3
val p5 = p4 + p4
val p6 = p5 + p5
val keep = p6 + p6
"#;
    let check_backing_strings = r#"
assert(length(p0) + length(p1) + length(p2) + length(p3) + length(p4) + length(p5) + length(p6) + length(keep) == 29245440)
"#;
    for split in [false, true] {
        let (abandon, operands, replacement, expected_bytes) = if split {
            // Two adjacent holes must be coalesced to fit this request.
            (
                r#"val first = left + right
  val second = left + right
  assert(length(first) == length(second))
  Text(first) match { case Text(bytes) => length(bytes) }"#,
                "p5, p3",
                "p5 + p4",
                5_505_024,
            )
        } else {
            (
                "Text(left + right) match { case Text(bytes) => length(bytes) }",
                "p6, p4",
                "p6 + p4",
                9_175_040,
            )
        };
        let program = format!(
            r#"{definitions}{backing_strings}
def abandonHole(left: String, right: String): Int = {{
  {abandon}
}}
val hole = abandonHole({operands})
val guard = p0 + p0
println(churn(seed))
// Let background reclamation retire the dead extent before reuse.
sleep(200)
val replacement = {replacement}
println(length(replacement))
println(substring(replacement, 0, 4) == "pppp")
assert(length(guard) == 229376)
{check_backing_strings}
"#
        );
        let (stdout, stats) = run_fixture(&program);
        assert_eq!(
            stdout,
            format!("150732800\n150732800\n{expected_bytes}\ntrue\n").as_bytes()
        );
        assert_eq!(stats["full_collections"], 0, "{stats:?}");
        assert!(stats["old_reused_allocations"] > 0, "{stats:?}");
        assert!(stats["old_reused_bytes"] >= expected_bytes, "{stats:?}");
        if split {
            assert!(stats["old_split_allocations"] > 0, "{stats:?}");
            assert!(stats["old_coalesced_extents"] > 0, "{stats:?}");
        }
    }

    // The join is larger than the dead tail and fits at the frontier
    // once that tail has been trimmed.
    let tail = format!(
        r#"{definitions}{backing_strings}
def abandonTail(left: String, right: String): Int = Text(left + right) match {{ case Text(bytes) => length(bytes) }}
val pad = p5 + p4
val released = abandonTail(p6, p4)
println(churn(seed))
sleep(200)
val joined = keep + keep
println(length(keep))
println(length(joined))
println(substring(joined, 0, 4) == "pppp")
assert(length(pad) == 5505024)
{check_backing_strings}
"#
    );
    let (stdout, stats) = run_fixture(&tail);
    assert_eq!(stdout, b"150732800\n150732800\n14680064\n29360128\ntrue\n");
    assert!(stats["old_trimmed_bytes"] > 0, "{stats:?}");
    assert_eq!(stats["full_collections"], 0, "{stats:?}");
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_marks_a_sparse_old_page_after_old_tree_becomes_unreachable() {
    let source = include_str!("gc_generational/sparse_old_page.kl");
    let input = write_source("sparse_old_page", source);
    let executable = temp_path("sparse_old_page", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &["--gc-log-format=json", "--gc-verify"],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"327680000\n65536\n344064000\n347\n");
    let gc = json_gc_summary(&stderr);
    let page_size = klassic_native::gc_abi::HEAP_PAGE_BYTES;
    assert_eq!(gc["full_collections"], 0, "{gc:?}");
    let page = gc["old_candidate_page"];
    let live_bytes = gc["old_candidate_live_bytes"];
    assert!(gc["old_mark_footprint_bytes"] <= 2 * page_size, "{gc:?}");
    if page == 0 {
        assert!(
            gc["old_page_candidates"] > 0 || gc["old_sparse_moved_objects"] > 0,
            "{gc:?}"
        );
    } else {
        assert!(page.is_multiple_of(page_size), "{gc:?}");
        assert!((1..=page_size / 4).contains(&live_bytes), "{gc:?}");
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_old_pressure_restarts_marks_below_young_trigger() {
    let source = r#"
enum Wrapped { case Text(value: String) }
def doubles(input: String, n: Int): String =
  if (n == 0) input else doubles(input + input, n - 1)
def makeDead(): Int = length(Text(doubles("d", 19)) match { case Text(value) => value })
def spendOld(input: String, n: Int): Int = {
  mutable i = 0
  mutable bytes = 0
  while (i < n) {
    val chunk = doubles(input, 22)
    bytes += length(chunk)
    i += 1
  }
  bytes
}
def settle(input: String): Int = {
  mutable polls = 0
  while (polls < 100) {
    sleep(2)
    // A mark is finished where a thread takes a new page: use some of them.
    val tick = doubles(input, 12)
    assert(length(tick) == 4096)
    polls += 1
  }
  polls
}
val strong = Text(doubles("s", 19))
println(makeDead())
println(spendOld("o", 3))
println(settle("y"))
println(makeDead())
println(spendOld("o", 2))
println(settle("y"))
println(length(strong match { case Text(value) => value }))
"#;
    let input = write_source("old_pressure_marks", source);
    let output = temp_path(
        "old_pressure_marks",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let built = build(&["--gc-log-format=json", "--gc-verify"], &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(&output, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(output);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(
        run.stdout, b"524288\n12582912\n100\n524288\n8388608\n100\n524288\n",
        "{stderr}"
    );
    let gc = json_gc_summary(&stderr);
    assert_eq!(gc["collections"], 0, "{gc:?}");
    assert_eq!(gc["old_only_collections"], 0, "{gc:?}");
    assert!(gc["pages_used"] < gc["mark_trigger_pages"], "{gc:?}");
    assert!(gc["allocated_bytes"] >= 32 * 1024 * 1024, "{gc:?}");
    assert!(gc["old_pressure_mark_starts"] >= 2, "{gc:?}");
    assert!(gc["old_marks_finished_independently"] >= 2, "{gc:?}");
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
fn sparse_old_holder() -> String {
    use std::fmt::Write;

    // The record is allocated directly in Old and provides an indexed
    // inbound edge to the small string after the producing frame returns.
    let extra_fields = 16_385;
    let mut holder = String::from("enum OldHolder { case Wide(link: String");
    for field in 0..extra_fields {
        write!(holder, ", f{field}: Int").unwrap();
    }
    holder.push_str(") }\ndef hold(link: String): OldHolder = Wide(link");
    holder.push_str(&", 1".repeat(extra_fields));
    holder.push_str(")\ndef kept(holder: OldHolder): String = holder match { case Wide(link");
    holder.push_str(&", _".repeat(extra_fields));
    holder.push_str(") => link }");
    holder
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
#[test]
fn native_moves_sparse_old_objects_while_two_mutators_churn() {
    // The seed, live string and filler age into one Old page before the
    // filler scope ends, and leave no room there for another object.
    let source = include_str!("gc_generational/sparse_old_move.kl.in")
        .replace("@HOLDER@", &sparse_old_holder())
        .replace("@SEED@", &"s".repeat(8192))
        .replace("@FILLER@", &"f".repeat(122788));
    let input = write_source("sparse_old_move", &source);
    let executable = temp_path("sparse_old_move", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &["--gc-log-format=json", "--gc-verify"],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"196608000\n122788\n442368004\nkeep\n16384\n");
    let gc = json_gc_summary(&stderr);
    assert_eq!(gc["full_collections"], 0, "{gc:?}");
    assert!(gc["old_sparse_cycles"] > 0, "{gc:?}");
    assert!(gc["old_only_collections"] > 0, "{gc:?}");
    assert!(gc["old_sparse_moved_objects"] >= 2, "{gc:?}");
    assert!(gc["old_sparse_indexed_cycles"] > 0, "{gc:?}");
    assert!(gc["old_sparse_indexed_slots"] > 0, "{gc:?}");
    assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
    if let Some(dir) = std::env::var_os("KLASSIC_GC_ACCEPTANCE_LOG_DIR").map(PathBuf::from) {
        fs::create_dir_all(&dir).expect("create GC acceptance artifact directory");
        fs::write(dir.join("sparse-old-move.jsonl"), stderr.as_bytes())
            .expect("write Old relocation summary");
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_moves_several_sparse_old_pages_while_two_mutators_churn() {
    use std::fmt::Write;

    // A promoted record holds the small strings on the three sparse
    // pages and the seeds of the second and third page.
    const LINKS: [&str; 5] = ["keep", "more", "last", "seed_more", "seed_last"];
    let mut holder = String::from("enum OldHolder { case Wide(");
    holder.push_str(&LINKS.map(|link| format!("{link}: String")).join(", "));
    holder.push_str(") }\ndef hold(");
    holder.push_str(&LINKS.map(|link| format!("{link}: String")).join(", "));
    holder.push_str("): OldHolder = Wide(");
    holder.push_str(&LINKS.join(", "));
    holder.push_str(")\n");
    for (index, link) in LINKS.iter().enumerate() {
        let pattern = LINKS.map(|other| if other == *link { other } else { "_" });
        writeln!(
            holder,
            "def kept{index}(holder: OldHolder): String = holder match {{ case Wide({}) => {link} }}",
            pattern.join(", ")
        )
        .unwrap();
    }

    // Each stage repeats the single-page layout: seed, live string and filler
    // fill one integral Old page.
    let source = include_str!("gc_generational/sparse_old_pages.kl.in")
        .replace("@HOLDER@", &holder)
        .replace("@SEED@", &"s".repeat(8192))
        .replace("@SEED_MORE@", &"t".repeat(8192))
        .replace("@SEED_LAST@", &"u".repeat(8192))
        .replace("@FILLER@", &"f".repeat(122788))
        .replace("@FILLER_MORE@", &"g".repeat(122788))
        .replace("@FILLER_LAST@", &"h".repeat(122788));
    let expected = evaluate("sparse_old_pages_eval", &source);
    let input = write_source("sparse_old_pages", &source);
    let executable = temp_path(
        "sparse_old_pages",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let built = build(
        &["--gc-log-format=json", "--gc-verify"],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{stderr}");
    assert_eq!(
        expected,
        "196608000\n196608000\n196608000\n368364\n442368012\nkeepmorelast\n32768\n"
    );
    let gc = json_gc_summary(&stderr);
    assert_eq!(gc["full_collections"], 0, "{gc:?}");
    assert!(gc["old_pages_moved_max"] >= 3, "{gc:?}");
    assert!(gc["old_sparse_moved_objects"] >= 6, "{gc:?}");
    assert!(gc["old_sparse_indexed_slots"] > 0, "{gc:?}");
    assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
    if let Some(dir) = std::env::var_os("KLASSIC_GC_ACCEPTANCE_LOG_DIR").map(PathBuf::from) {
        fs::create_dir_all(&dir).expect("create GC acceptance artifact directory");
        fs::write(
            dir.join("sparse-old-multi-page-move.jsonl"),
            stderr.as_bytes(),
        )
        .expect("write multi-page Old relocation summary");
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_allocating_child_reports_oom_for_live_old_data() {
    let source = "
        enum Chain { case End; case Link(text: String, prev: Chain) }
        def fill(seed: String, n: Int, roots: Chain): Chain =
          if (n == 0) roots else fill(seed, n - 1, Link(seed + seed, roots))
        def count(roots: Chain): Int = roots match {
          case End => 0
          case Link(text, prev) => length(text) + count(prev)
        }
        mutable seed = \"x\"
        mutable i = 0
        while (i < 19) { seed = seed + seed; i += 1 }
        val input = seed
        val mutators = size(CommandLine#args())
        mutable ready = 0
        mutable start = false
        mutable index = 1
        while (index < mutators) {
          val id = index
          thread(() => {
            ready = id
            while (!start) { sleep(1) }
            println(count(fill(input, 160, End)))
          })
          while (ready != id) { sleep(1) }
          index += 1
        }
        println(ready + 1)
        start = true
        if (mutators == 1) { println(count(fill(input, 160, End))) }
    ";
    // Allocation exhaustion: each 1 MiB string allocates in Old directly.
    // Past the accounted capacity (the relocation reserve stays free), the
    // allocation stalls, forces one full collection, and only then fails.
    for hard_max in [None, Some("--gc-hard-max=33554432")] {
        let source_path = write_source("native_child_oom", source);
        let executable = temp_path(
            "native_child_oom",
            if cfg!(windows) { "exe" } else { "bin" },
        );
        let flags: Vec<_> = hard_max.into_iter().collect();
        let result = build(&flags, &source_path, &executable);
        let _ = fs::remove_file(source_path);
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let runs = [1, 2, 8].map(|mutators| {
            run_built(
                &executable,
                &vec!["worker"; mutators],
                Some(std::time::Duration::from_secs(30)),
            )
        });
        let _ = fs::remove_file(executable);
        for (mutators, run) in [1, 2, 8].into_iter().zip(runs) {
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert_eq!(
                run.status.code(),
                Some(1),
                "{flags:?}, {mutators}: {stderr}"
            );
            assert_eq!(run.stdout, format!("{mutators}\n").as_bytes());
            assert!(
                stderr.contains(
                    "out of memory (--gc=generational live data exceeds an Old semispace)"
                ),
                "{flags:?}, {mutators}: {stderr}"
            );
        }
    }
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn native_mutator_acceptance_runs_one_two_and_eight() {
    let source = include_str!("../docs/gc/repro/linux-mutator-acceptance.kl");
    let source = format!(
        "{}\n{source}",
        include_str!("gc_generational/sparse_old_acceptance.kl.in")
            .replace("@SEED@", &"s".repeat(8192))
            .replace("@FILLER@", &"f".repeat(122724))
    );
    let input = write_source("native_mutators", &source);
    let output = temp_path("native_mutators", if cfg!(windows) { "exe" } else { "bin" });
    let log_dir = std::env::var_os("KLASSIC_GC_ACCEPTANCE_LOG_DIR").map(PathBuf::from);
    let mut flags = vec!["--gc-log-format=json", "--gc-verify"];
    if log_dir.is_some() {
        flags.push("--gc-pause-samples");
    }
    let result = build(&flags, &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let runs = [1, 2, 8].map(|mutators| {
        run_until(
            &output,
            &vec!["worker"; mutators],
            std::time::Duration::from_secs(60),
            // A sparse page may also move along with a Young flip.
            |gc| gc["old_sparse_moved_objects"] > 0 && gc["old_only_collections"] > 0,
        )
    });
    let _ = fs::remove_file(output);

    let mut reclaimed_by_helper = 0;
    let mut marked_by_helper = 0;
    for (mutators, run) in [1, 2, 8].into_iter().zip(runs) {
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{mutators} mutators: {stderr}");
        let expected = b"196608000\n122724\n442368004\nkeep\n1048576000\n167772160\n3342337\n";
        assert_eq!(run.stdout, expected);
        let stats = json_gc_summary(stderr.lines().next().expect("summary record"));
        assert_cycle_events(&stderr);
        assert!(
            stats["young_cycle_ewma_ns"] > 0 && stats["young_allocation_ewma_bytes_per_ms"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        assert!(
            stats["old_only_collections"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        assert!(
            stats["old_sparse_moved_objects"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        assert_eq!(
            stats["old_only_mutators_max"], mutators as u64,
            "{mutators} mutators: {stats:?}"
        );
        assert_eq!(stats["reclaim_worker_started"], 1, "{mutators} mutators");
        assert!(
            stats
                .get("old_marks_finished_independently")
                .copied()
                .unwrap_or(0)
                > 0,
            "{mutators} mutators: {stats:?}"
        );
        reclaimed_by_helper += stats["reclaim_worker_pages"];
        marked_by_helper += stats["mark_helper_marked"];
        assert_eq!(
            stats["remset_epoch"],
            stats["collections"] + stats["old_only_collections"],
            "{stats:?}"
        );
        assert!(
            stats["old_mark_covered_pages"] >= stats["old_mark_start_pages"]
                && stats["old_mark_footprint_bytes"]
                    <= stats["old_mark_covered_pages"] * klassic_native::gc_abi::HEAP_PAGE_BYTES,
            "{mutators} mutators: {stats:?}"
        );
        assert!(stats["remset_flips"] > 0, "{mutators} mutators: {stats:?}");
        assert_eq!(
            stats["full_collections"],
            stats["full_old_allocation"]
                + stats["full_young_retry"]
                + stats["full_remset_wrap"]
                + stats["full_promotion_bound"],
            "{mutators} mutators: {stats:?}"
        );
        assert!(
            stats["mark_young_overlaps"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        // The Young lane validates cuts that the relocations consume.
        assert!(
            stats["young_marks_completed"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        assert_eq!(
            stats["unmarked_copied"], 0,
            "{mutators} mutators: {stats:?}"
        );
        if let Some(dir) = &log_dir {
            assert_pause_samples(&stderr);
            assert_eq!(stats["gc_worker_cpu_failed"], 0);
            // Both helpers did real work in this acceptance workload.
            assert!(stats["gc_worker_cpu_sampled"] >= 2, "{stats:?}");
            fs::create_dir_all(dir).expect("create GC acceptance artifact directory");
            fs::write(dir.join(format!("mutators-{mutators}.jsonl")), run.stderr)
                .expect("write GC acceptance samples");
        }
    }
    assert!(
        reclaimed_by_helper > 0,
        "no payload cleared by the second GC worker"
    );
    assert!(
        marked_by_helper > 0,
        "no referents discovered by the second GC worker"
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn allocating_mutator_can_pause_a_busy_mutator_without_sleep() {
    let source = r#"
def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + "x", n - 1)
mutable entered = false
mutable release = false
thread(() => {
    entered = true
    while (!release) { () }
    println("child")
})
while (!entered) { () }
mutable total = 0
mutable n = 1
while (n <= 400) {
    total += length(grow("x", n / 50 + 1))
    n += 1
}
println(total)
release = true
"#;
    let input = write_source("thr_safepoints", source);
    let output = temp_path("thr_safepoints", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &["--gc-stress", "--gc-log-format=json", "--gc-pause-samples"],
        &input,
        &output,
    );
    let _ = fs::remove_file(&input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = run_built(&output, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(&output);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    let stdout = String::from_utf8_lossy(&run.stdout);
    let mut lines: Vec<_> = stdout.lines().collect();
    lines.sort_unstable();
    assert_eq!(lines, ["2208", "child"]);
    let stats = json_gc_summary(stderr.lines().next().expect("summary"));
    assert!(stats["collections"] > 0, "{stats:?}");
    assert!(stats["global_stops"] >= stats["collections"], "{stats:?}");
    assert!(stats["safepoint_max_ns"] > 0, "{stats:?}");
    assert!(
        stats["safepoint_total_ns"] >= stats["safepoint_max_ns"],
        "{stats:?}"
    );
    assert!(
        stats["stopped_total_ns"] >= stats["stopped_max_ns"],
        "{stats:?}"
    );
    assert!(assert_pause_samples(&stderr) > 0);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_stdin_does_not_hold_up_a_collection() {
    use std::io::{BufRead, BufReader, Write};
    use std::process::Stdio;
    use std::sync::mpsc;
    use std::time::Duration;

    let source = write_source(
        "thr_stdin",
        r#"
def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + "x", n - 1)
mutable entered = false
thread(() => {
    entered = true
    println(length(StandardInput#all()))
})
while (!entered) { () }
sleep(100)
mutable total = 0
mutable n = 1
while (n <= 20) {
    total += length(grow("x", n))
    n += 1
}
println(total)
"#,
    );
    let binary = temp_path("thr_stdin", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(&["--gc=generational", "--gc-stress"], &source, &binary);
    let _ = fs::remove_file(&source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let mut child = Command::new(&binary)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("start compiled program");
    let stdout = BufReader::new(child.stdout.take().expect("stdout pipe"));
    let (tx, rx) = mpsc::channel();
    let reader = std::thread::spawn(move || {
        for line in stdout.lines() {
            if tx.send(line).is_err() {
                break;
            }
        }
    });
    let first = rx.recv_timeout(Duration::from_secs(10));
    if first.is_err() {
        child.kill().expect("stop timed-out child");
        child.wait().expect("reap timed-out child");
        reader.join().expect("finish reading stdout");
        let _ = fs::remove_file(&binary);
        panic!("collection did not finish while the stdin pipe was open");
    }
    child.stdin.take().unwrap().write_all(b"abc").unwrap();
    let second = rx.recv_timeout(Duration::from_secs(10));
    if second.is_err() {
        child.kill().expect("stop timed-out child");
    }
    let status = child.wait().unwrap();
    let _ = fs::remove_file(&binary);
    assert!(status.success());
    reader.join().unwrap();
    assert_eq!(first.unwrap().unwrap(), "230");
    assert_eq!(second.unwrap().unwrap(), "3");
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_integer_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output(
        "",
        "println(1000000000000000000 + long(writes))",
        false,
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_literal_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output("", "println(\"fill the pipe\")", false);
    assert_collection_completes_with_full_output("", "printlnError(\"fill the pipe\")", true);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_double_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output("mutable d = 0.5", "println(d + 1.0)", false);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_boolean_and_unit_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output("", "println(writes > 0)", false);
    assert_collection_completes_with_full_output("", "println(())", false);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_heap_string_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output(
        "val message = grow(\"managed\", 20)",
        "println(message)",
        false,
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_interpolated_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output("", "println(\"n=#{writes} done\")", false);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_collection_output_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output("", "println([1, 2, writes])", false);
    assert_collection_completes_with_full_output("", "println([1, 2, 3])", false);
    assert_collection_completes_with_full_output("", "println(%[\"a\": writes])", false);
    assert_collection_completes_with_full_output("", "println(record { x: writes; y: 2 })", false);
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn blocked_stderr_does_not_hold_up_a_collection() {
    assert_collection_completes_with_full_output(
        "val message = grow(\"managed\", 20)",
        "printlnError(message)",
        true,
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
fn assert_collection_completes_with_full_output(setup: &str, write: &str, fills_stderr: bool) {
    use std::io::{BufRead, BufReader, Read};
    use std::process::Stdio;
    use std::sync::mpsc;
    use std::time::Duration;

    let source = r#"
def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + "x", n - 1)
mutable writes = 0
mutable finished = false
thread(() => {
    SETUP
    while (!finished) {
        WRITE
        writes += 1
    }
    ()
})
while (writes == 0) { () }
mutable last = -1
while (writes != last) {
    last = writes
    sleep(100)
}
val answer = length(grow("x", 20 + (writes - last)))
assertResult(21)(answer)
finished = true
SIGNAL
"#;
    let source = source
        .replace("SETUP", setup)
        .replace("WRITE", write)
        .replace(
            "SIGNAL",
            if fills_stderr {
                "println(\"collected\")"
            } else {
                "printlnError(\"collected\")"
            },
        );
    let source = write_source("thr_output", &source);
    let binary = temp_path("thr_output", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(&["--gc-stress", "--gc-log-format=json"], &source, &binary);
    let _ = fs::remove_file(&source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let mut child = Command::new(&binary)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("start compiled program");
    let (tx, rx) = mpsc::channel();
    let signal: Box<dyn std::io::Read + Send> = if fills_stderr {
        Box::new(child.stdout.take().expect("stdout pipe"))
    } else {
        Box::new(child.stderr.take().expect("stderr pipe"))
    };
    let reader = std::thread::spawn(move || {
        let mut reader = BufReader::new(signal);
        let mut line = String::new();
        reader.read_line(&mut line).unwrap();
        tx.send(line).unwrap();
        let mut remainder = Vec::new();
        reader.read_to_end(&mut remainder).unwrap();
        remainder
    });
    // Generous: a slow runner may build and run several of these at once.
    let result = rx.recv_timeout(Duration::from_secs(60));
    if result.is_err() {
        child.kill().expect("stop timed-out child");
    }
    let output = child.wait_with_output().unwrap();
    let remainder = reader.join().unwrap();
    let _ = fs::remove_file(&binary);
    assert_eq!(
        result.expect("collection finished while the output pipe was full"),
        "collected\n"
    );
    assert!(output.status.success());
    let logs = if fills_stderr {
        &output.stderr
    } else {
        &remainder
    };
    let logs = String::from_utf8_lossy(logs);
    let summary = logs
        .lines()
        .find(|line| line.starts_with("{\"collector\""))
        .unwrap();
    assert!(json_gc_summary(summary)["collections"] >= 20, "{summary}");
}

#[cfg(any(target_os = "linux", all(target_os = "macos", target_arch = "aarch64")))]
#[test]
fn opening_a_fifo_by_a_managed_path_does_not_hold_up_a_collection() {
    use std::io::{BufRead, BufReader, Write};
    use std::os::unix::fs::OpenOptionsExt;
    use std::process::Stdio;
    use std::sync::mpsc;
    use std::time::{Duration, Instant};

    let fifo = temp_path("dynamic_open", "fifo");
    assert!(
        Command::new("mkfifo")
            .arg(&fifo)
            .status()
            .unwrap()
            .success()
    );
    let source = write_source(
        "dynamic_open",
        r#"
def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + "x", n - 1)
mutable entered = false
thread(() => {
    val path = head(CommandLine#args()) + ""
    entered = true
    val input = FileInput#all(path)
    println(length(input))
})
while (!entered) { () }
sleep(100)
assertResult(21)(length(grow("x", 20)))
printlnError("collected")
"#,
    );
    let binary = temp_path("dynamic_open", "bin");
    let built = build(&["--gc-stress"], &source, &binary);
    let _ = fs::remove_file(&source);
    if !built.status.success() {
        let _ = fs::remove_file(&fifo);
        panic!("{}", String::from_utf8_lossy(&built.stderr));
    }

    let mut child = Command::new(&binary)
        .arg(&fifo)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("start compiled program");
    let (tx, rx) = mpsc::channel();
    let stderr = child.stderr.take().expect("stderr pipe");
    let reader = std::thread::spawn(move || {
        let mut line = String::new();
        BufReader::new(stderr).read_line(&mut line).unwrap();
        tx.send(line).unwrap();
    });
    let line = rx.recv_timeout(Duration::from_secs(15));
    let feed = (|| -> std::io::Result<()> {
        if line.as_deref() != Ok("collected\n") {
            return Err(std::io::Error::other(
                "GC did not complete while open was blocked",
            ));
        }
        // ENXIO from nonblocking open means that the reader has not yet
        // reached its open. Keep the test bounded even if it never does.
        let nonblocking = if cfg!(target_os = "macos") { 4 } else { 0x800 };
        let deadline = Instant::now() + Duration::from_secs(3);
        loop {
            match fs::OpenOptions::new()
                .write(true)
                .custom_flags(nonblocking)
                .open(&fifo)
            {
                Ok(mut writer) => return writer.write_all(b"abc"),
                Err(error) if error.raw_os_error() == Some(6) && Instant::now() < deadline => {
                    std::thread::sleep(Duration::from_millis(10));
                }
                Err(error) => return Err(error),
            }
        }
    })();
    if feed.is_err() {
        let _ = child.kill();
    }
    let deadline = Instant::now() + Duration::from_secs(10);
    while child.try_wait().unwrap().is_none() {
        if Instant::now() >= deadline {
            child.kill().expect("stop timed-out child");
            break;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    reader.join().unwrap();
    let output = child.wait_with_output().unwrap();
    let _ = fs::remove_file(&fifo);
    let _ = fs::remove_file(&binary);
    feed.unwrap_or_else(|error| panic!("{error}: {line:?}"));
    assert!(output.status.success());
    assert_eq!(output.stdout, b"3\n");
}

#[cfg(target_os = "linux")]
mod linux {
    use super::*;

    #[cfg(target_arch = "x86_64")] // the only target with the option
    #[test]
    fn generational_huge_page_policy_reports_actual_backing() {
        const MAPPED_BYTES: u64 = 194 << 20;
        for mode in ["off", "try", "required"] {
            let run = build_and_run(
                "hugetlb",
                &[
                    "--gc=generational",
                    "--gc-log",
                    "--gc-stress",
                    &format!("--gc-large-pages={mode}"),
                ],
                GC_JSON_SOURCE,
            );
            let stderr = String::from_utf8_lossy(&run.stderr);
            if mode == "required" && !run.status.success() {
                assert_eq!(run.status.code(), Some(1), "{stderr}");
                assert!(run.stdout.is_empty());
                assert!(
                    stderr.contains("required Linux 2 MiB huge pages are unavailable"),
                    "{stderr}"
                );
                continue;
            }
            assert!(run.status.success(), "{stderr}");
            assert_eq!(run.stdout, b"37\n");
            let stats = gc_stats(&stderr);
            assert!(stats["collections"] > 0, "{stats:?}");
            match mode {
                "off" => assert_eq!(stats["hugetlb_bytes"], 0),
                "try" => assert!([0, MAPPED_BYTES].contains(&stats["hugetlb_bytes"])),
                "required" => assert_eq!(stats["hugetlb_bytes"], MAPPED_BYTES),
                _ => unreachable!(),
            }
        }
    }

    #[test]
    fn generational_can_pre_touch_heap_at_startup() {
        for (flags, touched) in [
            (&["--gc=generational", "--gc-log"][..], 0),
            (
                &["--gc=generational", "--gc-log", "--gc-pre-touch"],
                192 << 20,
            ),
        ] {
            let run = build_and_run("pre_touch", flags, "println(1)\n");
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{stderr}");
            assert_eq!(run.stdout, b"1\n");
            assert_eq!(gc_stats(&stderr)["pretouched_bytes"], touched);
        }
    }

    /// Build `source` with `flags`, run it, and return the executable's
    /// output. The build itself must succeed.
    pub(super) fn build_and_run(tag: &str, flags: &[&str], source: &str) -> Output {
        build_and_run_with_timeout(tag, flags, source, None)
    }

    pub(super) fn build_and_run_with_timeout(
        tag: &str,
        flags: &[&str],
        source: &str,
        timeout: Option<std::time::Duration>,
    ) -> Output {
        let source_path = write_source(tag, source);
        let output_path = temp_path(tag, "bin");
        let result = build(flags, &source_path, &output_path);
        let _ = fs::remove_file(&source_path);
        assert!(
            result.status.success(),
            "native build with {flags:?} should succeed\nstderr:\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let run = run_built(&output_path, &[], timeout);
        let _ = fs::remove_file(&output_path);
        run
    }

    #[test]
    fn generational_promotes_long_lived_data() {
        // A long-lived tree is promoted to Old and stays reachable while
        // Young churns through at least three collections, allowing for
        // an extra Young survival when the age cohorts fit. The large
        // string churn test exercises Full Old relocation separately.
        let source = |iterations: u32| {
            "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
                      def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
                      def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
                      def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
                      val keep = build(200)\n\
                      mutable i = 0\n\
                      mutable acc = 0\n\
                      while(i < ITERATIONS) {\n\
                        acc += length(describe(\"abcdefghij\", 20))\n\
                        i += 1\n\
                      }\n\
                      println(acc)\n\
                      println(total(keep))\n"
                .replace("ITERATIONS", &iterations.to_string())
        };
        let long = source(400_000);
        let expected = evaluate("old_eval", &long);
        let run = build_and_run("old", &["--gc=generational", "--gc-log"], &long);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let stats = gc_stats(&stderr);
        assert!(stats["collections"] >= 3, "stats: {stats:?}");
        assert!(stats["promoted_bytes"] > 0, "stats: {stats:?}");
        // Here every allocation collects.
        let short = source(20_000);
        let expected = evaluate("old_stress_eval", &short);
        let run = build_and_run(
            "old_stress",
            &["--gc=generational", "--gc-log", "--gc-stress"],
            &short,
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let stats = gc_stats(&stderr);
        assert!(stats["promoted_bytes"] > 0, "stats: {stats:?}");
    }

    #[test]
    fn generational_windows_build_matches_the_direct_run_when_runnable() {
        // PE shares the x86-64 emission; only the mapping leaf (VirtualAlloc)
        // and the write path (the Win64 shim) differ. The .exe runs where WSL
        // interop is available; elsewhere the build itself is the check.
        let source = "enum Option<a> { case Some(value: a); case None }\n\
                      def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
                      val o = Some(Some(\"hi\"))\n\
                      mutable i = 0\n\
                      mutable acc = 0\n\
                      while(i < 2000) {\n\
                        acc += length(describe(\"ab\", i / 60000 + 5))\n\
                        i += 1\n\
                      }\n\
                      println(acc)\n\
                      println(o match { case Some(Some(v)) => v; case _ => \"x\" })\n";
        let expected = evaluate("win_eval", source);
        let source_path = write_source("win", source);
        let output_path = temp_path("win", "exe");
        let result = build(
            &[
                "--target",
                "x86_64-pc-windows-msvc",
                "--gc=generational",
                "--gc-stress",
                "--gc-log-format=json",
            ],
            &source_path,
            &output_path,
        );
        let _ = fs::remove_file(&source_path);
        assert!(
            result.status.success(),
            "stderr:\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let bytes = fs::read(&output_path).expect("exe written");
        assert_eq!(&bytes[..2], b"MZ");
        if let Ok(run) = Command::new(&output_path).output()
            && run.status.success()
        {
            let stdout = String::from_utf8_lossy(&run.stdout).replace('\r', "");
            assert_eq!(stdout, expected);
            assert_json_gc_summary(&String::from_utf8_lossy(&run.stderr));
        }
        let _ = fs::remove_file(&output_path);
    }

    #[test]
    fn generational_emits_a_json_summary() {
        let run = build_and_run(
            "gc_log_json",
            &["--gc=generational", "--gc-log-format=json", "--gc-stress"],
            GC_JSON_SOURCE,
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"37\n");
        assert_json_gc_summary(&stderr);
    }

    #[test]
    fn generational_emits_each_global_stop_sample() {
        let run = build_and_run(
            "gc_pause_samples",
            &[
                "--gc=generational",
                "--gc-log-format=json",
                "--gc-pause-samples",
                "--gc-stress",
            ],
            GC_JSON_SOURCE,
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"37\n");
        assert_pause_samples(&stderr);
    }

    #[test]
    fn generational_verifies_without_enabling_output() {
        let run = build_and_run(
            "gc_verify_silent",
            &["--gc=generational", "--gc-stress", "--gc-verify"],
            GC_JSON_SOURCE,
        );
        assert!(
            run.status.success(),
            "{}",
            String::from_utf8_lossy(&run.stderr)
        );
        assert_eq!(run.stdout, b"37\n");
        assert!(run.stderr.is_empty());
    }

    #[test]
    fn generational_keeps_fields_of_a_record_larger_than_a_page() {
        use std::fmt::Write;

        const FIELDS: usize = 16_386;
        // Compare the same wide payload with and without a reference. Every
        // Long in the traced layout must be boxed, including the final one.
        const VALUE: &str = "9000000000000000000L, ";
        let mut source = String::from("enum Wide { case Big(");
        for i in 0..FIELDS - 1 {
            write!(source, "f{i}: Long, ").unwrap();
        }
        source.push_str("last: Long) }\nval x = Big(");
        source.push_str(&VALUE.repeat(FIELDS - 1));
        source.push_str(
            "9000000000000000099L)\n\
             def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + \"xxxxxxxxxxxxxxxx\", n - 1)\n\
             mutable i = 0\n\
             mutable total = 0\n\
             while (i < 120000) { total += length(grow(\"a\", i / 200000 + 8)); i += 1 }\n\
             println(total)\nprintln(x match { case Big(",
        );
        source.push_str(&"_, ".repeat(FIELDS - 1));
        source.push_str("last) => last })\n");
        for traced in [false, true] {
            let program = if traced {
                source
                    .replace("case Big(f0:", "case Big(label: String, f0:")
                    .replace("val x = Big(", "val x = Big(\"tag\", ")
                    .replace("case Big(_,", "case Big(_, _,")
            } else {
                source.clone()
            };
            let run = build_and_run(
                "wide_record",
                &["--gc=generational", "--gc-log", "--gc-verify"],
                &program,
            );
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{stderr}");
            assert_eq!(run.stdout, b"15480000\n9000000000000000099\n");
            let stats = gc_stats(&stderr);
            assert!(stats["old_objects"] > 0, "{stats:?}");
            assert_eq!(stats["old_published"], stats["old_objects"], "{stats:?}");
            if traced {
                assert!(stats["remset_flipped"] >= FIELDS as u64, "{stats:?}");
            } else {
                assert_eq!(stats["remset_flipped"], 0, "{stats:?}");
            }
            assert_eq!(stats["unmarked_copied"], 0, "{stats:?}");
        }
    }

    #[test]
    fn generational_enums_survive_evacuation() {
        // Records hold references (payload addresses) to boxes, strings and
        // nested records; stress evacuates before every allocation.
        let source = "enum Option<a> { case Some(value: a); case None }\n\
                      enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
                      def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
                      def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
                      val o = Some(Some(\"hi\"))\n\
                      println(o match { case Some(Some(v)) => v; case _ => \"x\" })\n\
                      println(total(build(50)))\n\
                      println(Some(Some(\"hi\")) == o)\n\
                      println(Some(Some(\"ho\")) == o)\n";
        let expected = evaluate("enum_eval", source);
        for flags in [
            &["--gc=generational"][..],
            &["--gc=generational", "--gc-stress"],
        ] {
            let run = build_and_run("enum", flags, source);
            assert!(
                run.status.success(),
                "{flags:?} stderr:\n{}",
                String::from_utf8_lossy(&run.stderr)
            );
            assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{flags:?}");
        }
    }

    /// The `--gc-log` line of a generational run, parsed into its fields.
    #[test]
    fn generational_startup_runs_and_reports_an_empty_heap() {
        let run = build_and_run(
            "startup",
            &["--gc=generational", "--gc-log"],
            "println(1 + 2)\n",
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), "3\n");
        let stats = gc_stats(&stderr);
        assert_eq!(stats["collections"], 0);
        assert_eq!(stats["objects"], stats["published"]);
    }

    /// Evaluator stdout for `source`, the oracle for native output.
    /// Heap strings cross function calls through the pointer ABI, so these
    /// programs allocate on the generational heap (asserted via --gc-log).
    const HEAP_STRING_PROGRAM: &str = "def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
         def ident(s: String): String = s\n\
         def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1)\n\
         def lastFour(s: String): String = substring(s, length(s) - 4, length(s))\n\
         def pick(s: String, i: Int): String = s.at(i)\n\
         println(describe(\"r\", 4))\n\
         println(length(describe(\"\u{3042}\u{3044}\u{3046}\", 2)))\n\
         println(lastFour(ident(\"abcdefTAIL\")))\n\
         println(pick(ident(\"xyz\"), 1))\n\
         println(churn(\"\", 2000))\n\
         println(ident(\"a\") == ident(\"a\"))\n\
         println(\"#{describe(\"i\", 2)}-#{length(ident(\"four\"))}\")\n";

    #[test]
    fn generational_heap_strings_match_the_direct_run_across_pages() {
        let expected = evaluate("heap_eval", HEAP_STRING_PROGRAM);
        let run = build_and_run(
            "heap",
            &["--gc=generational", "--gc-log"],
            HEAP_STRING_PROGRAM,
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let stats = gc_stats(&stderr);
        assert_eq!(stats["collections"], 0);
        // churn(2000) allocates ~4 MB, so allocation refilled across pages.
        assert!(stats["pages_used"] > 1, "stats: {stats:?}");
        assert!(stats["objects"] > 2000, "stats: {stats:?}");
        // Every object on the used pages carries the raw-bytes descriptor
        // and was published through the guarded initialization protocol.
        assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
        assert!(stats["allocated_bytes"] > 4_000_000, "stats: {stats:?}");
    }

    #[test]
    fn generational_reuses_frame_roots_in_long_loops() {
        // Each iteration roots a fresh heap string in a loop-body slot and
        // drops it at the end of the body; RESERVE never recycles a cell,
        // so without LIFO reuse this would exhaust the 65536-cell segment.
        // It also drives the root journal through many FLUSH drains. The
        // depth depends on `i` so the call cannot be folded at compile time.
        let source = "def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
                      mutable i = 0\n\
                      mutable total = 0\n\
                      while(i < 100000) {\n\
                        val t = describe(\"ab\", i / 50000 + 1)\n\
                        total += length(t)\n\
                        i += 1\n\
                      }\n\
                      println(total)\n";
        assert_eq!(evaluate("loop_eval", source), "350000\n");
        let run = build_and_run("loop", &["--gc=generational", "--gc-log"], source);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), "350000\n");
        let stats = gc_stats(&stderr);
        assert!(stats["objects"] >= 100_000, "stats: {stats:?}");
        assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
    }

    #[test]
    fn generational_collects_garbage_across_semispace_flips() {
        // Every iteration drops ~1 KB of heap strings, ~100 MB in total:
        // more than the 64 MiB heap, so this only finishes by evacuating
        // the live strings and recycling the dead pages.
        let source = "def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
                      mutable i = 0\n\
                      mutable total = 0\n\
                      while(i < 100000) {\n\
                        total += length(describe(\"abcdefghij\", i / 100000 + 20))\n\
                        i += 1\n\
                      }\n\
                      println(total)\n";
        let run = build_and_run("collect", &["--gc=generational", "--gc-log"], source);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), "3000000\n");
        let stats = gc_stats(&stderr);
        assert!(stats["collections"] >= 2, "stats: {stats:?}");
        assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
    }

    #[test]
    fn generational_survivors_beyond_a_semispace_overflow_into_old() {
        // Recursion keeps every intermediate string live (~36 MB), more
        // than one 32 MiB semispace. Each frame reads its string again
        // after the call returns: frame roots are relocated lazily, and one
        // that is popped before the scan reaches it is never copied, so the
        // strings must stay in use. A Young copy that finds the semispace
        // full is promoted, so this is no longer an out-of-memory error
        // (and it never depended on how fast the worker copied).
        let source = "def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
                      mutable k = 0\n\
                      while(k < 1) {\n\
                        println(churn(\"\", k + 6000))\n\
                        k += 1\n\
                      }\n";
        let legacy = build_and_run("overflow_legacy", &[], source);
        assert_eq!(String::from_utf8_lossy(&legacy.stdout), "12000\n");
        for flags in [
            &["--gc=generational", "--gc-log"][..],
            &["--gc=generational", "--gc-log", "--gc-stress"],
        ] {
            let run = build_and_run("overflow", flags, source);
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
            assert_eq!(String::from_utf8_lossy(&run.stdout), "12000\n");
            let stats = gc_stats(&stderr);
            assert!(stats["promoted_bytes"] > 0, "{flags:?}: {stats:?}");
            assert_eq!(stats["objects"], stats["published"], "{stats:?}");
        }
    }

    #[test]
    fn generational_full_collection_uses_young_and_old_destination_space() {
        // Keep all prefixes live and fill Old. The next flip uses the
        // capacity of both active generations. It comes only once its
        // marking is done, so the program goes on allocating until then,
        // while everything is still live.
        let source = "def garbage(s: String, n: Int): Int = if (n <= 0) 0 else garbage(s, n - 1 + length(s + \"c\") - length(s + \"d\"))\n\
                      def churn(s: String, n: Int): Int = if (n <= 0) length(s) + garbage(s, 2500) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
                      println(churn(\"\", 8900))\n";
        let run = build_and_run_with_timeout(
            "combined_headroom",
            &[
                "--gc=generational",
                "--gc-log",
                "--gc-assume-live-bytes=1048576",
            ],
            source,
            Some(std::time::Duration::from_secs(45)),
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"17800\n");
        let stats = gc_stats(&stderr);
        assert!(stats["full_promotion_bound"] > 0, "{stderr}");
        assert!(stats["full_survivor_bytes"] > 32 * 1024 * 1024, "{stderr}");
        assert_eq!(
            stats["assumption_last_full_live_bytes"], stats["full_survivor_bytes"],
            "{stderr}"
        );
        assert_eq!(
            stats["full_collections"], stats["full_promotion_bound"],
            "{stderr}"
        );
    }

    #[test]
    fn generational_live_data_beyond_old_is_an_honest_oom() {
        // About 144 MB of live strings exceed both active generations.
        // Relocation exhaustion: the strings are small, so they reach Old
        // by promotion, and the full collection that copies them past the
        // end of the Old half (its relocation reserve included) fails. The
        // 32 MiB heap reaches that point after a fraction of the work.
        let source = "def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
                      mutable k = 0\n\
                      while(k < 1) {\n\
                        println(churn(\"\", k + 12000))\n\
                        k += 1\n\
                      }\n";
        for flags in [
            &["--gc=generational"][..],
            &["--gc=generational", "--gc-hard-max=33554432"],
        ] {
            let run = build_and_run_with_timeout(
                "oom",
                flags,
                source,
                Some(std::time::Duration::from_secs(45)),
            );
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert_eq!(run.status.code(), Some(1), "{flags:?} stderr:\n{stderr}");
            assert!(run.stdout.is_empty(), "{flags:?}");
            assert!(
                stderr.contains(
                    "out of memory (--gc=generational live data exceeds an Old semispace)"
                ),
                "{flags:?} stderr:\n{stderr}"
            );
        }
    }

    #[test]
    fn generational_stress_collects_before_every_allocation() {
        let expected = evaluate("stress_eval", HEAP_STRING_PROGRAM);
        let run = build_and_run(
            "stress",
            &["--gc=generational", "--gc-stress", "--gc-log"],
            HEAP_STRING_PROGRAM,
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "stderr:\n{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let stats = gc_stats(&stderr);
        assert!(stats["collections"] > 2000, "stats: {stats:?}");
        assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
    }

    #[test]
    fn generational_allocates_strings_larger_than_a_page_in_old() {
        // 8 * 2^15 = 262144 bytes, larger than one 128 KiB Young page: a
        // raw-bytes object of that size is allocated in Old directly.
        let source = "def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + s, n - 1)\n\
                      mutable k = 0\n\
                      while(k < 1) {\n\
                        println(length(grow(\"abcdefgh\", k + 15)))\n\
                        k += 1\n\
                      }\n";
        for flags in [
            &["--gc=generational"][..],
            &["--gc=generational", "--gc-stress"],
        ] {
            let run = build_and_run("large", flags, source);
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
            assert_eq!(String::from_utf8_lossy(&run.stdout), "262144\n");
        }
    }

    #[test]
    fn generational_reclaims_old_during_large_string_churn() {
        // A 4 MiB string stays live while sixty 1 MiB temporaries are
        // allocated in Old alongside their intermediate results. The
        // allocator must recover space and preserve the live string.
        let source = "def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)\n\
                      val keep = dbl(\"0123456789abcdef\", 18)\n\
                      mutable i = 0\n\
                      mutable a = 0\n\
                      while (i < 60) {\n\
                        val s = dbl(\"abcdefgh\", 17) + \"x#{i}\"\n\
                        a = a + length(s) + length(keep)\n\
                        i = i + 1\n\
                      }\n\
                      println(a)\n\
                      println(keep == dbl(\"0123456789abcdef\", 18))\n";
        for flags in [
            &["--gc=generational", "--gc-log"][..],
            &["--gc=generational", "--gc-log", "--gc-stress"],
            &["--gc=generational", "--gc-log", "--gc-uncommit-delay-ms=0"],
        ] {
            let run = build_and_run("large_old", flags, source);
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
            assert_eq!(
                String::from_utf8_lossy(&run.stdout),
                "314572970\ntrue\n",
                "{flags:?}"
            );
            let stats = gc_stats(&stderr);
            assert!(stats["allocated_bytes"] > 64 * 1024 * 1024, "{stats:?}");
            assert!(
                stats["full_collections"] > 0 || stats["old_reused_allocations"] > 0,
                "{flags:?}: {stats:?}"
            );
            let discarded = stats["discarded_payload_bytes"];
            // Without a delay x86-64 gives pages back at once. Elsewhere the
            // same option leaves that to the collector's own thread.
            if cfg!(target_arch = "x86_64") && flags.contains(&"--gc-uncommit-delay-ms=0") {
                // Independent Old marks can reclaim the churn without
                // flipping a semispace. They report discarded pages
                // separately from relocation's discarded payload.
                let dead_old = stats["discarded_dead_old_bytes"];
                assert!(
                    discarded + dead_old >= 4096
                        && discarded.is_multiple_of(4096)
                        && dead_old.is_multiple_of(4096),
                    "{stats:?}"
                );
            } else {
                assert_eq!(discarded, 0, "{stats:?}");
            }
        }
    }

    #[test]
    fn generational_rejects_a_string_larger_than_old() {
        // 2 * 2^26 = 128 MiB cannot fit a 64 MiB Old half.
        let source = "def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)\n\
                      mutable k = 0\n\
                      while(k < 1) {\n\
                        println(length(dbl(\"ab\", k + 26)))\n\
                        k += 1\n\
                      }\n";
        let run = build_and_run("huge", &["--gc=generational"], source);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert_eq!(run.status.code(), Some(1), "stderr:\n{stderr}");
        assert!(stderr.contains("klassic gc: "), "stderr:\n{stderr}");
    }

    #[test]
    fn generational_prints_multi_chunk_heap_strings() {
        // Printing copies heap bytes out through a 4 KiB native buffer; an
        // 8 KiB+ string exercises several chunks per write, on both fds.
        let source = "def grow(s: String, n: Int): String = if (n <= 0) s else grow(s + s, n - 1)\n\
                      mutable k = 0\n\
                      while(k < 3) {\n\
                        println(grow(\"abcdefgh\", k + 9))\n\
                        printlnError(grow(\"E\", k))\n\
                        k += 1\n\
                      }\n";
        let expected = evaluate("print_eval", source);
        let run = build_and_run("print", &["--gc=generational"], source);
        assert!(run.status.success());
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        assert_eq!(String::from_utf8_lossy(&run.stderr), "E\nEE\nEEEE\n");
    }

    /// Timing lines are the only nondeterministic output in the corpus.
    fn normalize(output: &str) -> String {
        output
            .lines()
            .map(|line| {
                if line.starts_with("it took ") {
                    "it took <n> milli seconds"
                } else {
                    line
                }
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Differential test over `test-programs/`: every program the
    /// generational build accepts prints exactly what the evaluator prints.
    /// Programs with enums are declined with the M-G1 diagnostic (counted,
    /// not skipped silently); the file-I/O pair is left to
    /// `sample_programs.rs`, which serializes its side effects.
    #[test]
    fn generational_corpus_matches_the_direct_run() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("test-programs");
        let mut programs = fs::read_dir(&root)
            .expect("test-programs should exist")
            .map(|entry| entry.expect("dir entry").path())
            .filter(|path| path.extension().is_some_and(|ext| ext == "kl"))
            .filter(|path| {
                let name = path.file_name().unwrap().to_string_lossy();
                !name.starts_with("file-")
            })
            .collect::<Vec<_>>();
        programs.sort();
        let (mut compared, mut declined) = (0, 0);
        for program in &programs {
            let evaluated = Command::new(klassic_bin())
                .arg(program)
                .current_dir(&root)
                .output()
                .expect("klassic should run");
            let output_path = temp_path("corpus", "bin");
            let built = build(&["--gc=generational"], program, &output_path);
            if !built.status.success() {
                let stderr = String::from_utf8_lossy(&built.stderr);
                assert!(
                    stderr.contains("enums under --gc=generational")
                        || stderr.contains("not supported by the native compiler"),
                    "{} failed to build for an unexpected reason:\n{stderr}",
                    program.display()
                );
                declined += 1;
                continue;
            }
            let run = Command::new(&output_path)
                .current_dir(&root)
                .output()
                .expect("compiled binary should run");
            let _ = fs::remove_file(&output_path);
            assert_eq!(
                run.status.success(),
                evaluated.status.success(),
                "{}: exit status differs\nstderr:\n{}",
                program.display(),
                String::from_utf8_lossy(&run.stderr)
            );
            assert_eq!(
                normalize(&String::from_utf8_lossy(&run.stdout)),
                normalize(&String::from_utf8_lossy(&evaluated.stdout)),
                "{}: stdout differs",
                program.display()
            );
            compared += 1;
        }
        assert!(compared >= 50, "compared {compared}, declined {declined}");
    }

    /// A long-lived tree stays reachable (and is read) while each iteration
    /// builds and drops a fresh one, so a collection opens a relocation
    /// phase with a large to-space left to scan. Several collections happen:
    /// in a single one the program itself may copy everything first.
    const WORKER_PROGRAM: &str = "enum Tree { case Leaf(v: Int); case Node(l: Tree, r: Tree) }\n\
        def build(d: Int): Tree = if (d == 0) Leaf(1) else Node(build(d - 1), build(d - 1))\n\
        def sum(t: Tree): Int = t match { case Leaf(v) => v; case Node(l, r) => sum(l) + sum(r) }\n\
        val keep = build(15)\n\
        mutable i = 0\n\
        mutable total = 0\n\
        while (i < 1000) {\n\
          val t = build(11)\n\
          total += sum(t)\n\
          if (i / 50 * 50 == i) { total += sum(keep) }\n\
          i += 1\n\
        }\n\
        println(total)\n\
        println(sum(keep))\n";

    #[test]
    fn generational_worker_thread_relocates_concurrently() {
        // The worker reports the objects it scanned; the mutator keeps
        // allocating and reading the evacuated tree meanwhile. Each build
        // runs several times to shake out races between the two threads.
        // Under stress a fifth of the program collects often enough.
        let short = WORKER_PROGRAM.replace("i < 1000", "i < 200");
        for (program, flags) in [
            (WORKER_PROGRAM, &["--gc=generational", "--gc-log"][..]),
            (&short, &["--gc=generational", "--gc-log", "--gc-stress"]),
        ] {
            let expected = evaluate("worker_eval", program);
            let source_path = write_source("worker", program);
            let output_path = temp_path("worker", "bin");
            let result = build(flags, &source_path, &output_path);
            let _ = fs::remove_file(&source_path);
            assert!(
                result.status.success(),
                "stderr:\n{}",
                String::from_utf8_lossy(&result.stderr)
            );
            // Without stress a run has one collection. A worker that gets a
            // processor late finds nothing left to do in it, or helps only with
            // claimed pages, which `worker_scanned` does not count: so the runs
            // are taken together.
            let mut helped = 0;
            for _ in 0..5 {
                let run = Command::new(&output_path).output().expect("binary runs");
                let stderr = String::from_utf8_lossy(&run.stderr);
                assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
                assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{flags:?}");
                let stats = gc_stats(&stderr);
                assert!(stats["collections"] >= 1, "{flags:?} stats: {stats:?}");
                assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
                helped += stats["worker_scanned"] + stats["worker_copies"];
            }
            assert!(helped > 0, "{flags:?}: the worker had no part in five runs");
            let _ = fs::remove_file(&output_path);
        }
    }

    #[test]
    fn generational_worker_marks_concurrently_and_claims_copies_by_cas() {
        // Without stress the semispace fills far enough to start a mark
        // cycle (the worker traces while the mutator allocates), and the
        // relocation that follows copies through the CAS-claimed path: the
        // worker's copies land in its private to-space pages.
        let expected = evaluate("mark_eval", WORKER_PROGRAM);
        let source_path = write_source("mark", WORKER_PROGRAM);
        let output_path = temp_path("mark", "bin");
        let result = build(
            &["--gc=generational", "--gc-log"],
            &source_path,
            &output_path,
        );
        let _ = fs::remove_file(&source_path);
        assert!(
            result.status.success(),
            "stderr:\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let (mut lost, mut copies) = (0, 0);
        for _ in 0..5 {
            let run = Command::new(&output_path).output().expect("binary runs");
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "stderr:\n{stderr}");
            assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
            let stats = gc_stats(&stderr);
            assert!(stats["mark_cycles"] >= 1, "stats: {stats:?}");
            // The Old lane marks only Old objects; this program's data is
            // Young, so the concurrent trace shows up as the Young boundary
            // walk the Old mark runs over the snapshot's Young pages.
            assert!(
                stats["marked"] + stats["old_boundary_objects"] > 0,
                "stats: {stats:?}"
            );
            // Relocation after a complete mark never meets an unmarked object.
            assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
            copies += stats["worker_copies"];
            assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
            lost += stats["worker_lost"] + stats["mutator_lost"];
        }
        // The worker may come late to the one collection of a run, not to five.
        assert!(copies > 0, "the worker copied nothing in five runs");
        // Lost claim races depend on scheduling; they are reported, not required.
        eprintln!("lost copy races over 5 runs: {lost}");
        let _ = fs::remove_file(&output_path);
    }

    #[test]
    fn generational_builds_an_int_program() {
        let run = build_and_run(
            "int",
            &["--gc=generational"],
            "def fib(n: Int): Int = if(n < 2) n else fib(n - 1) + fib(n - 2)\nprintln(fib(20))\n",
        );
        assert!(
            run.status.success(),
            "stderr:\n{}",
            String::from_utf8_lossy(&run.stderr)
        );
        assert_eq!(String::from_utf8_lossy(&run.stdout), "6765\n");
    }
}

#[path = "gc_generational/aarch64_macho.rs"]
mod aarch64_macho;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/young_copy.rs"]
mod young_copy;

#[cfg(target_os = "linux")]
#[path = "gc_generational/remset_log.rs"]
mod remset_log;

#[cfg(target_os = "linux")]
#[path = "gc_generational/pauses.rs"]
mod pauses;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/races.rs"]
mod races;

#[cfg(target_os = "linux")]
#[path = "gc_generational/threads.rs"]
mod threads;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/old_lane.rs"]
mod old_lane;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/epochs.rs"]
mod epochs;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/heap_geometry.rs"]
mod heap_geometry;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/heap_bounds.rs"]
mod heap_bounds;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/reserve.rs"]
mod reserve;

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[path = "gc_generational/free_runs.rs"]
mod free_runs;
