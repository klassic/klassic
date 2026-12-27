//! `--gc=generational` on the direct AArch64 Mach-O backend. On an arm64
//! macOS host (the CI runner) the image is executed directly; elsewhere it
//! runs through `tools/run-macho-aarch64.py` (a unicorn emulator) so the
//! Linux development host can diff the binary against the evaluator. When
//! no Python with `unicorn` is found there, the tests only check that the
//! build succeeds and say so on stderr.
use super::*;

#[test]
fn aarch64_oversized_frame_with_a_root_reports_a_diagnostic() {
    use std::fmt::Write;

    let mut source = String::from("def wide(x: Int): String = {\n");
    for index in 0..4100 {
        writeln!(source, "val a{index} = x + {index}").unwrap();
    }
    source.push_str("val text = \"root #{a4099}\"\ntext\n}\nprintln(wide(1))\n");
    let stderr = build_failure_stderr(
        "arm_gc_frame_limit",
        &["--target", "aarch64-apple-darwin", "--gc-verify"],
        &source,
    );
    assert!(stderr.contains("this many local variables"), "{stderr}");
}

#[test]
fn aarch64_generational_emits_a_json_summary() {
    let Some(run) = build_and_emulate(
        "arm_gc_log_json",
        &[
            "--gc=generational",
            "--gc-log-format=json",
            "--gc-stress",
            "--gc-verify",
            "--gc-pause-samples",
        ],
        GC_JSON_SOURCE,
    ) else {
        return;
    };
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"37\n");
    assert_pause_samples(&stderr);
    assert_cycle_events(&stderr);
}

#[test]
fn aarch64_recursive_parameters_are_scanned_outside_the_pause() {
    let definitions = r#"
enum Wrapped { case Text(bytes: String) }
def sizeOf(w: Wrapped): Int = w match { case Text(bytes) => length(bytes) }
def descend(w: Wrapped, depth: Int): Int =
  if (depth == 0) {
    val extra = Text("def")
    sizeOf(w) + sizeOf(extra)
  } else 1 + descend(w, depth - 1)
"#;
    for (tag, body) in [
        ("parameters", "println(descend(Text(\"abc\"), 128))"),
        (
            "captured_parameters",
            r#"
def spawn(w: Wrapped): Unit = thread(() => { sleep(10); println(descend(w, 128)) })
spawn(Text("abc"))
"#,
        ),
    ] {
        let Some(run) = build_and_emulate(
            tag,
            &["--gc-stress", "--gc-verify", "--gc-log-format=json"],
            &format!("{definitions}\n{body}"),
        ) else {
            return;
        };
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{tag}: {stderr}");
        assert_eq!(run.stdout, b"134\n", "{tag}");
        let stats = json_gc_summary(&stderr);
        assert_eq!(
            stats.get("shadow_roots_visited").copied(),
            Some(0),
            "{tag}: every root is a RootCell, {stats:?}"
        );
    }
}

#[test]
fn aarch64_recursive_locals_and_child_captures_use_root_cells() {
    let definitions = r#"
enum Wrapped { case Text(bytes: String) }
def sizeOf(w: Wrapped): Int = w match { case Text(bytes) => length(bytes) }
def descend(w: Wrapped, depth: Int): Int =
  if (depth == 0) {
    val extra = Text("def")
    sizeOf(w) + sizeOf(extra)
  } else {
    val held = w
    val below = descend(w, depth - 1)
    below + sizeOf(held)
  }
"#;
    for (tag, body, expected) in [
        ("locals", "println(descend(Text(\"abc\"), 128))", "390\n"),
        (
            "captured_locals",
            r#"
def spawn(w: Wrapped): Unit = {
  mutable owned = w
  mutable ready = false
  val fixed = Text("real")
  thread(() => {
    while (!ready) { sleep(1) }
    println(descend(owned, 128) + sizeOf(fixed))
  })
  owned = Text("xy")
  ready = true
}
spawn(Text("abc"))
"#,
            "265\n",
        ),
    ] {
        let Some(run) = build_and_emulate(
            tag,
            &["--gc-stress", "--gc-verify", "--gc-log-format=json"],
            &format!("{definitions}\n{body}"),
        ) else {
            return;
        };
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{tag}: {stderr}");
        assert_eq!(run.stdout, expected.as_bytes(), "{tag}");
        let stats = json_gc_summary(&stderr);
        assert_eq!(stats["shadow_roots_visited"], 0, "{tag}: {stats:?}");
    }
}

#[test]
fn aarch64_control_flow_preserves_binding_root_lifetimes() {
    let source = r#"
enum Wrapped { case Text(bytes: String) }
def sizeOf(w: Wrapped): Int = w match { case Text(bytes) => length(bytes) }
def branch(take: Bool): Int = {
  val kept = Text("keep")
  if (take cleanup val condition = Text("cond")) val optional = Text("skip")
  sizeOf(kept) + sizeOf(condition)
}
def repeat(): Int = {
  mutable steps = 0
  while ({ steps += 1; steps <= 50 }) val last = Text("live")
  sizeOf(last)
}
def repeatCleanup(): Int = {
  mutable steps = 0
  while ({ steps += 1; steps <= 50 } cleanup val last = Text("live")) {}
  sizeOf(last)
}
def expressionBranch(take: Bool): Int = {
  val length = if (take) (4 cleanup val optional = Text("skip")) else 3
  length
}
def shortCircuit(take: Bool): Bool = {
  val answer = take && (true cleanup val optional = Text("skip"))
  answer
}
def lambdaArgument(): Int = {
  val identity = (n: Int) => n
  if (identity((1 cleanup val retained = Text("test"))) == 1) val other = Text("new")
  sizeOf(retained) + sizeOf(other)
}
def mapDefault(key: String): Int = {
  val entries = Map#put(Map#empty(), "present", 9)
  val value = Map#getOrElse(entries, key, (0 cleanup val optional = Text("skip")))
  value
}
def make(s: String) = (i: Int) => length(s) + i
def returnedLambda(take: Bool): Int = {
  val value = if (take) (1 cleanup val add = make("fun")) else 0
  value
}
def useReturnedLambda(): Int = {
  val add = make("fun")
  val extra = Text("extra")
  add(sizeOf(extra))
}
println(branch(false))
println(branch(true))
println(repeat())
println(repeatCleanup())
println(expressionBranch(false))
println(expressionBranch(true))
println(shortCircuit(false))
println(shortCircuit(true))
println(lambdaArgument())
println(mapDefault("present"))
println(mapDefault("absent"))
println(returnedLambda(false))
println(returnedLambda(true))
println(useReturnedLambda())
"#;
    let Some(run) = build_and_emulate(
        "control_flow_roots",
        &["--gc-stress", "--gc-verify"],
        source,
    ) else {
        return;
    };
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(
        run.stdout,
        b"8\n8\n4\n4\n3\n4\nfalse\ntrue\n7\n9\n0\n0\n1\n8\n"
    );
}

#[test]
fn aarch64_inline_arguments_stay_live_during_later_argument_evaluation() {
    let source = r#"
enum Wrapped { case Text(bytes: String) }
def sizeOf(w: Wrapped): Int = w match { case Text(bytes) => length(bytes) }
val remember = (s: String) => Text(s)
val churn = () => {
  val discarded = Text("overwritten")
  sizeOf(discarded) > 0
}
val combine = (first: Wrapped, alive: Bool) => if (alive) sizeOf(first) else 0
println(combine(remember("abc"), churn()))
"#;
    let Some(run) = build_and_emulate(
        "inline_argument_roots",
        &["--gc-stress", "--gc-verify"],
        source,
    ) else {
        return;
    };
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(run.stdout, b"3\n");
}

/// Every frame of a `depth`-deep recursion holds rooted temporaries across
/// the recursive call -- a match scrutinee and its binding, a `foreach`
/// cursor and element -- while the innermost frame allocates.
fn deep_temporaries_program(depth: u64, rounds: u64) -> String {
    format!(
        r#"enum Wrapped {{ case Text(bytes: String) }}
def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + "x", n - 1)
def churn(rounds: Int): Int = {{
  mutable i = 0
  mutable acc = 0
  while(i < rounds) {{
    acc += length(describe("abcdefghij", 20))
    i += 1
  }}
  acc
}}
def deep(n: Int, w: Wrapped): Int = w match {{
  case Text(bytes) =>
    if (n <= 0) churn({rounds}) + length(bytes) else {{
      mutable total = 0
      foreach(item in [bytes]) {{
        total += deep(n - 1, Text("t")) + length(item)
      }}
      total
    }}
}}
println(deep({depth}, Text("t")))
"#
    )
}

/// Step 4.1: the temporaries of a deep recursion are RootCells, so they
/// survive a collection at every allocation (checked by `--gc-verify`)
/// without any pause walking a shadow stack.
#[test]
fn aarch64_deep_recursion_temporaries_are_root_cells() {
    let source = deep_temporaries_program(500, 20);
    // The x86_64 backend does not build this program, so the expected
    // output is fixed rather than taken from a host run.
    let expected = "1101\n";
    let Some(run) = build_and_emulate(
        "a64_deep_temps",
        &["--gc-stress", "--gc-verify", "--gc-log-format=json"],
        &source,
    ) else {
        return;
    };
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
    let stats = json_gc_summary(&stderr);
    assert!(stats["collections"] > 0, "{stats:?}");
    assert_eq!(stats["shadow_roots_visited"], 0, "{stats:?}");
}

/// Step 4.1 (G08): the longest pause does not grow with the stack. The
/// same program at recursion depth 100 and 5000 (two rooted temporaries per
/// frame) pauses at most twice as long, plus a fixed allowance for clock
/// granularity. The 32 MiB hard max shrinks Young to 4 MiB, so the churn at
/// the bottom of the recursion (about 48 MiB) collects many times while the
/// whole stack is live. Wall-clock pauses need the real hardware, so this
/// runs on arm64 macOS only.
#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
#[test]
fn aarch64_deep_recursion_pause_is_independent_of_depth() {
    /// Absorbs timer granularity when both pauses are a few microseconds.
    const SLACK_NS: u64 = 100_000;
    let max_global_stop = |depth: u64| -> u64 {
        let source = deep_temporaries_program(depth, 20_000);
        // The quietest of three runs: scheduler noise only ever adds time.
        (0..3)
            .map(|round| {
                let run = build_and_emulate(
                    &format!("a64_pause_depth_{depth}_{round}"),
                    &["--gc-hard-max=33554432", "--gc-log-format=json"],
                    &source,
                )
                .expect("arm64 macOS runs the image natively");
                let stderr = String::from_utf8_lossy(&run.stderr);
                assert!(run.status.success(), "{stderr}");
                assert_eq!(
                    String::from_utf8_lossy(&run.stdout),
                    format!("{}\n", 20_000 * 30 + 1 + depth)
                );
                let stats = json_gc_summary(&stderr);
                assert!(stats["collections"] >= 3, "{stats:?}");
                assert_eq!(stats["shadow_roots_visited"], 0, "{stats:?}");
                // max_pause_ns also includes GC worker quanta while
                // mutators run. Measure the stopped interval here.
                assert!(stats["global_stops"] > 0, "{stats:?}");
                assert!(stats["stopped_max_ns"] > 0, "{stats:?}");
                eprintln!(
                    "depth={depth} round={round} stopped={} relocate={} finish={} mark_start={} mark_finish={} early_flips={} full_flips={}",
                    stats["stopped_max_ns"],
                    stats["max_relocate_ns"],
                    stats["max_finish_ns"],
                    stats["max_mark_start_ns"],
                    stats["max_mark_finish_ns"],
                    stats["young_early_collections"],
                    stats["full_collections"],
                );
                stats["stopped_max_ns"]
            })
            .min()
            .expect("three runs")
    };
    let shallow = max_global_stop(100);
    let deep = max_global_stop(5000);
    assert!(
        deep <= 2 * shallow + SLACK_NS,
        "max global stop at depth 5000 ({deep} ns) vs depth 100 ({shallow} ns)"
    );
}

/// A Python interpreter that can import `unicorn`: `$KLASSIC_UNICORN_PYTHON`,
/// then `python3`, then any pyenv-installed `python3`.
fn emulator_python() -> Option<PathBuf> {
    let mut candidates: Vec<PathBuf> = std::env::var_os("KLASSIC_UNICORN_PYTHON")
        .map(PathBuf::from)
        .into_iter()
        .collect();
    candidates.push(PathBuf::from("python3"));
    if let Some(home) = std::env::var_os("HOME") {
        let versions = PathBuf::from(home).join(".pyenv/versions");
        if let Ok(entries) = fs::read_dir(versions) {
            let mut found: Vec<PathBuf> = entries
                .filter_map(|entry| entry.ok())
                .map(|entry| entry.path().join("bin/python3"))
                .collect();
            found.sort();
            candidates.extend(found);
        }
    }
    candidates.into_iter().find(|python| {
        Command::new(python)
            .args(["-c", "import unicorn"])
            .output()
            .is_ok_and(|output| output.status.success())
    })
}

/// Build `source` for aarch64-apple-darwin with `flags` and run it, on the
/// host when it is arm64 macOS and in the emulator otherwise; `None` when
/// neither is available.
fn build_and_emulate(tag: &str, flags: &[&str], source: &str) -> Option<Output> {
    let source_path = write_source(tag, source);
    let output_path = temp_path(tag, "macho");
    let mut all = vec!["--target", "aarch64-apple-darwin"];
    all.extend_from_slice(flags);
    let result = build(&all, &source_path, &output_path);
    let _ = fs::remove_file(&source_path);
    assert!(
        result.status.success(),
        "aarch64 build with {flags:?} should succeed\nstderr:\n{}",
        String::from_utf8_lossy(&result.stderr)
    );
    if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        // arm64 hardware: run the image itself.
        let run = Command::new(&output_path)
            .output()
            .expect("the Mach-O image should run");
        let _ = fs::remove_file(&output_path);
        return Some(run);
    }
    let Some(python) = emulator_python() else {
        let _ = fs::remove_file(&output_path);
        eprintln!("note: no Python with unicorn; {tag} was built but not executed");
        return None;
    };
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tools/run-macho-aarch64.py");
    let run = Command::new(python)
        .arg(script)
        .arg(&output_path)
        .output()
        .expect("emulator should run");
    let _ = fs::remove_file(&output_path);
    Some(run)
}

/// Heap strings, enums (incl. a nested generic), a long-lived tree, deep
/// recursion and a garbage-heavy loop.
const PROGRAM: &str = "enum Option<a> { case Some(value: a); case None }\n\
enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
def depth(n: Int): Int = if (n <= 0) 0 else 1 + depth(n - 1)\n\
val keep = build(200)\n\
val o = Some(Some(\"hi\"))\n\
mutable i = 0\n\
mutable acc = 0\n\
while(i < 3000) {\n\
  acc += length(describe(\"abcdefghij\", 20))\n\
  i += 1\n\
}\n\
println(acc)\n\
println(total(keep))\n\
println(o match { case Some(Some(v)) => v; case _ => \"x\" })\n\
println(describe(\"k\", 3))\n\
println(depth(5000))\n";

#[test]
fn aarch64_generational_matches_the_direct_run() {
    let expected = evaluate("a64_eval", PROGRAM);
    let Some(run) = build_and_emulate("a64", &["--gc=generational", "--gc-log"], PROGRAM) else {
        return;
    };
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "stderr:\n{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
    let stats = gc_stats(&stderr);
    assert!(stats["objects"] > 0, "stats: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
    if !cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        assert_eq!(stats["worker_scanned"], 0, "stats: {stats:?}");
    }
}

#[test]
fn aarch64_string_copies_handle_unaligned_slices_and_short_tails() {
    let source = r#"
def combine(a: String, b: String): String = a + b
def slice(s: String, start: Int, end: Int): String = substring(s, start, end)
val text = combine("ABCDEFGHI", "jklmnopq")
println(text)
println(slice(text, 1, 9))
println(slice(text, 1, 17))
println(slice(text, 2, 17))
println(slice(text, 3, 3))
println(combine("x", slice(text, 6, 14)))
"#;
    let expected = evaluate("a64_copy_eval", source);
    let Some(run) = build_and_emulate("a64_copy", &["--gc-stress", "--gc-verify"], source) else {
        return;
    };
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(run.stdout, expected.as_bytes());
}

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
#[test]
fn aarch64_generational_worker_relocates_while_the_mutator_sleeps() {
    let source = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
                  def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
                  def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
                  val keep = build(200)\n\
                  sleep(30)\n\
                  println(total(keep))\n";
    let flags = ["--gc=generational", "--gc-log", "--gc-stress"];
    let run = build_and_emulate("a64_worker", &flags, source).expect("native execution");
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "stderr:\n{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), "20101\n");
    assert!(gc_stats(&stderr)["worker_scanned"] > 0, "stderr:\n{stderr}");
}

#[test]
fn aarch64_generational_survives_stress_collections() {
    let expected = evaluate("a64s_eval", PROGRAM);
    let flags = ["--gc=generational", "--gc-log", "--gc-stress"];
    let Some(run) = build_and_emulate("a64s", &flags, PROGRAM) else {
        return;
    };
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "stderr:\n{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
    // A collection before every allocation, and the long-lived tree is
    // promoted to Old.
    let stats = gc_stats(&stderr);
    assert!(stats["collections"] > 1000, "stats: {stats:?}");
    assert!(stats["promoted_bytes"] > 0, "stats: {stats:?}");
    assert!(
        stats["min_pause_ns"] <= stats["max_pause_ns"],
        "stats: {stats:?}"
    );
}

#[test]
fn aarch64_captured_mutable_boxes_survive_relocation() {
    let source = "
        record Item { n: Int }
        mutable count = 2
        mutable current = Item { n = 3 }
        mutable ready = false
        mutable done = false
        thread(() => {
          while (!ready) { sleep(1) }
          count += 1
          current = Item { n = current.n + count }
          println(current.n)
          done = true
        })
        count = 10
        current = Item { n = 20 }
        ready = true
        while (!done) { sleep(1) }
    ";
    let flags = ["--gc=generational", "--gc-stress", "--gc-verify"];
    let Some(run) = build_and_emulate("a64_mutable_captures", &flags, source) else {
        return;
    };
    assert!(
        run.status.success(),
        "{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(run.stdout, b"31\n");
}

#[test]
fn aarch64_safepoints_use_native_park_and_broadcast() {
    let source = write_source("a64_safepoint_wait", "thread(() => { println(1) })");
    let image = temp_path("a64_safepoint_wait", "macho");
    let built = build(
        &["--target", "aarch64-apple-darwin", "--gc=generational"],
        &source,
        &image,
    );
    let _ = fs::remove_file(source);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let bytes = fs::read(&image).expect("read Mach-O imports");
    let _ = fs::remove_file(image);
    for name in [
        b"_pthread_cond_wait\0".as_slice(),
        b"_pthread_cond_broadcast\0",
    ] {
        assert!(
            bytes.windows(name.len()).any(|window| window == name),
            "missing import {}",
            String::from_utf8_lossy(name)
        );
    }
}

#[test]
fn aarch64_generational_can_pre_touch_heap_at_startup() {
    let flags = ["--gc=generational", "--gc-log", "--gc-pre-touch"];
    let Some(run) = build_and_emulate("a64_pre_touch", &flags, "println(1)\n") else {
        return;
    };
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"1\n");
    let stats = gc_stats(&stderr);
    assert_eq!(stats["pretouched_bytes"], 192 << 20);
    if cfg!(all(target_os = "macos", target_arch = "aarch64"))
        && std::thread::available_parallelism().is_ok_and(|cpus| cpus.get() >= 4)
    {
        assert_eq!(stats["scanner_started"], 1, "{stderr}");
    }
    if cfg!(all(target_os = "macos", target_arch = "aarch64"))
        && std::thread::available_parallelism().is_ok_and(|cpus| cpus.get() >= 5)
    {
        assert_eq!(stats["mark_extra_started"], 1, "{stderr}");
    }
    assert_eq!(stats["min_pause_ns"], 0);
    assert_eq!(stats["unmarked_copied"], 0);
    assert_eq!(stats["remset_flips"], 0);
}

#[test]
fn aarch64_generational_stress_roots_print_cursors_and_paths() {
    // Printing a nested list allocates each inner list's text while the
    // outer cursor waits (it must be a root under a moving collection), and
    // FileInput#all reads through a native mapping rather than a 1 MiB heap
    // buffer, which would exceed a generational page.
    let source = "val grid = [[1 2 3] [4 5 6]]\n\
                  println(grid)\n\
                  val text = FileInput#all(\"Cargo.toml\")\n\
                  println(length(text) > 0)\n";
    let expected = evaluate("a64r_eval", source);
    let flags = ["--gc=generational", "--gc-stress"];
    let Some(run) = build_and_emulate("a64r", &flags, source) else {
        return;
    };
    assert!(
        run.status.success(),
        "stderr:\n{}",
        String::from_utf8_lossy(&run.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
}

/// Step 3.1: the Mach-O image sizes its heap from `--gc-hard-max` like the
/// x86-64 targets (`heap_geometry.rs`): the smallest heap and one whose Old
/// halves are not a power of two still match the evaluator under
/// verification.
#[test]
fn aarch64_generational_honors_the_hard_max() {
    let expected = evaluate("a64_hard_max_eval", PROGRAM);
    for hard_max in ["--gc-hard-max=33554432", "--gc-hard-max=268435456"] {
        let Some(run) = build_and_emulate(
            "a64_hard_max",
            &["--gc=generational", "--gc-verify", hard_max],
            PROGRAM,
        ) else {
            return;
        };
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{hard_max}: {stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{hard_max}");
    }
}
