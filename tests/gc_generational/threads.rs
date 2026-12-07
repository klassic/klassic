//! Mutator threads under `--gc=generational` (Linux x86-64): `thread(...)`
//! starts a real OS thread with its own machine stack and RootCells, one
//! mutator running managed code at a time (`production/threads.rs`).
//!
//! The programs order their output with `sleep`s whose gaps (150 ms and
//! more) are far wider than anything the threads compute in between, so
//! the evaluator -- whose threads run in parallel -- and the native binary
//! print the same lines in the same order.
use super::linux_x86_64::build_and_run;
use super::*;

const MODES: [&[&str]; 3] = [
    &["--gc=generational"],
    &["--gc=generational", "--gc-stress"],
    &["--gc=generational", "--gc-log"],
];

/// The evaluator's output, which every generational mode must reproduce.
fn matches_evaluator(tag: &str, source: &str) -> String {
    let expected = evaluate(tag, source);
    for flags in MODES {
        let run = build_and_run(tag, flags, source);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
        assert_eq!(
            String::from_utf8_lossy(&run.stdout),
            expected,
            "{flags:?} differs from the evaluator"
        );
    }
    expected
}

#[test]
fn a_thread_runs_while_the_main_program_sleeps() {
    // With queued threads the body would run after the last line.
    let source = "thread(() => {\n\
                    println(\"thread\")\n\
                  })\n\
                  sleep(300)\n\
                  println(\"main\")\n";
    assert_eq!(matches_evaluator("thr_runs", source), "thread\nmain\n");
}

#[test]
fn captured_mutable_variables_are_shared_both_ways() {
    // Scalars and heap values, written on both sides; the main program must
    // not fold what it knew about `c` before the thread started.
    let source = "mutable c = 1\n\
                  mutable label = \"m\"\n\
                  thread(() => {\n\
                    c = c + 10\n\
                    label = label + \"+t\"\n\
                    println(\"thread #{c} \" + label)\n\
                    sleep(400)\n\
                    println(\"thread again #{c} \" + label)\n\
                  })\n\
                  sleep(200)\n\
                  println(\"main sees #{c} \" + label)\n\
                  val d = c + 100\n\
                  c = d\n\
                  label = label + \"+m\"\n\
                  sleep(400)\n\
                  println(\"main end #{c} \" + label)\n";
    assert_eq!(
        matches_evaluator("thr_shared", source),
        "thread 11 m+t\nmain sees 11 m+t\nthread again 111 m+t+m\nmain end 111 m+t+m\n"
    );
}

#[test]
fn nested_threads_share_along_the_chain_of_spawners() {
    // `a` and `s` belong to the main program, `b` to the outer thread; the
    // inner thread shares all three, and keeps `b` after the outer thread
    // (which wrote it last) has ended. The sleeps are 400 ms apart: 150 ms
    // was overtaken when the whole suite ran on a busy host.
    let source = "mutable a = 1\n\
                  mutable s = \"m\"\n\
                  thread(() => {\n\
                    mutable b = 10\n\
                    thread(() => {\n\
                      sleep(400)\n\
                      a += 100\n\
                      b += 1000\n\
                      s = s + \"+inner\"\n\
                      println(\"inner #{a} #{b} \" + s)\n\
                      sleep(1600)\n\
                      println(\"inner late #{a} #{b} \" + s)\n\
                    })\n\
                    a += 2\n\
                    s = s + \"+outer\"\n\
                    sleep(800)\n\
                    println(\"outer #{a} #{b} \" + s)\n\
                    b += 5\n\
                    a += 3\n\
                  })\n\
                  sleep(1200)\n\
                  println(\"main #{a} \" + s)\n\
                  a += 10000\n\
                  s = s + \"+main\"\n\
                  sleep(1600)\n\
                  println(\"main end #{a} \" + s)\n";
    assert_eq!(
        matches_evaluator("thr_nested", source),
        "inner 103 1010 m+outer+inner\n\
         outer 103 1010 m+outer+inner\n\
         main 106 m+outer+inner\n\
         inner late 10106 1015 m+outer+inner+main\n\
         main end 10106 m+outer+inner+main\n"
    );
}

#[test]
fn a_thread_outlives_the_function_frame_that_started_it() {
    // The thread takes the frame's last values with it when `start`
    // returns; later calls reuse the same stack without disturbing it,
    // from the main program and from another thread alike.
    let source = "def start(tag: String): Unit = {\n\
                    mutable n = 0\n\
                    mutable label = tag\n\
                    thread(() => {\n\
                      sleep(200)\n\
                      n += 1\n\
                      println(label + \" thread #{n}\")\n\
                    })\n\
                    n += 50\n\
                    label = label + \"!\"\n\
                  }\n\
                  def filler(k: Int): Int = if (k <= 0) 0 else k + filler(k - 1)\n\
                  start(\"a\")\n\
                  println(\"filler #{filler(300)}\")\n\
                  sleep(500)\n\
                  thread(() => { start(\"b\"); sleep(450); start(\"c\") })\n\
                  sleep(1200)\n\
                  println(\"end\")\n";
    assert_eq!(
        matches_evaluator("thr_frame", source),
        "filler 45150\na! thread 51\nb! thread 51\nc! thread 51\nend\n"
    );
}

#[test]
fn a_thread_started_in_a_block_keeps_the_block_variables() {
    let source = "mutable total = 0\n\
                  {\n\
                    mutable n = 5\n\
                    val tag = \"blk\" + \"!\"\n\
                    thread(() => { sleep(200); n += 1; total += n; println(tag + \" #{n}\") })\n\
                    n += 10\n\
                  }\n\
                  val other = 99\n\
                  val name = \"other\" + \"?\"\n\
                  sleep(500)\n\
                  println(\"#{other} \" + name + \" #{total}\")\n";
    assert_eq!(
        matches_evaluator("thr_block", source),
        "blk! 16\n99 other? 16\n"
    );
}

/// Six threads (three levels of spawning) and the main program all build
/// trees and strings; every thread writes only its own result, so the
/// output does not depend on how they interleave.
fn allocating_threads(scale: u64) -> String {
    format!(
        "enum Tree {{ case Leaf(v: Int); case Branch(l: Tree, r: Tree) }}\n\
         def total(t: Tree): Int = t match {{ case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }}\n\
         def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
         def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
         def work(seed: Int, rounds: Int): Int = {{\n\
           mutable i = 0\n\
           mutable acc = 0\n\
           mutable keep = build(seed)\n\
           while(i < rounds) {{\n\
             acc += length(describe(\"ab\", (i + seed) - ((i + seed) / 7) * 7 + 3))\n\
             if (i - (i / 50) * 50 == 0) {{ keep = Branch(keep, build(seed)) }} else {{ () }}\n\
             i += 1\n\
           }}\n\
           acc + total(keep)\n\
         }}\n\
         mutable r1 = 0\n\
         mutable r2 = 0\n\
         mutable r3 = 0\n\
         mutable r4 = 0\n\
         mutable r5 = 0\n\
         mutable r6 = 0\n\
         val tree = build(12)\n\
         mutable done = 0\n\
         thread(() => {{ r1 = work(3, {a}); sleep(30); r1 = r1 + work(4, {b}) + total(tree); done += 1 }})\n\
         thread(() => {{ r2 = work(5, {c}); sleep(10); r2 = r2 + total(tree); done += 1 }})\n\
         thread(() => {{\n\
           r3 = work(7, {d})\n\
           thread(() => {{ sleep(5); r5 = work(2, {e}); thread(() => {{ r6 = work(9, {f}) + total(tree); done += 1 }}); done += 1 }})\n\
           sleep(20)\n\
           r3 = r3 + work(1, {g})\n\
           done += 1\n\
         }})\n\
         thread(() => {{ sleep(15); r4 = work(11, {h}); done += 1 }})\n\
         val m = work(6, {i})\n\
         while (done < 6) {{ sleep(50) }}\n\
         println(\"#{{m}} #{{r1}} #{{r2}} #{{r3}} #{{r4}} #{{r5}} #{{r6}} #{{total(tree)}}\")\n",
        a = 400 * scale,
        b = 300 * scale,
        c = 500 * scale,
        d = 200 * scale,
        e = 600 * scale,
        f = 100 * scale,
        g = 250 * scale,
        h = 350 * scale,
        i = 800 * scale,
    )
}

#[test]
fn allocating_threads_agree_with_the_evaluator() {
    matches_evaluator("thr_alloc", &allocating_threads(2));
}

#[test]
fn collections_see_the_roots_of_every_thread() {
    // Enough allocation for several collections while all seven mutators
    // hold trees and strings in their own frames. The expected line is
    // what the evaluator prints for this program (it needs most of a
    // minute there; the scaled-down run above checks it on every test run).
    let source = allocating_threads(100);
    let expected = "675219 572299 416094 372625 326967 484804 89327 79\n";
    for flags in MODES {
        for _ in 0..3 {
            let run = build_and_run("thr_collect", flags, &source);
            let stderr = String::from_utf8_lossy(&run.stderr);
            assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
            assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{flags:?}");
            if flags.contains(&"--gc-log") {
                let stats = gc_stats(&stderr);
                assert!(stats["collections"] >= 3, "stats: {stats:?}");
                assert!(
                    stats["max_pause_ns"] < 50_000_000,
                    "a pause with seven mutators reached 50 ms: {stats:?}"
                );
            }
        }
    }
}

#[test]
fn deep_recursion_on_a_thread_stack_is_reported() {
    let source = "def deep(n: Int): Int = if (n <= 0) 0 else 1 + deep(n - 1)\n\
                  thread(() => {\n\
                    println(\"t #{deep(10000)}\")\n\
                    println(\"t #{deep(100000000)}\")\n\
                  })\n\
                  sleep(300)\n\
                  println(\"main #{deep(20000)}\")\n";
    let run = build_and_run("thr_overflow", &["--gc=generational"], source);
    assert_eq!(run.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&run.stdout).starts_with("t 10000\n"),
        "stdout: {}",
        String::from_utf8_lossy(&run.stdout)
    );
    assert!(
        String::from_utf8_lossy(&run.stderr).contains("stack overflow"),
        "stderr: {}",
        String::from_utf8_lossy(&run.stderr)
    );

    // The main thread keeps its own floor after threads have run.
    let source = "def deep(n: Int): Int = if (n <= 0) 0 else 1 + deep(n - 1)\n\
                  thread(() => { println(\"t #{deep(10000)}\") })\n\
                  sleep(300)\n\
                  println(\"main #{deep(20000)}\")\n\
                  println(\"main #{deep(100000000)}\")\n";
    let run = build_and_run("thr_overflow_main", &["--gc=generational"], source);
    assert_eq!(run.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&run.stdout).starts_with("t 10000\nmain 20000\n"),
        "stdout: {}",
        String::from_utf8_lossy(&run.stdout)
    );
    assert!(String::from_utf8_lossy(&run.stderr).contains("stack overflow"));
}

#[test]
fn thread_records_are_reused_and_the_limit_is_reported() {
    // 40 short threads at a time, three times over: records, stacks and
    // RootCell arrays are reused.
    let source = "mutable n = 0\n\
                  mutable round = 0\n\
                  while (round < 3) {\n\
                    mutable i = 0\n\
                    while (i < 40) {\n\
                      thread(() => { n += 1 })\n\
                      i += 1\n\
                    }\n\
                    sleep(300)\n\
                    round += 1\n\
                  }\n\
                  println(n)\n";
    let run = build_and_run("thr_reuse", &["--gc=generational"], source);
    assert!(run.status.success());
    assert_eq!(String::from_utf8_lossy(&run.stdout), "120\n");

    // More live threads than there are records.
    let source = "mutable i = 0\n\
                  while (i < 70) {\n\
                    thread(() => { sleep(2000) })\n\
                    i += 1\n\
                  }\n\
                  println(\"spawned\")\n";
    let run = build_and_run("thr_limit", &["--gc=generational"], source);
    assert_eq!(run.status.code(), Some(1));
    assert_eq!(String::from_utf8_lossy(&run.stdout), "");
    assert!(
        String::from_utf8_lossy(&run.stderr).contains("too many threads"),
        "stderr: {}",
        String::from_utf8_lossy(&run.stderr)
    );
}

#[test]
fn static_storage_is_private_to_each_thread() {
    // The backend keeps an interpolated string, a record, a list and the
    // pieces of a split in static storage, one buffer per site. Three
    // threads run the same sites and sleep while holding the values: each
    // must find its own again (they all read the last writer's before).
    let source = "record Point { x: Int; y: Int }\n\
                  def show(n: Int): Unit = {\n\
                    val s = \"n=#{n} sq=#{n * n}\"\n\
                    val p = #Point(n, n * 2)\n\
                    val xs = [n, n * 3]\n\
                    val parts = \"a,b,#{n}\".split(\",\")\n\
                    sleep(600)\n\
                    println(s)\n\
                    println(p.x + p.y)\n\
                    println(xs)\n\
                    println(parts)\n\
                    println(s.substring(0, 3) + xs.size().toString())\n\
                  }\n\
                  thread(() => { show(1) })\n\
                  thread(() => { sleep(200); show(2) })\n\
                  thread(() => { sleep(400); show(3) })\n\
                  sleep(1500)\n\
                  println(\"done\")\n";
    assert_eq!(
        matches_evaluator("thr_static", source),
        "n=1 sq=1\n3\n[1, 3]\n[a, b, 1]\nn=12\n\
         n=2 sq=4\n6\n[2, 6]\n[a, b, 2]\nn=22\n\
         n=3 sq=9\n9\n[3, 9]\n[a, b, 3]\nn=32\n\
         done\n"
    );
}

#[test]
fn a_string_variable_of_the_main_program_stays_shared() {
    // Its buffer is static data too, but there is one such variable, so it
    // is kept out of the per-thread images; a list variable is not, and
    // assigning it once a thread shares it is refused, not miscompiled. The
    // sleeps are 800 ms apart: 200 ms let the evaluator thread start late on
    // a busy host.
    let source = "mutable label = \"m\"\n\
                  val fixed = [1, 2]\n\
                  thread(() => {\n\
                    label = label + \"+t\"\n\
                    println(\"thread \" + label)\n\
                    println(fixed)\n\
                    sleep(1600)\n\
                    println(\"thread again \" + label)\n\
                  })\n\
                  sleep(800)\n\
                  label = label + \"+m\"\n\
                  println(\"main \" + label)\n\
                  sleep(1600)\n";
    assert_eq!(
        matches_evaluator("thr_shared_string", source),
        "thread m+t\n[1, 2]\nmain m+t+m\nthread again m+t+m\n"
    );

    for (source, name) in [
        (
            "mutable xs = [1, 2]\n\
             thread(() => { sleep(100); println(xs) })\n\
             xs = [3]\n\
             sleep(300)\n",
            "xs",
        ),
        (
            "mutable xs = [1, 2]\n\
             thread(() => { xs = [3] })\n\
             sleep(300)\n\
             println(xs)\n",
            "xs",
        ),
    ] {
        let stderr = build_failure_stderr("thr_frozen", &["--gc=generational"], source);
        assert!(
            stderr.contains(&format!(
                "assigning `{name}` once a native thread shares it"
            )),
            "stderr: {stderr}"
        );
    }
}

#[test]
fn literal_cells_of_parked_threads_follow_their_referents() {
    // A list literal of enum values keeps its elements in static cells,
    // which are roots. A thread that gives the lock up takes them along in
    // its image of the static data, and the collections the other threads
    // cause must relocate (and mark) the referents of those copies too.
    let program = |rounds: u32| {
        format!(
            "enum Tree {{ case Leaf(v: Int); case Branch(l: Tree, r: Tree) }}\n\
             def total(t: Tree): Int = t match {{ case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }}\n\
             def build(n: Int): Tree = if (n <= 0) Leaf(n + 1) else Branch(build(n - 1), Leaf(n))\n\
             def churn(n: Int): Int = {{\n\
               mutable i = 0\n\
               mutable acc = 0\n\
               while (i < n) {{\n\
                 acc += total(build(9))\n\
                 i += 1\n\
               }}\n\
               acc\n\
             }}\n\
             mutable finished = 0\n\
             def hold(seed: Int): Unit = {{\n\
               val xs = [build(seed), build(seed + 1), build(seed + 2)]\n\
               val tag = \"holder #{{seed}}\"\n\
               sleep(50)\n\
               val c = churn({rounds})\n\
               sleep(50)\n\
               println(tag)\n\
               println(xs.map((t) => total(t)))\n\
               println(c)\n\
             }}\n\
             thread(() => {{ hold(3); finished += 1 }})\n\
             thread(() => {{ sleep(20); hold(20); finished += 1 }})\n\
             thread(() => {{ sleep(40); hold(40); finished += 1 }})\n\
             sleep(30)\n\
             println(churn({rounds}))\n\
             while (finished < 3) {{\n\
               sleep(20)\n\
             }}\n"
        )
    };
    // The threads finish in an order that depends on how long the churn
    // takes, so the lines are compared as a set.
    let sorted = |text: &str| {
        let mut lines: Vec<String> = text.lines().map(str::to_string).collect();
        lines.sort();
        lines
    };
    for (rounds, flags) in [
        (60_000, &["--gc=generational", "--gc-log"][..]),
        (300, &["--gc=generational", "--gc-stress"][..]),
    ] {
        let source = program(rounds);
        let expected = sorted(&evaluate("thr_cells", &source));
        assert_eq!(expected.len(), 10);
        let run = build_and_run("thr_cells", flags, &source);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
        assert_eq!(
            sorted(&String::from_utf8_lossy(&run.stdout)),
            expected,
            "{flags:?} differs from the evaluator"
        );
        if rounds > 1000 {
            let stats = gc_stats(&stderr);
            assert!(stats["collections"] >= 5, "stats: {stats:?}");
            assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
        }
    }
}
