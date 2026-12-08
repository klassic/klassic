//! Weak handles under `--gc=generational` (Linux x86-64): `weakRef(x)`
//! makes a handle that does not keep `x` alive, `weakGet(handle, fallback)`
//! answers the referent or the fallback, `weakAlive(handle)` whether it is
//! still there (`production/weak.rs`).
//!
//! The evaluator has no collector, so there a referent lives as long as
//! its handle. Programs compared with it only print what holds either way;
//! that a referent *is* collected is asserted on the native binary alone.
use super::linux_x86_64::build_and_run;
use super::*;

const MODES: [&[&str]; 3] = [
    &["--gc=generational"],
    &["--gc=generational", "--gc-stress"],
    &["--gc=generational", "--gc-log"],
];

const PRELUDE: &str = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
    def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
    def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
    def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
    def churn(rounds: Int): Int = {\n\
      mutable i = 0\n\
      mutable acc = 0\n\
      while(i < rounds) {\n\
        acc += length(describe(\"abcdefghij\", i / rounds + 20))\n\
        i += 1\n\
      }\n\
      acc\n\
    }\n";

fn run(tag: &str, flags: &[&str], source: &str) -> (String, String) {
    let run = build_and_run(tag, flags, source);
    let stderr = String::from_utf8_lossy(&run.stderr).into_owned();
    assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
    (String::from_utf8_lossy(&run.stdout).into_owned(), stderr)
}

#[test]
fn a_referent_that_is_strongly_held_stays_reachable_through_its_handle() {
    // Fourteen or so collections move `kept` to a survivor page and then to
    // Old; the handle follows it.
    let source = format!(
        "{PRELUDE}\
         val kept = build(50)\n\
         val w = weakRef(kept)\n\
         println(weakAlive(w))\n\
         println(total(weakGet(w, Leaf(0))))\n\
         println(churn(200000))\n\
         println(weakAlive(w))\n\
         println(total(weakGet(w, Leaf(0))))\n\
         println(total(kept))\n"
    );
    let expected = evaluate("weak_held", &source);
    assert_eq!(expected, "true\n1276\n6000000\ntrue\n1276\n1276\n");
    for flags in MODES {
        let (stdout, stderr) = run("weak_held", flags, &source);
        assert_eq!(stdout, expected, "{flags:?}");
        if flags.contains(&"--gc-log") {
            let stats = gc_stats(&stderr);
            assert!(stats["collections"] >= 3, "stats: {stats:?}");
            assert_eq!(stats["weak_cleared"], 0, "stats: {stats:?}");
            assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
        }
    }
}

#[test]
fn a_referent_nothing_else_holds_is_cleared_and_the_fallback_answers() {
    let source = format!(
        "{PRELUDE}\
         def make(): Weak<Tree> = weakRef(build(40))\n\
         val w = make()\n\
         mutable rounds = 0\n\
         while (weakAlive(w) && rounds < 200) {{\n\
           churn(20000)\n\
           rounds += 1\n\
         }}\n\
         println(weakAlive(w))\n\
         println(total(weakGet(w, Leaf(-7))))\n\
         println(rounds < 200)\n"
    );
    for flags in MODES {
        let (stdout, stderr) = run("weak_dropped", flags, &source);
        assert_eq!(stdout, "false\n-7\ntrue\n", "{flags:?}");
        if flags.contains(&"--gc-log") {
            let stats = gc_stats(&stderr);
            assert_eq!(stats["weak_cleared"], 1, "stats: {stats:?}");
        }
    }
}

#[test]
fn an_old_referent_is_cleared_by_the_mark_without_a_full_collection() {
    // `t` is promoted while it is held, then dropped: the next complete
    // mark does not reach it, and the handle dies although Old is never
    // evacuated.
    let source = format!(
        "{PRELUDE}\
         mutable t = build(30)\n\
         val w = weakRef(t)\n\
         churn(120000)\n\
         println(weakAlive(w))\n\
         println(total(weakGet(w, Leaf(-7))))\n\
         t = Leaf(0)\n\
         mutable rounds = 0\n\
         while (weakAlive(w) && rounds < 200) {{\n\
           churn(20000)\n\
           rounds += 1\n\
         }}\n\
         println(weakAlive(w))\n\
         println(total(weakGet(w, Leaf(-7))))\n"
    );
    let (stdout, stderr) = run("weak_old", &["--gc=generational", "--gc-log"], &source);
    assert_eq!(stdout, "true\n466\nfalse\n-7\n");
    let stats = gc_stats(&stderr);
    assert!(stats["promoted_bytes"] > 0, "stats: {stats:?}");
    assert_eq!(stats["full_collections"], 0, "stats: {stats:?}");
    assert_eq!(stats["weak_cleared"], 1, "stats: {stats:?}");
    let (stdout, _) = run("weak_old", &["--gc=generational", "--gc-stress"], &source);
    assert_eq!(stdout, "true\n466\nfalse\n-7\n");
}

/// `1 + 2 + ... + n + 1`: what `total(build(n))` answers.
fn tree_total(n: u64) -> u64 {
    1 + n * (n + 1) / 2
}

#[test]
fn handles_stay_exact_while_referents_move_die_and_entries_are_reused() {
    // Every round makes a held tree and a free one, reads both handles and
    // the ones of earlier rounds after some allocation, and counts any
    // answer that is neither the referent nor the fallback. Reading a
    // handle while a relocation phase or a mark cycle is open relocates or
    // marks the referent; a stale handle to a reused entry must read dead.
    const ROUNDS: u64 = 200;
    let source = format!(
        "{PRELUDE}\
         def expected(n: Int): Int = if (n <= 0) 1 else expected(n - 1) + n\n\
         mutable keep = Leaf(0)\n\
         mutable keptTotal = 0\n\
         mutable bad = 0\n\
         mutable heldChecks = 0\n\
         mutable i = 0\n\
         mutable prevHeld = weakRef(keep)\n\
         mutable prevHeldSize = 0\n\
         mutable prevFree = weakRef(Leaf(5))\n\
         mutable prevFreeSize = -1\n\
         mutable prev2Free = prevFree\n\
         mutable prev2FreeSize = -1\n\
         while (i < {ROUNDS}) {{\n\
           val size = i - (i / 9) * 9 + 3\n\
           val held = build(size)\n\
           val free = build(size + 1)\n\
           val wHeld = weakRef(held)\n\
           val wFree = weakRef(free)\n\
           keep = Branch(keep, held)\n\
           keptTotal += expected(size)\n\
           churn(1500 + (i - (i / 5) * 5) * 700)\n\
           if (weakAlive(wHeld)) {{ () }} else {{ bad += 1 }}\n\
           if (total(weakGet(wHeld, Leaf(-1))) == expected(size)) {{ heldChecks += 1 }} else {{ bad += 1 }}\n\
           if (prevHeldSize > 0) {{\n\
             if (total(weakGet(prevHeld, Leaf(-1))) == expected(prevHeldSize)) {{ heldChecks += 1 }} else {{ bad += 1 }}\n\
           }} else {{ () }}\n\
           val got = total(weakGet(wFree, Leaf(-1)))\n\
           if (got == expected(size + 1) || got == -1) {{ () }} else {{ bad += 1 }}\n\
           if (prev2FreeSize > 0) {{\n\
             val old = total(weakGet(prev2Free, Leaf(-1)))\n\
             if (old == expected(prev2FreeSize) || old == -1) {{ () }} else {{ bad += 1 }}\n\
           }} else {{ () }}\n\
           prev2Free = prevFree\n\
           prev2FreeSize = prevFreeSize\n\
           prevFree = wFree\n\
           prevFreeSize = size + 1\n\
           prevHeld = wHeld\n\
           prevHeldSize = size\n\
           i += 1\n\
         }}\n\
         println(\"bad #{{bad}} held #{{heldChecks}} kept #{{keptTotal}} total #{{total(keep)}}\")\n"
    );
    let kept: u64 = (0..ROUNDS).map(|i| tree_total(i % 9 + 3)).sum();
    let expected = format!("bad 0 held {} kept {kept} total {kept}\n", 2 * ROUNDS - 1);
    for flags in MODES {
        let (stdout, stderr) = run("weak_exact", flags, &source);
        assert_eq!(stdout, expected, "{flags:?}");
        if flags.contains(&"--gc-log") {
            let stats = gc_stats(&stderr);
            assert!(stats["collections"] >= 10, "stats: {stats:?}");
            // Free referents died and their entries were handed out again.
            assert!(stats["weak_cleared"] >= ROUNDS / 2, "stats: {stats:?}");
            assert!(stats["weak_handles"] < 2 * ROUNDS, "stats: {stats:?}");
            assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
        }
    }
}

#[test]
fn a_handle_made_on_one_thread_is_read_on_another() {
    let source = format!(
        "{PRELUDE}\
         mutable w = weakRef(Leaf(0))\n\
         thread(() => {{\n\
           val mine = build(20)\n\
           w = weakRef(mine)\n\
           sleep(400)\n\
           println(\"thread #{{total(mine)}}\")\n\
         }})\n\
         sleep(200)\n\
         println(\"main #{{weakAlive(w)}} #{{total(weakGet(w, Leaf(-7)))}}\")\n\
         sleep(400)\n\
         mutable rounds = 0\n\
         while (weakAlive(w) && rounds < 200) {{\n\
           churn(20000)\n\
           rounds += 1\n\
         }}\n\
         println(\"after #{{weakAlive(w)}} #{{total(weakGet(w, Leaf(-7)))}}\")\n"
    );
    for flags in MODES {
        let (stdout, _) = run("weak_thread", flags, &source);
        assert_eq!(
            stdout, "main true 211\nthread 211\nafter false -7\n",
            "{flags:?}"
        );
    }
}

#[test]
fn a_full_weak_table_can_reuse_every_cleared_slot() {
    let source = format!(
        "{PRELUDE}\
         def fill(t: Tree, count: Int): Weak<Tree> = {{\n\
           mutable last = weakRef(t)\n\
           mutable i = 1\n\
           while (i < count) {{ last = weakRef(t); i += 1 }}\n\
           last\n\
         }}\n\
         def make(): Weak<Tree> = fill(Leaf(1), 4096)\n\
         val old = make()\n\
         mutable rounds = 0\n\
         while (weakAlive(old) && rounds < 200) {{ churn(20000); rounds += 1 }}\n\
         val held = Leaf(2)\n\
         val newFirst = weakRef(held)\n\
         val newLast = fill(held, 4095)\n\
         println(weakAlive(old))\n\
         println(total(weakGet(newFirst, Leaf(-1))))\n\
         println(total(weakGet(newLast, Leaf(-1))))\n"
    );
    let (stdout, stderr) = run(
        "weak_reuse_full",
        &["--gc=generational", "--gc-log"],
        &source,
    );
    assert_eq!(stdout, "false\n2\n2\n");
    let stats = gc_stats(&stderr);
    assert_eq!(stats["weak_handles"], 4096, "stats: {stats:?}");
    assert_eq!(stats["weak_cleared"], 4096, "stats: {stats:?}");
}

#[test]
fn a_full_weak_table_is_a_runtime_error() {
    let source = format!(
        "{PRELUDE}\
         mutable keep = Leaf(0)\n\
         mutable i = 0\n\
         while (i < 5000) {{\n\
           val t = Leaf(i)\n\
           keep = Branch(keep, t)\n\
           weakRef(t)\n\
           i += 1\n\
         }}\n\
         println(\"unreachable\")\n"
    );
    let run = build_and_run("weak_full", &["--gc=generational"], &source);
    assert_eq!(run.status.code(), Some(1));
    assert_eq!(String::from_utf8_lossy(&run.stdout), "");
    assert!(
        String::from_utf8_lossy(&run.stderr).contains("too many weak handles"),
        "stderr: {}",
        String::from_utf8_lossy(&run.stderr)
    );
}

#[test]
fn weak_handles_need_the_generational_collector_and_a_heap_referent() {
    let stderr = build_failure_stderr(
        "weak_legacy",
        &["--gc=legacy"],
        &format!("{PRELUDE}val w = weakRef(build(3))\nprintln(weakAlive(w))\n"),
    );
    assert!(
        stderr.contains("weak handles without --gc=generational"),
        "stderr: {stderr}"
    );
    let stderr = build_failure_stderr(
        "weak_scalar",
        &["--gc=generational"],
        "val w = weakRef(1 + length(\"ab\"))\nprintln(weakAlive(w))\n",
    );
    assert!(
        stderr.contains("weak handle to a value that is not a heap object"),
        "stderr: {stderr}"
    );
}

#[test]
fn the_checker_keeps_handles_and_referents_apart() {
    // A handle is not a number, and the fallback has the referent's type.
    for (source, wanted) in [
        ("val w = weakRef([1 2 3])\nprintln(w + 1)\n", "Weak"),
        (
            "val w = weakRef([1 2 3])\nprintln(weakGet(w, \"none\"))\n",
            "String",
        ),
        ("println(weakAlive(3))\n", "Weak"),
    ] {
        let source_path = write_source("weak_types", source);
        let result = Command::new(klassic_bin())
            .arg(&source_path)
            .output()
            .expect("klassic should run");
        let _ = fs::remove_file(&source_path);
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(!result.status.success(), "accepted:\n{source}");
        assert!(stderr.contains(wanted), "stderr: {stderr}");
    }
}
