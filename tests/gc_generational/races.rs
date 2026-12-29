//! Mutator/worker races under `--gc=generational --gc-stress`, where a
//! collection opens at every allocation while the worker is still scanning.
//!
//! The relocation scan heals an Old field by a CAS against the word it read.
//! When the CAS lost to the mutator's *load barrier* healing the same field
//! (not to a store), the scan skipped the remembered-set registration: the
//! barrier does not register, so an Old field holding a Young address went
//! unrecorded and the next Young collection freed its referent. Promoted
//! objects had this race from the start (`mutual`, `stale_root`,
//! `ctor_arg` failed on 30-100% of free-running runs and never when pinned
//! to one CPU); consuming the previous remembered set concurrently added
//! the same race there (`leftist_heap`). Both paths now decide again from
//! the field's current value. These need a second CPU to fail.
use super::*;

const CTOR_ARG: &str = "enum L { case N; case C(t: L, n: Int) }\n\
    def rlen(r: L): Int = r match { case N => 0; case C(t, n) => n }\n\
    def cat(a: L): L = C(a, rlen(a) + 1)\n\
    mutable rp = N\n\
    mutable ri = 0\n\
    mutable z = 0\n\
    while (ri < 30) {\n\
      rp = cat(rp)\n\
      z = z + rlen(rp)\n\
      ri = ri + 1\n\
    }\n\
    println(z)\n";

const STALE_ROOT: &str = "enum IL { case INil; case ICons(h: Int, t: IL) }\n\
    def mk(n: Int, acc: IL): IL = if (n <= 0) acc else mk(n - 1, ICons(n, acc))\n\
    def copy(l: IL): IL = l match { case INil => INil; case ICons(h, t) => ICons(h + 1, copy(t)) }\n\
    def sumL(l: IL): Int = l match { case INil => 0; case ICons(h, t) => h + sumL(t) }\n\
    def f(n: Int): Int = { val l = mk(n, INil); val s = copy(l); sumL(l) }\n\
    mutable mi = 0\n\
    mutable mc = 0\n\
    while (mi < 30) {\n\
      mc = mc + f(4)\n\
      mi = mi + 1\n\
    }\n\
    println(mc)\n";

const LEFTIST_HEAP: &str = "enum H { case HE; case HT(rank: Int, k: Int, tag: String, l: H, r: H) }\n\
    def md(n: Int, m: Int): Int = n - (n / m) * m\n\
    def rank(h: H): Int = h match { case HE => 0; case HT(rk, k, tg, l, r) => rk }\n\
    def mkT(k: Int, tg: String, a: H, b: H): H = if (rank(a) >= rank(b)) HT(rank(b) + 1, k, tg, a, b) else HT(rank(a) + 1, k, tg, b, a)\n\
    def meld(a: H, b: H): H = a match { case HE => b; case HT(ra, ka, ta, la, rra) => (b match { case HE => a; case HT(rb, kb, tb, lb, rrb) => if (ka <= kb) mkT(ka, ta, la, meld(rra, b)) else mkT(kb, tb, lb, meld(a, rrb)) }) }\n\
    def push(h: H, k: Int, tg: String): H = meld(HT(1, k, tg, HE, HE), h)\n\
    def minK(h: H): Int = h match { case HE => -1; case HT(rk, k, tg, l, r) => k }\n\
    def minT(h: H): String = h match { case HE => \"\"; case HT(rk, k, tg, l, r) => tg }\n\
    def pop(h: H): H = h match { case HE => HE; case HT(rk, k, tg, l, r) => meld(l, r) }\n\
    def hsize(h: H): Int = h match { case HE => 0; case HT(rk, k, tg, l, r) => 1 + hsize(l) + hsize(r) }\n\
    mutable hp = HE\n\
    mutable hi = 0\n\
    mutable hs = 11\n\
    mutable hc = 0\n\
    mutable hlast = \"none\"\n\
    mutable hn = 0\n\
    while (hi < 5000) {\n\
      hs = md(hs * 75 + 74, 65537)\n\
      if (md(hs, 3) != 0 || hn < 3) { hp = push(hp, md(hs, 5000), \"t#{hi}\"); hn = hn + 1 } else { hn = hn - 1; hc = md(hc * 31 + minK(hp), 1000003); hlast = minT(hp); hp = pop(hp) }\n\
      if (hn > 200) { hp = pop(pop(pop(hp))); hn = hn - 3 }\n\
      hi = hi + 1\n\
    }\n\
    println(\"#{hc} #{hsize(hp)} #{minK(hp)} #{minT(hp)} #{hlast}\")\n";

fn stress_runs_match(tag: &str, source: &str, expected: &str, runs: usize) {
    let source_path = write_source(tag, source);
    let output_path = temp_path(tag, if cfg!(windows) { "exe" } else { "bin" });
    let result = build(
        &["--gc=generational", "--gc-stress", "--gc-log"],
        &source_path,
        &output_path,
    );
    let _ = fs::remove_file(&source_path);
    assert!(
        result.status.success(),
        "stderr:\n{}",
        String::from_utf8_lossy(&result.stderr)
    );
    for run in 0..runs {
        let output = run_built(&output_path, &[], Some(std::time::Duration::from_secs(30)));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{tag} run {run} stderr:\n{stderr}");
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            expected,
            "{tag} run {run}"
        );
        let stats = gc_stats(&stderr);
        assert_eq!(stats["objects"], stats["published"], "{tag}: {stats:?}");
    }
    let _ = fs::remove_file(&output_path);
}

#[test]
fn a_load_barrier_heal_does_not_lose_the_remembered_field_of_a_promoted_object() {
    stress_runs_match("race_ctor", CTOR_ARG, "465\n", 20);
    stress_runs_match("race_stale", STALE_ROOT, "300\n", 20);
}

#[test]
fn a_load_barrier_heal_does_not_lose_an_entry_of_the_previous_remembered_set() {
    assert_eq!(
        evaluate("race_heap", LEFTIST_HEAP),
        "774714 198 336 t4998 t4997\n"
    );
    stress_runs_match(
        "race_heap",
        LEFTIST_HEAP,
        "774714 198 336 t4998 t4997\n",
        10,
    );
}

// Each mutator publishes to its own slot and reads the other through a
// separate alias. The writer waits for acknowledgement before the next
// update, so even a single lost store or a diverging copy fails the test.
#[test]
fn published_stores_reach_every_alias_while_the_shared_slots_move() {
    let source = include_str!("relocation_aliases.kl");
    for mode in 0..8 {
        let mut flags = vec!["--gc-log-format=json", "--gc-hard-max=33554432"];
        for (bit, option) in ["--gc-stress", "--gc-poison", "--gc-verify"]
            .into_iter()
            .enumerate()
        {
            if mode & (1 << bit) != 0 {
                flags.push(option);
            }
        }
        let input = write_source("relocation_aliases", source);
        let executable = temp_path(
            "relocation_aliases",
            if cfg!(windows) { "exe" } else { "bin" },
        );
        let built = build(&flags, &input, &executable);
        let _ = fs::remove_file(input);
        assert!(
            built.status.success(),
            "{flags:?}: {}",
            String::from_utf8_lossy(&built.stderr)
        );
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let _ = fs::remove_file(executable);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{flags:?}: {stderr}");
        assert_eq!(run.stdout, b"128\n", "{flags:?}: {stderr}");
        let gc = json_gc_summary(&stderr);
        assert!(gc["collections"] > 1, "{flags:?}: {gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{flags:?}: {gc:?}");
        if flags.contains(&"--gc-poison") {
            assert!(gc["slow_loads"] > 0, "{flags:?}: {gc:?}");
        }
    }
}
