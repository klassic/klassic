"""Reuse completed Klassic checks for an identical Git tree."""
import json
import os
import re
import subprocess
import sys
import time
from datetime import datetime, timedelta, timezone

WORKFLOWS = {".github/workflows/ci.yml", ".github/workflows/release.yml"}


AREAS = {"gc", "gui", "stdlib", "link", "wasm"}
REQUIRED = set("""plan lint test test-linux-arm64 test-windows test-macos wasm
    incremental-windows gc-deterministic-model gc-sanitizers vscode-extension
    cross-build cross-exec-windows cross-exec-macos""".split())


def suite_for(mode, paths):
    if mode == "full":
        return "full"
    if mode != "quick":
        raise ValueError(mode)
    areas = set() if paths else AREAS.copy()
    for path in paths:
        if path.startswith(("stdlib/std/gui", "stdlib/std/image", "stdlib/std/font",
                            "tests/gui/", "examples/gui_", "tools/test_gui_incremental")):
            areas.add("gui")
        elif path.startswith(("stdlib/", "crates/klassic-runtime/src/stdlib_bundle")):
            areas.add("stdlib")
        elif path.startswith(("crates/klassic-wasm/", "tests/wasm/", "src/web.",
                              "src/browser.", "tools/test_wasm", "tools/test_browser")):
            areas.add("wasm")
        elif path.startswith(("src/modules.", "src/module_batch.", "src/cache.",
                              "crates/klassic-native/src/library.rs",
                              "crates/klassic-native/src/generator_object", "crates/klassic-native/src/artifacts",
                              "crates/klassic-native/src/interface",
                              "crates/klassic-native/src/dependency_graph", "crates/klassic-native/src/elf",
                              "crates/klassic-native/src/macho", "crates/klassic-native/src/pe.",
                              "tests/build_cache", "tests/modules", "tools/benchmark_modules")):
            areas.add("link")
            if path.startswith("crates/klassic-native/src/generator_object"):
                areas.add("gc")
        elif path.startswith(("crates/klassic-native/", "crates/klassic-runtime/", "src/allocator.",
                              "tests/gc_", "docs/gc/")):
            areas.add("gc")
        elif path.startswith(("src/", "tests/", "docs/", "examples/", "test-programs/",
                              "crates/klassic-types/", "crates/klassic-syntax/", "crates/klassic-span/",
                              "crates/klassic-rewrite/", "crates/klassic-macro-peg/",
                              "editors/", "plugins/", "assets/", ".github/workflows/",
                              "tools/ci_", "tools/test_ci_", "tools/test_module_programs")) or path.endswith(".md"):
            continue
        else:
            areas.update(AREAS)
    return "-".join(["quick", *sorted(areas)])


def scope():
    mode = os.environ["MODE"]
    base = os.environ["BASE_SHA"]
    paths = []
    if mode == "quick" and re.fullmatch("[0-9a-f]{40}", base) and base != "0" * 40:
        try:
            diff = subprocess.check_output(["git", "diff", "--no-renames", "--name-only",
                                            "-z", base, "HEAD"])
            paths = diff.decode().split("\0")[:-1]
        except (subprocess.CalledProcessError, UnicodeError):
            print("::warning::Changed paths unavailable. Expanding all quick checks.")
    suite = suite_for(mode, paths)
    print(f"Checking {suite} ({len(paths)} changed paths)")
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print(f"suite={suite}", file=output)


def validate_suite(suite):
    parts = suite.split("-")
    if suite != "full" and (parts[0] != "quick" or not set(parts[1:]) <= AREAS):
        sys.exit(f"Invalid verification scope {suite}")
    return suite


def api(path):
    response = subprocess.run(
        ["gh", "api", f"repos/{os.environ['GITHUB_REPOSITORY']}/{path}"],
        check=True, capture_output=True, timeout=15,
    )
    return json.loads(response.stdout)


def verified_run(tree, suite, repository_id, current_run, get=api, sleep=time.sleep):
    name = f"verified-{validate_suite(suite)}-{tree}"
    cutoff = datetime.now(timezone.utc) - timedelta(days=7)
    for artifact in get(f"actions/artifacts?name={name}&per_page=10")["artifacts"]:
        if artifact["name"] != name or artifact["expired"]:
            continue
        if datetime.strptime(artifact["created_at"], "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=timezone.utc) < cutoff:
            continue
        source = artifact["workflow_run"]
        run_id = source["id"]
        if (run_id == current_run or source["repository_id"] != repository_id
                or source["head_repository_id"] != repository_id):
            continue
        # The previous caller may still be finishing as it releases the queue.
        run = get(f"actions/runs/{run_id}")
        for _ in range(2):
            if run["status"] != "in_progress":
                break
            sleep(5)
            run = get(f"actions/runs/{run_id}")
        if (run["status"] != "completed" or run["conclusion"] != "success"
                or run["path"] not in WORKFLOWS
                or run["event"] not in {"pull_request", "push", "workflow_dispatch"}
                or run["repository"]["id"] != repository_id
                or run["head_repository"]["id"] != repository_id
                or run["head_sha"] != source["head_sha"]):
            continue
        # Never trust the artifact name alone. A PR tested on a different merge
        # tree from its branch tip will conservatively miss this check.
        if get(f"git/commits/{run['head_sha']}")["tree"]["sha"] == tree:
            return run_id
    return None


def plan():
    tree = os.environ["TREE"]
    suite = validate_suite(os.environ["SUITE"])
    actual = subprocess.check_output(["git", "rev-parse", "HEAD^{tree}"], text=True).strip()
    if actual != tree or not re.fullmatch("[a-f0-9]{40}", tree):
        sys.exit("Checked-out source differs from the queued tree")
    previous = None
    if os.environ["FRESH"] != "true" and os.environ["GITHUB_RUN_ATTEMPT"] == "1":
        try:
            previous = verified_run(tree, suite, int(os.environ["GITHUB_REPOSITORY_ID"]),
                                    int(os.environ["GITHUB_RUN_ID"]))
        except (OSError, subprocess.SubprocessError, KeyError, TypeError, ValueError) as error:
            print(f"::warning::Could not verify prior CI ({type(error).__name__}). Running checks.")
    message = f"Testing {suite} on source tree `{tree}`."
    if previous:
        url = f"{os.environ['GITHUB_SERVER_URL']}/{os.environ['GITHUB_REPOSITORY']}/actions/runs/{previous}"
        message = f"{suite} for source tree `{tree}` passed in [run {previous}]({url}). Reusing its checks."
    print(message)
    with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as summary:
        print(message, file=summary)
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print("run=false" if previous else "run=true", file=output)


def confirm(needs, suite, without_macos):
    validate_suite(suite)
    if set(needs) != REQUIRED:
        sys.exit(f"Unexpected verification jobs {set(needs) ^ REQUIRED}")
    decision = needs["plan"]["outputs"]["run"]
    if needs["plan"]["result"] != "success" or decision not in {"true", "false"}:
        sys.exit("Verification plan did not complete")
    for job, info in needs.items():
        if job == "plan":
            continue
        omit = without_macos and job in {"test-macos", "cross-exec-macos"}
        if job == "incremental-windows" and suite != "full":
            omit = True
        expected = "skipped" if omit or decision == "false" else "success"
        if info["result"] != expected:
            sys.exit(f"{job} was {info['result']}, expected {expected}")
    return decision == "true" and not without_macos


if __name__ == "__main__":
    if sys.argv[1:] == ["scope"]:
        scope()
    elif sys.argv[1:] == ["confirm"]:
        partial = os.environ["WITHOUT_MACOS"] == "true"
        record = confirm(json.loads(os.environ["RESULTS"]), os.environ["SUITE"], partial)
        with open(os.environ["GITHUB_OUTPUT"], "a") as output:
            print("verified=partial" if partial else "verified=" + os.environ["SUITE"], file=output)
            print(f"record={str(record).lower()}", file=output)
    else:
        plan()
