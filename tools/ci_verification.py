"""Reuse completed Klassic checks for an identical Git tree."""
import json
import os
import re
import subprocess
import sys
import time
from datetime import datetime, timedelta, timezone

WORKFLOWS = {".github/workflows/ci.yml", ".github/workflows/release.yml"}


def api(path):
    response = subprocess.run(
        ["gh", "api", f"repos/{os.environ['GITHUB_REPOSITORY']}/{path}"],
        check=True, capture_output=True, timeout=15,
    )
    return json.loads(response.stdout)


def verified_run(tree, repository_id, current_run, get=api, sleep=time.sleep):
    name = f"verified-{tree}"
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
    actual = subprocess.check_output(["git", "rev-parse", "HEAD^{tree}"], text=True).strip()
    if actual != tree or not re.fullmatch("[a-f0-9]{40}", tree):
        sys.exit("Checked-out source differs from the queued tree")
    previous = None
    if os.environ["FRESH"] != "true" and os.environ["GITHUB_RUN_ATTEMPT"] == "1":
        try:
            previous = verified_run(tree, int(os.environ["GITHUB_REPOSITORY_ID"]),
                                    int(os.environ["GITHUB_RUN_ID"]))
        except (OSError, subprocess.SubprocessError, KeyError, TypeError, ValueError) as error:
            print(f"::warning::Could not verify prior CI ({type(error).__name__}). Running checks.")
    message = f"Testing source tree `{tree}`."
    if previous:
        url = f"{os.environ['GITHUB_SERVER_URL']}/{os.environ['GITHUB_REPOSITORY']}/actions/runs/{previous}"
        message = f"Source tree `{tree}` passed in [run {previous}]({url}). Reusing its checks."
    print(message)
    with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as summary:
        print(message, file=summary)
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        print("run=false" if previous else "run=true", file=output)


def confirm(needs, without_macos):
    decision = needs["plan"]["outputs"]["run"]
    if needs["plan"]["result"] != "success" or decision not in {"true", "false"}:
        sys.exit("Verification plan did not complete")
    for job, info in needs.items():
        if job == "plan":
            continue
        omit = without_macos and job in {"test-macos", "cross-exec-macos"}
        expected = "skipped" if omit or decision == "false" else "success"
        if info["result"] != expected:
            sys.exit(f"{job} was {info['result']}, expected {expected}")
    return decision == "true" and not without_macos


if __name__ == "__main__":
    if sys.argv[1:] == ["confirm"]:
        record = confirm(json.loads(os.environ["RESULTS"]), os.environ["WITHOUT_MACOS"] == "true")
        with open(os.environ["GITHUB_OUTPUT"], "a") as output:
            print("verified=true", file=output)
            print(f"record={str(record).lower()}", file=output)
    else:
        plan()
