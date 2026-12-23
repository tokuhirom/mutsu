#!/usr/bin/env python3
"""footprint.py — the hot-code footprint ratchet (ADR-22730 D2).

mutsu's time per instruction is high because its hot code is spread over many
cache lines (ADR-22730 §1.2): every dispatch tier is its own code. Instruction
counts do not show that, and wall time is too noisy to, so this measures it
directly: run a workload under `callgrind --dump-instr=yes`, attribute each
instruction's self cost to its 64-byte line, and count the lines that hold
50%, 90% and 99% of all executed instructions.

    scripts/footprint.py measure BIN [WORKLOAD...]   # print the numbers as JSON
    scripts/footprint.py check BIN [--main-result=F] [--out=F]   # compare with the limit
    scripts/footprint.py main-result REV --out=F     # main's latest numbers, from CI
    scripts/footprint.py parse CALLGRIND.OUT         # numbers for an existing profile
    scripts/footprint.py --self-test                 # parser self-test (make checks)

The ratchet is the 90% line count of each workload in benchmarks/footprint/.
`check` fails when a workload grows past (1 + threshold) times the larger of
its committed baseline (`benchmarks/footprint/baseline.json`) and the latest
measurement of `main` (`main-result`). A change that grows it on purpose raises
that workload's baseline in the same PR and says why; nothing has to lower it.
The binary is a plain `cargo build --release` (not PGO): the ratchet measures
the layout the source gives, which is what new tiers and fallbacks change.
"""

from __future__ import annotations

import io
import json
import os
import subprocess
import sys
import tempfile
import zipfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
WORKLOAD_DIR = os.path.join(REPO, "benchmarks", "footprint")
BASELINE = os.path.join(WORKLOAD_DIR, "baseline.json")
LINE = 64
SHARES = (50, 90, 99)

# Every CI run that measures uploads its result under this name plus the sha it
# ran for: a PR's head, or the commit itself for a run on `main`.
ARTIFACT = "footprint-result-"
# How many merges back `main-result` looks. A docs-only merge has no result.
MERGES_BACK = 40


def parse(lines) -> dict:
    """Self cost per 64-byte line from a callgrind profile written with
    `--dump-instr=yes`.

    Each cost line starts with the instruction address as an absolute hex
    number, `+n`/`-n` relative to the previous one, or `*` for the same one.
    The cost line after a `calls=` line is the inclusive cost of that call,
    charged to the call instruction: it moves the address but is not self cost.
    Only the first event (Ir) is read.
    """
    positions = ["line"]
    addr = 0
    costs: dict[int, int] = {}
    skip_next = False
    total = 0
    for raw in lines:
        if not raw or raw[0] not in "0123456789+-*":
            if raw.startswith("positions:"):
                positions = raw.split(":", 1)[1].split()
            elif raw.startswith("calls="):
                skip_next = True
            continue
        if "instr" not in positions:
            raise ValueError("the profile was not written with --dump-instr=yes")
        fields = raw.split()
        sub = fields[positions.index("instr")]
        if sub.startswith("0x"):
            addr = int(sub, 16)
        elif sub[0] in "+-":
            addr += number(sub)
        elif sub == "*":
            pass
        else:
            addr = int(sub, 16)
        if skip_next:
            skip_next = False
            continue
        cost_fields = fields[len(positions):]
        if not cost_fields:
            continue
        ir = int(cost_fields[0])
        costs[addr // LINE] = costs.get(addr // LINE, 0) + ir
        total += ir
    return summarize(costs, total)


def number(text: str) -> int:
    """A callgrind number: decimal, or hex with a 0x prefix, optionally signed."""
    sign = -1 if text[0] == "-" else 1
    body = text.lstrip("+-")
    return sign * (int(body, 16) if body.startswith("0x") else int(body))


def summarize(costs: dict[int, int], total: int) -> dict:
    out = {"ir": total, "lines_touched": len(costs)}
    ordered = sorted(costs.values(), reverse=True)
    acc = 0
    want = [(share, total * share / 100) for share in SHARES]
    i = 0
    for n, cost in enumerate(ordered, 1):
        acc += cost
        while i < len(want) and acc >= want[i][1]:
            out[f"lines{want[i][0]}"] = n
            i += 1
    for share, _ in want[i:]:
        out[f"lines{share}"] = len(ordered)
    return out


def measure_one(binary: str, workload: str) -> dict:
    with tempfile.TemporaryDirectory(prefix="footprint-") as tmp:
        out = os.path.join(tmp, "callgrind.out")
        env = dict(os.environ)
        env.setdefault("MUTSU_BUNDLE_DIR", os.path.join(REPO, "modules"))
        # A warm precompilation cache: the first run compiles, the measured
        # second run executes, so the ratchet sees steady-state dispatch.
        subprocess.run([binary, workload], check=True, stdout=subprocess.DEVNULL, env=env)
        subprocess.run(["valgrind", "--tool=callgrind", "--dump-instr=yes",
                        f"--callgrind-out-file={out}", binary, workload],
                       check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env=env)
        with open(out, encoding="utf-8", errors="replace") as fh:
            return parse(line.rstrip("\n") for line in fh)


def workloads(names) -> list[str]:
    if names:
        return names
    return sorted(os.path.join(WORKLOAD_DIR, f) for f in os.listdir(WORKLOAD_DIR)
                  if f.endswith(".raku"))


def measure(binary: str, names) -> dict:
    return {os.path.basename(w): measure_one(binary, w) for w in workloads(names)}


def check(binary: str, main_result: str | None = None, out: str | None = None) -> int:
    """Measure `binary` and compare each workload's lines90 with its limit.

    The reference is the larger of the committed baseline and, when given, the
    latest measurement of `main` (`main_result`, a JSON file `measure` wrote).
    Comparing with `main` keeps unrelated layout drift from accumulating
    against a fixed number; the committed baseline is where a PR that grows
    the footprint on purpose raises the bar.
    """
    with open(BASELINE, encoding="utf-8") as fh:
        baseline = json.load(fh)
    threshold = baseline["threshold"]
    main = {}
    if main_result and os.path.exists(main_result):
        with open(main_result, encoding="utf-8") as fh:
            main = json.load(fh)
    result = measure(binary, [])
    if out:
        with open(out, "w", encoding="utf-8") as fh:
            json.dump(result, fh, indent=1, sort_keys=True)
    failed = False
    for name, got in sorted(result.items()):
        committed = baseline["lines90"].get(name)
        on_main = (main.get(name) or {}).get("lines90")
        line = (f"{name}: lines90 {got['lines90']} (50%: {got['lines50']}, 99%: {got['lines99']}, "
                f"{got['lines_touched']} touched, {got['ir'] / 1e9:.3f}G Ir)")
        if committed is None:
            print(f"{line}; no baseline -- add it to {os.path.relpath(BASELINE, REPO)}")
            failed = True
            continue
        ref = max(committed, on_main or 0)
        limit = ref * (1 + threshold)
        verdict = "ok" if got["lines90"] <= limit else "GREW"
        print(f"{line}; baseline {committed}, main {on_main if on_main else '-'}, "
              f"limit {limit:.0f}: {verdict}")
        if verdict != "ok":
            failed = True
    if failed:
        print("The hot code footprint grew past the ratchet (ADR-22730 D2). Move the cold part "
              "of the change out of line (#[cold], a separate function), or raise this "
              "workload's lines90 in benchmarks/footprint/baseline.json and say why in the PR.")
    return 1 if failed else 0


def git(*args) -> str:
    return subprocess.run(["git", *args], check=True, capture_output=True, text=True,
                          cwd=REPO).stdout


def gh_api(path: str) -> bytes:
    return subprocess.run(["gh", "api", path], check=True, capture_output=True).stdout


def pick_artifact(listing: dict, sha: str) -> int | None:
    """The id of the newest live result of a run for `sha` in an artifact
    listing. The run's own sha is checked, not only the artifact's name: a
    fork's run may name an artifact anything."""
    live = [a for a in listing.get("artifacts", [])
            if a["name"] == ARTIFACT + sha and not a["expired"]
            and (a.get("workflow_run") or {}).get("head_sha") == sha]
    return max(live, key=lambda a: a["created_at"])["id"] if live else None


def read_result(archive: bytes) -> dict:
    """The measurement in an artifact's zip, reduced to what `check` reads."""
    with zipfile.ZipFile(io.BytesIO(archive)) as z:
        result = json.loads(z.read("footprint.json"))
    return {name: {"lines90": int(numbers["lines90"])} for name, numbers in result.items()}


def main_result(rev: str, repo: str, api=gh_api) -> tuple[str, dict] | None:
    """The latest measurement of `main` at `rev`, with the merge it is of.

    `main` itself is only measured by its scheduled run, which GitHub starts
    every few hours. A merged PR's last run measured the merge that `main`
    became, so walking back over the merges finds a number that is one or two
    merges old. Cost: one request per commit looked at, two for a hit's.
    """
    log = git("rev-list", "--first-parent", "--parents", f"--max-count={MERGES_BACK}", rev)
    for line in log.splitlines():
        commit, *parents = line.split()
        for sha in [commit, *parents[1:]]:
            listing = json.loads(api(f"repos/{repo}/actions/artifacts?name={ARTIFACT}{sha}"))
            artifact = pick_artifact(listing, sha)
            if artifact is not None:
                return commit, read_result(
                    api(f"repos/{repo}/actions/artifacts/{artifact}/zip"))
    return None


def write_main_result(rev: str, out: str) -> int:
    # A failed lookup leaves the committed baseline alone as the reference.
    try:
        found = main_result(rev, os.environ["GITHUB_REPOSITORY"])
    except (subprocess.CalledProcessError, ValueError, KeyError, zipfile.BadZipFile) as err:
        print(f"::warning::could not read main's footprint: {err}")
        return 0
    if found is None:
        print(f"no footprint result in the last {MERGES_BACK} merges before {rev}")
        return 0
    commit, result = found
    print(f"main's footprint, measured for {commit}: {json.dumps(result, sort_keys=True)}")
    with open(out, "w", encoding="utf-8") as fh:
        json.dump(result, fh)
    return 0


SELF_TEST = """\
version: 1
positions: instr line
events: Ir
ob=(1) /bin/x
fl=(1) a.c
fn=(1) f
0x1000 1 10
+4 2 30
* * 5
+60 3 50
cfn=(2) g
calls=1 0x2000 9
+2 3 9999
+2 4 5
fn=(2) g
0x2000 9 100
"""


def self_test() -> int:
    got = parse(SELF_TEST.splitlines())
    # Lines: 0x1000/64=64 -> 10+30+5=45; 0x1040..: +60 from 0x1004 = 0x1040 -> 50,
    # the call line (0x1042, 9999) is skipped, 0x1044 -> 5 => line 65 = 55;
    # 0x2000/64=128 -> 100. Total 200.
    want = {"ir": 200, "lines_touched": 3, "lines50": 1, "lines90": 3, "lines99": 3}
    if got != want:
        print(f"footprint.py self-test: got {got}, want {want}", file=sys.stderr)
        return 1
    return self_test_main_result()


def self_test_main_result() -> int:
    def artifact(ident, sha, created, expired=False, name=None):
        return {"id": ident, "name": name or ARTIFACT + sha, "created_at": created,
                "expired": expired, "workflow_run": {"head_sha": sha}}
    listing = {"artifacts": [
        artifact(1, "a", "2026-01-01"), artifact(2, "a", "2026-01-03"),
        artifact(3, "a", "2026-01-04", expired=True),
        artifact(4, "fork", "2026-01-05", name=ARTIFACT + "a"),
    ]}
    picked = (pick_artifact(listing, "a"), pick_artifact(listing, "b"))
    packed = io.BytesIO()
    with zipfile.ZipFile(packed, "w") as z:
        z.writestr("footprint.json", json.dumps({"w.raku": {"lines90": 7, "ir": 9}}))
    result = read_result(packed.getvalue())
    if picked != (2, None) or result != {"w.raku": {"lines90": 7}}:
        print(f"footprint.py self-test: got {picked}, {result}", file=sys.stderr)
        return 1
    return 0


def main(argv) -> int:
    if argv[1:] == ["--self-test"]:
        return self_test()
    if len(argv) >= 3 and argv[1] == "measure":
        print(json.dumps(measure(argv[2], argv[3:]), indent=1, sort_keys=True))
        return 0
    if len(argv) >= 3 and argv[1] == "check":
        opts = dict(arg.split("=", 1) for arg in argv[3:] if arg.startswith("--"))
        return check(argv[2], opts.get("--main-result"), opts.get("--out"))
    if len(argv) == 4 and argv[1] == "main-result" and argv[3].startswith("--out="):
        return write_main_result(argv[2], argv[3].split("=", 1)[1])
    if len(argv) == 3 and argv[1] == "parse":
        with open(argv[2], encoding="utf-8", errors="replace") as fh:
            print(json.dumps(parse(line.rstrip("\n") for line in fh), sort_keys=True))
        return 0
    print(__doc__, file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv))
