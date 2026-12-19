#!/usr/bin/env python3
"""pgo-workloads.py — the module-workload PGO training corpus (ADR-22730 D1).

`scripts/pgo-build.sh` trains PGO on a sample of `t/` and then on the test
suites of the ecosystem distributions named in `scripts/pgo-workloads.txt`:
module-style code (classes with attributes and accessors, named arguments,
roles, multis, grammars) run long enough that steady-state dispatch, not
startup, dominates the profile.

    scripts/pgo-workloads.py lock          # resolve the list, write the lock (network)
    scripts/pgo-workloads.py check         # build-free consistency check (make checks)
    scripts/pgo-workloads.py fetch DIR     # lay the pinned corpus out, print the run plan
    scripts/pgo-workloads.py run --bin B --dir D --profile-dir P   # train (pgo-build.sh)

The lock (`scripts/pgo-workloads.lock.json`) pins every tarball of the corpus,
dependencies included, by URL and sha256, so the training input changes only
with a commit that edits the list (ADR-19700's stability rule). `fetch` refuses
a tarball whose digest differs.

HELD OUT. The corpus must not contain anything a benchmark loads, or the bench
build would be trained on what it measures (ADR-19644). The held-out roots are
the `use` lines of `benchmarks/` (scanned) plus `scripts/pgo-heldout.txt` (the
rakupp suite's and Anton's application benchmarks' modules, #21074). `lock`
expands them to their dependency closure and records it; `check` fails when a
corpus distribution or dependency is in it, or when a benchmark `use`s a module
the recorded held-out set does not cover (re-run `lock` then).
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "scripts"))

LIST = os.path.join(REPO, "scripts", "pgo-workloads.txt")
HELDOUT = os.path.join(REPO, "scripts", "pgo-heldout.txt")
LOCK = os.path.join(REPO, "scripts", "pgo-workloads.lock.json")
BENCH_DIR = os.path.join(REPO, "benchmarks")

# Pragmas and core namespaces a benchmark may `use` without naming a module.
CORE_USES = {"Test", "nqp", "lib", "v6", "MONKEY", "MONKEY-TYPING", "MONKEY-SEE-NO-EVAL",
             "MONKEY-GUTS", "NativeCall", "experimental", "isms", "soft", "strict",
             "worries", "fatal", "variables", "attributes", "trace", "newline"}
USE_LINE = re.compile(r"^\s*(?:use|need)\s+([A-Za-z][\w:-]*)", re.M)


def read_list(path: str) -> list[tuple[str, ...]]:
    rows = []
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.split("#", 1)[0].strip()
            if line:
                rows.append(tuple(line.split()))
    return rows


def bench_uses() -> set[str]:
    """Module names `use`d by any file under benchmarks/, minus core pragmas."""
    names = set()
    for dirpath, _dirs, files in os.walk(BENCH_DIR):
        for name in files:
            if not name.endswith((".raku", ".rakumod", ".pm6", ".p6", ".t")):
                continue
            with open(os.path.join(dirpath, name), encoding="utf-8", errors="replace") as fh:
                for m in USE_LINE.finditer(fh.read()):
                    mod = m.group(1)
                    if mod not in CORE_USES and mod.split("::")[0] not in CORE_USES:
                        names.add(mod)
    return names


def heldout_roots() -> set[str]:
    return {row[0] for row in read_list(HELDOUT)} | bench_uses()


def sha256_of(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def cmd_lock(_args) -> int:
    import ecosystem_common as eco

    index = eco.load_index(refresh=True)
    # Every version of every distribution, so a pinned version resolves even
    # after a newer release replaced it as the index's latest.
    raw = []
    for kind in ("fez", "rea"):
        with open(os.path.join(eco.CACHE_DIR, "index", f"{kind}.json"), encoding="utf-8") as fh:
            raw.extend(json.load(fh))

    def entry_for(name: str, version: str):
        for entry in raw:
            if isinstance(entry, dict) and entry.get("name") == name \
                    and str(entry.get("version")) == version and eco._entry_url(entry):
                return entry
        return None

    heldout = set()
    for root in sorted(heldout_roots()):
        dist = index.resolve_name(root)
        if dist is None:
            continue  # a benchmark-local module (benchmarks/ or modules/)
        heldout.add(dist)
        heldout.update(index.closure(dist)[0])

    pins = {}

    def pin(name: str, entry: dict) -> None:
        url = eco._entry_url(entry)
        tarball = eco.fetch_tarball(url, os.path.join(eco.CACHE_DIR, "tarballs"))
        pins[name] = {"version": str(entry.get("version")), "url": url,
                      "sha256": sha256_of(tarball)}

    workloads = []
    for row in read_list(LIST):
        if len(row) != 2:
            return fail(f"{LIST}: '{' '.join(row)}' is not '<Dist::Name> <version>'")
        name, version = row
        entry = entry_for(name, version)
        if entry is None:
            return fail(f"{name} {version} is in neither index")
        pin(name, entry)
        # Resolve the closure from the pinned version's own META.
        saved = index.dists.get(name)
        index.dists[name] = entry
        deps, unresolved = index.closure(name)
        if saved is not None:
            index.dists[name] = saved
        if unresolved:
            return fail(f"{name}: unresolved dependencies {unresolved}")
        for dep in deps:
            if dep not in pins:
                pin(dep, index.dists[dep])
        workloads.append({"dist": name, "deps": deps})

    lock = {"comment": "generated by scripts/pgo-workloads.py lock; do not edit",
            "workloads": workloads, "tarballs": dict(sorted(pins.items())),
            "heldout_roots": sorted(heldout_roots()), "heldout": sorted(heldout)}
    with open(LOCK, "w", encoding="utf-8") as fh:
        json.dump(lock, fh, indent=1, sort_keys=True)
        fh.write("\n")
    print(f"wrote {os.path.relpath(LOCK, REPO)}: {len(workloads)} workloads, "
          f"{len(pins)} tarballs, {len(heldout)} held-out distributions")
    return check(lock)


def check(lock: dict) -> int:
    errors = []
    listed = {row[0]: row[1] for row in read_list(LIST) if len(row) == 2}
    locked = {w["dist"]: lock["tarballs"].get(w["dist"], {}).get("version")
              for w in lock["workloads"]}
    if listed != locked:
        errors.append(f"the lock does not match {os.path.relpath(LIST, REPO)} "
                      f"(listed {listed}, locked {locked}); run scripts/pgo-workloads.py lock")
    heldout = set(lock["heldout"])
    for name in sorted(set(lock["tarballs"]) & heldout):
        errors.append(f"{name} is in the PGO corpus but a benchmark loads it (held out)")
    missing = sorted(heldout_roots() - set(lock["heldout_roots"]))
    if missing:
        errors.append(f"benchmarks or {os.path.relpath(HELDOUT, REPO)} name modules the lock's "
                      f"held-out set predates ({', '.join(missing)}); run scripts/pgo-workloads.py lock")
    for msg in errors:
        print(f"pgo-workloads: {msg}", file=sys.stderr)
    return 1 if errors else 0


def cmd_check(_args) -> int:
    with open(LOCK, encoding="utf-8") as fh:
        return check(json.load(fh))


def sandbox_works() -> bool:
    import subprocess

    import ecosystem_common as eco

    if not eco.have_bwrap():
        return False
    probe = ["bwrap", "--unshare-all", "--ro-bind", "/", "/", "--dev", "/dev",
             "--proc", "/proc", "--die-with-parent", "true"]
    return subprocess.run(probe, stdout=subprocess.DEVNULL,
                          stderr=subprocess.DEVNULL).returncode == 0


def cmd_run(args) -> int:
    """Lay the corpus out and run every test file under `args.bin`, sandboxed.

    Exit 0 when the corpus ran (at most half the files failing), 3 when no
    working bwrap sandbox exists (the caller trains without the corpus), 1
    otherwise. Test results do not matter for the profile; a majority of
    failures means the corpus did not really run.
    """
    import subprocess
    import tempfile
    from concurrent.futures import ThreadPoolExecutor

    import ecosystem_common as eco

    if not sandbox_works() and os.environ.get("PGO_WORKLOADS_UNSANDBOXED") != "1":
        print("pgo-workloads: bwrap is missing or does not work here", file=sys.stderr)
        return 3
    unsandboxed = not sandbox_works()
    work_dir = os.path.abspath(args.dir)
    eco.rmtree(work_dir)
    os.makedirs(work_dir)
    plan = list(lay_out(work_dir))
    if not plan:
        return fail("the corpus has no test files")
    os.makedirs(args.profile_dir, exist_ok=True)
    homes = tempfile.mkdtemp(prefix="pgo-home-")

    def run_one(item) -> bool:
        root, libs, test = item
        cmd = ["timeout", str(args.limit), os.path.abspath(args.bin)]
        for lib in libs:
            cmd += ["-I", lib]
        cmd.append(test)
        if not unsandboxed:
            home = tempfile.mkdtemp(dir=homes)
            # Real paths: bwrap cannot bind onto a path that runs through a
            # symlink (a target/ symlinked to a shared build directory).
            cmd = eco.sandbox_wrap(cmd, os.path.realpath(root), home,
                                   writable=(os.path.realpath(root),
                                             os.path.realpath(args.profile_dir)))
        result = subprocess.run(cmd, cwd=root, stdin=subprocess.DEVNULL,
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        return result.returncode == 0

    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        passed = sum(pool.map(run_one, plan))
    eco.rmtree(homes)
    eco.rmtree(work_dir)
    failed = len(plan) - passed
    print(f"pgo-workloads: {failed} of {len(plan)} module-workload files did not pass"
          f"{' (unsandboxed)' if unsandboxed else ''}", file=sys.stderr)
    return 1 if failed * 2 > len(plan) else 0


def cmd_fetch(args) -> int:
    """Extract the pinned corpus under args.dir and print one line per test
    file: `<dist root>\\t<-I list, space separated>\\t<test path>`."""
    try:
        for root, libs, test in lay_out(os.path.abspath(args.dir)):
            print(f"{root}\t{' '.join(libs)}\t{test}")
    except LockError as e:
        return fail(str(e))
    return 0


class LockError(Exception):
    pass


def lay_out(work_dir: str):
    """Extract every pinned tarball under `work_dir` (digests verified) and
    yield `(dist root, -I list, test path relative to the root)` per test file."""
    import ecosystem_common as eco

    with open(LOCK, encoding="utf-8") as fh:
        lock = json.load(fh)
    cache = os.path.join(eco.CACHE_DIR, "tarballs")
    roots = {}
    for name, pin in lock["tarballs"].items():
        tarball = eco.fetch_tarball(pin["url"], cache)
        digest = sha256_of(tarball)
        if digest != pin["sha256"]:
            os.unlink(tarball)
            raise LockError(f"{name}: tarball digest {digest} differs from the lock's {pin['sha256']}")
        dest = os.path.join(work_dir, name.replace("::", "--"))
        eco.rmtree(dest)
        root = eco.extract_dist(tarball, dest)
        if root is None:
            raise LockError(f"{name}: no META6.json in {pin['url']}")
        roots[name] = root
    for work in lock["workloads"]:
        libs = []
        for name in [work["dist"], *work["deps"]]:
            overlay = eco.provides_overlay(roots[name], os.path.join(roots[name], ".pgo-overlay"))
            if overlay:
                libs.append(overlay)
            libs.append(os.path.join(roots[name], "lib"))
        root = roots[work["dist"]]
        for test in eco.find_test_files(root):
            yield root, libs, os.path.relpath(test, root)


def fail(msg: str) -> int:
    print(f"pgo-workloads: {msg}", file=sys.stderr)
    return 1


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    sub.add_parser("lock").set_defaults(func=cmd_lock)
    sub.add_parser("check").set_defaults(func=cmd_check)
    p = sub.add_parser("fetch")
    p.add_argument("dir")
    p.set_defaults(func=cmd_fetch)
    p = sub.add_parser("run")
    p.add_argument("--bin", required=True, help="the (instrumented) mutsu to train")
    p.add_argument("--dir", required=True, help="scratch directory for the corpus")
    p.add_argument("--profile-dir", required=True,
                   help="where LLVM_PROFILE_FILE writes (writable inside the sandbox)")
    p.add_argument("--jobs", type=int, default=os.cpu_count() or 1)
    p.add_argument("--limit", type=int, default=60, help="seconds per test file")
    p.set_defaults(func=cmd_run)
    args = ap.parse_args()
    return args.func(args)


if __name__ == "__main__":
    sys.exit(main())
