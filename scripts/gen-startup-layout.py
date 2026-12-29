#!/usr/bin/env python3
"""Generate (or check) linker/startup-text.list, the startup text layout (#19197).

The layout gathers the functions a short program executes into one output
section in front of `.text`, so a short program faults in a few dozen 64 KiB
windows of mutsu's code instead of ~400 (see `build.rs`, which makes the linker
script from the list).

  scripts/gen-startup-layout.py            # regenerate from target/release/mutsu
  scripts/gen-startup-layout.py --check    # how much of the file still matches

How it is generated: each workload below runs under callgrind with
`--dump-instr=yes`, every executed instruction address in the mutsu binary is
mapped to its symbol with `nm`, and each symbol becomes one line (`build.rs`
turns it into input-section patterns: rustc emits one section per function).

The patterns are hash-free so the file survives rebuilds: a v0 crate
disambiguator (`Cs<hash>_`) depends on the toolchain, the package version and
the feature set, and an `.llvm.<hash>` suffix on a promoted local symbol
changes with any edit to its codegen unit, so both become `*`. Anything else
that drifts (a renamed or removed function) only stops matching, and an
unmatched pattern is ignored by the linker. Regenerate when `--check` reports
that a large share of the patterns has stopped matching, or after a change that
moves start-up work into new functions.

Generate from an optimized build of the default features made the way CI makes
it (`CARGO_PROFILE_RELEASE_INCREMENTAL=false cargo build --release`): an
incremental build splits the crate into many more codegen units, so it carries
more per-unit copies of inlined helpers than the shipped binary. Give a
profile-guided build (`scripts/pgo-build.sh`, or a released binary) as well:
that is what users and the bench series run.
"""

import argparse
import bisect
import os
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ProcessPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_BINARY = os.path.join(ROOT, "target", "release", "mutsu")
DEFAULT_OUTPUT = os.path.join(ROOT, "linker", "startup-text.list")
# A longer name is cut here and ends in `*`: generic instances have names of
# several hundred characters, and the start tells nearly all of them apart.
MAX_NAME = 110

# A pattern matching more functions than this is a family of per-codegen-unit
# copies, not one function (see `generate`). It stays out unless all the copies
# together are small.
MAX_COPIES = 4
MAX_COPIES_BYTES = 16 * 1024

# What start-up means here: the empty program and `bench-startup`, each with
# the JIT off (the interpreter series) and in its default mode.
GROUP_TITLES = [
    "what every program runs",
    "what short scripts run besides",
    "what a script that loads a module runs besides",
    "what the JIT adds",
]

# Scripts that use what most short scripts do.
SHORT_SCRIPTS = ["string-concat", "method-call", "bench-class", "hash-access"]

# A test file: the commonest script that loads a module. Its routines, `is` and
# the rest, bring in the call paths and the loading of precompiled code.
TEST_SCRIPT = r"""
use Test;
plan 6;
class P { has $.x; method twice(--> Int) { $!x * 2 } }
multi area(Int $a, Int $b = 2) { $a * $b }
multi area(Str $s) { $s.chars }
my @a = (^20).map({ $_ * 3 }).grep(* %% 2);
is @a.elems, 10, 'elements';
is-deeply @a.sort({ -$_ })[^3], (54, 48, 42), 'sorted';
ok area(3) == 6 && area('abc') == 3, 'multis';
isa-ok P.new(x => 4).twice, Int;
like @a.join(','), /^ \d+ [',' \d+]* $/, 'joined';
is reduce({ $^a + $^b }, |@a), 270, 'reduced';
"""

# In groups, in the order their functions are laid out: what every program runs
# comes first and stays dense, then what a short script with subs, classes and
# loops runs besides, then what loading and calling a module takes, then what
# the JIT adds.
WORKLOADS = [
    [
        (["-e", ""], {"MUTSU_JIT": "off"}),
        (["-e", ""], {}),
        (["benchmarks/bench-startup.raku"], {"MUTSU_JIT": "off"}),
        (["benchmarks/bench-startup.raku"], {}),
    ],
    [
        ([f"benchmarks/{name}.raku"], {"MUTSU_JIT": "off", "BENCH_DET": "1"})
        for name in SHORT_SCRIPTS
    ],
    [
        (["-e", TEST_SCRIPT], {"MUTSU_JIT": "off"}),
        (["-e", TEST_SCRIPT], {}),
        (["benchmarks/bench-ripemd-rounds.raku"], {"MUTSU_JIT": "off", "BENCH_DET": "1"}),
        (["benchmarks/bench-json-fast.raku"], {"MUTSU_JIT": "off", "BENCH_DET": "1"}),
    ],
    [([f"benchmarks/{name}.raku"], {"BENCH_DET": "1"}) for name in SHORT_SCRIPTS],
]


def text_symbols(binary):
    """(address, size, mangled name) of every defined function, sorted."""
    out = subprocess.run(
        ["nm", "-S", "--defined-only", binary], capture_output=True, text=True, check=True
    ).stdout
    syms = []
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 4 and parts[2] in "tTwW":
            syms.append((int(parts[0], 16), int(parts[1], 16), parts[3]))
    syms.sort()
    return syms


def executed_addresses(binary, cg_out, main_addr):
    """Instruction addresses executed inside `binary`, from a callgrind dump,
    as addresses in the binary's own (`nm`) address space."""
    target = os.path.realpath(binary)
    named = set()
    unnamed = set()
    main_min = None
    ob = None
    fn = None
    with open(cg_out) as f:
        for line in f:
            if line.startswith("ob="):
                ob = line[3:].strip()
            elif line.startswith("fn="):
                fn = line[3:].strip()
            elif line.startswith("0x"):
                addr = int(line.split(None, 1)[0], 16)
                if ob == "???":
                    unnamed.add(addr)
                    if fn == "main":
                        main_min = addr if main_min is None else min(main_min, addr)
                elif ob is not None and os.path.realpath(ob) == target:
                    named.add(addr)
    # Valgrind does not recognise a binary whose executable segment holds more
    # than `.text` -- i.e. one already built with this layout -- as an object:
    # its code comes out under `ob=???` at absolute (load-biased) addresses.
    # The C `main`'s entry gives the bias. Other `???` code (JIT output, the
    # vDSO) maps to no symbol and is dropped by the caller.
    if main_min is not None:
        bias = main_min - main_addr
        named |= {a - bias for a in unnamed}
    return named


def run_workloads(binary, main_addr):
    """The addresses each group of `WORKLOADS` executes in `binary`."""
    os.makedirs(os.path.join(ROOT, "tmp"), exist_ok=True)
    with tempfile.TemporaryDirectory(dir=os.path.join(ROOT, "tmp")) as tmp:
        with ProcessPoolExecutor(max_workers=os.cpu_count()) as pool:
            groups = [
                [
                    pool.submit(run_workload, binary, main_addr, os.path.join(tmp, f"{g}.{i}"), *w)
                    for i, w in enumerate(group)
                ]
                for g, group in enumerate(WORKLOADS)
            ]
            return [set().union(*(run.result() for run in runs)) for runs in groups]


def run_workload(binary, main_addr, cg_out, args, extra_env):
    env = dict(os.environ, **extra_env)
    cmd = [binary, *args]
    quiet = {"env": env, "cwd": ROOT, "stdout": subprocess.DEVNULL, "check": True}
    # Warm the module precompilation cache first (perf-tuning skill §0).
    subprocess.run(cmd, **quiet)
    subprocess.run(
        [
            "valgrind",
            "--tool=callgrind",
            "--dump-instr=yes",
            "--compress-pos=no",
            "--compress-strings=no",
            "--cache-sim=no",
            "--branch-sim=no",
            f"--callgrind-out-file={cg_out}",
            *cmd,
        ],
        stderr=subprocess.DEVNULL,
        **quiet,
    )
    return executed_addresses(binary, cg_out, main_addr)


def pattern_for(symbol):
    """The hash-free input-section pattern that matches `symbol`'s section, in
    its plain `.text.` form."""
    suffix = ""
    m = re.fullmatch(r"(.*)\.llvm\.\d+", symbol)
    if m:
        symbol, suffix = m.group(1), "*"
    if symbol.startswith("_R"):
        symbol = re.sub(r"Cs[0-9A-Za-z]+_", "Cs*_", symbol)
    return ".text." + symbol + suffix


def read_patterns(path):
    with open(path) as f:
        lines = [line.strip() for line in f]
    return [".text." + line for line in lines if line and not line.startswith("#")]


class FunctionNames:
    """The hash-free names of a binary's functions. They compare by their
    literal text, so what a pattern matches is one range of the sorted list."""

    def __init__(self, syms):
        self.sized = sorted((pattern_for(name), size) for _, size, name in syms)
        self.names = [name for name, _ in self.sized]

    def copies(self, p):
        """The sizes of the functions pattern `p` matches."""
        cut = len(p) == MAX_NAME + len(".text.") + 1 and p.endswith("*")
        key = p[:-1] if cut else p
        lo = hi = bisect.bisect_left(self.names, key)
        while hi < len(self.names) and (
            self.names[hi].startswith(key) if cut else self.names[hi] == key
        ):
            hi += 1
        return [size for _, size in self.sized[lo:hi]]

    def few_copies(self, p):
        sizes = self.copies(p)
        return len(sizes) <= MAX_COPIES or sum(sizes) <= MAX_COPIES_BYTES


def startup_patterns(binary):
    """The patterns of the functions the workloads execute in `binary`, each
    with the first group that does."""
    syms = text_symbols(binary)
    starts = [s[0] for s in syms]
    main_addr = next(a for a, _, name in syms if name == "main")
    group_of = {}
    for group, addrs in enumerate(run_workloads(binary, main_addr)):
        for addr in addrs:
            i = bisect.bisect_right(starts, addr) - 1
            if i >= 0 and syms[i][0] <= addr < syms[i][0] + max(syms[i][1], 1):
                # LLVM merges functions with the same code: one of the names at
                # this address is the section's, the others are aliases.
                first = bisect.bisect_left(starts, syms[i][0])
                last = bisect.bisect_right(starts, syms[i][0])
                for _, _, name in syms[first:last]:
                    group_of.setdefault(pattern_for(name), group)
    pats = sorted(group_of)
    # A function inlined into many codegen units has one local copy per unit
    # (`<Stmt as Clone>::clone` had ~150, 2.6 MB), and its hash-free pattern
    # matches every copy: start-up runs one or two of them, and the rest
    # spread the section over ~10 MB of code start-up never touches (#19798).
    # Such a pattern is left out; its executed copy stays where it is.
    names = FunctionNames(syms)

    kept = {}
    dropped = 0
    for p in pats:
        group = group_of[p]
        cut = p[: MAX_NAME + len(".text.")]
        if len(cut) + 1 < len(p) and names.few_copies(cut + "*"):
            p = cut + "*"
        elif not names.few_copies(p):
            dropped += 1
            continue
        kept[p] = min(group, kept.get(p, group))
    print(
        f"{binary}: {len(pats)} executed functions -> {len(kept)} patterns "
        f"({dropped} left out: too many copies)"
    )
    return kept, names


def generate(args):
    # A plain release build and a profile-guided one inline differently, so each
    # has start-up functions the other lacks: the layout can serve both.
    group_of = {}
    binaries = [startup_patterns(binary) for binary in args.binary]
    for kept, _ in binaries:
        for p, group in kept.items():
            if all(names.few_copies(p) for _, names in binaries):
                group_of[p] = min(group, group_of.get(p, group))
    pats = sorted(group_of, key=lambda p: (group_of[p], p))
    with open(args.output, "w") as o:
        o.write(
            "# Startup text layout of the mutsu binary (#19197).\n"
            "# GENERATED by scripts/gen-startup-layout.py -- do not edit by hand.\n"
            "# crates/mutsu-cli/build.rs explains it. Each line is the symbol of one\n"
            "# function; `*` stands for a crate hash or the rest of a long name.\n"
        )
        for group, title in enumerate(GROUP_TITLES):
            o.write(f"# group {group}: {title}\n")
            for p in pats:
                if group_of[p] == group:
                    o.write(p.removeprefix(".text.") + "\n")
    print(f"{len(pats)} patterns in {args.output}")


def check(args):
    binary = args.binary[-1]
    pats = read_patterns(args.output)
    names = FunctionNames(text_symbols(binary))
    hits = [sizes for p in pats if (sizes := names.copies(p))]
    matched = len(hits)
    matched_bytes = sum(map(sum, hits))
    share = matched / len(pats) if pats else 0.0
    print(
        f"{matched}/{len(pats)} patterns ({share:.0%}) match a function in {binary}, "
        f"{matched_bytes / 1e6:.2f} MB of code"
    )
    return 0 if share >= args.min_share else 1


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument(
        "--binary",
        action="append",
        help=f"repeat it to serve several builds (default {DEFAULT_BINARY})",
    )
    ap.add_argument("--output", default=DEFAULT_OUTPUT)
    ap.add_argument("--check", action="store_true", help="report how many patterns still match")
    ap.add_argument(
        "--min-share",
        type=float,
        default=0.8,
        help="--check exits 1 below this share of matching patterns (default 0.8)",
    )
    args = ap.parse_args()
    args.binary = args.binary or [DEFAULT_BINARY]
    if args.check:
        return check(args)
    generate(args)
    return 0


if __name__ == "__main__":
    sys.exit(main())
