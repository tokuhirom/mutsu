#!/usr/bin/env python3
"""Read and write the bench histories on the `bench-data` branch.

The bench CI (.github/workflows/bench.yml) records three series on the
`bench-data` branch, each split into one file per calendar month (UTC):

    wall/YYYY-MM.tsv[.gz]     wall clock, with the rakudo / rakupp ratios
    det/YYYY-MM.tsv[.gz]      callgrind instruction + heap allocation counts
    runners/YYYY-MM.tsv[.gz]  the host CPU of each bench run
    rakupp-suite/YYYY-MM.tsv[.gz]
                              Raku++'s own benchmark kernels, timed daily on
                              mutsu, Rakudo and Raku++ (the wall columns)

Every file starts with its own header line. Only the current month's file is
plain `.tsv` and only it is ever appended to; the first write in a new month
gzips every earlier month (`archive`), and an archived month is never
rewritten. A row lands in the file of the month it was *appended* in, which is
its `date` column's month except for a run that straddles midnight at the end
of a month.

Until the layout was introduced the series were three ever-growing files at
the branch root (`bench-history.tsv`, `bench-det-history.tsv`,
`bench-runners.tsv`); `migrate` converts them, and also absorbs such a file if
a bench run started before the switch recreates it afterwards.

Reading (any series, both `.tsv` and `.tsv.gz`, oldest row first):

    git fetch origin bench-data
    python3 scripts/bench-data.py cat wall                  # all of it
    python3 scripts/bench-data.py cat det --since 2026-11   # recent months only
    python3 scripts/bench-data.py cat wall --dir path/to/bench-data-checkout

`cat` prints one header (the newest file's) and then every row; rows written
before a column existed simply have fewer fields, as they always had.

Writing (bench.yml's append step, in a checkout of the branch):

    bench-data.py migrate --dir D
    printf '...rows...' | bench-data.py append wall --dir D --header "$HEADER"
    bench-data.py archive --dir D

`self-test` exercises all of the above on a scratch directory.
"""

import argparse
import datetime
import gzip
import os
import re
import subprocess
import sys
import tempfile

# series -> the root file it was kept in before the monthly layout.
SERIES = {
    "wall": "bench-history.tsv",
    "det": "bench-det-history.tsv",
    "runners": "bench-runners.tsv",
    # Added after the monthly layout: it never had a root file.
    "rakupp-suite": None,
}

MONTH_FILE = re.compile(r"^(\d{4}-\d{2})\.tsv(\.gz)?$")
MONTH_OF_ROW = re.compile(r"^(\d{4}-\d{2})-\d{2}T")

README = """\
# bench-data

Written by `.github/workflows/bench.yml` on `tokuhirom/mutsu`; read it with
`scripts/bench-data.py` (on `main`), which documents the layout:

- `wall/YYYY-MM.tsv` -- wall clock, with the rakudo / rakupp ratios
- `det/YYYY-MM.tsv` -- callgrind instruction + heap allocation counts
- `runners/YYYY-MM.tsv` -- the host CPU of each bench run
- `rakupp-suite/YYYY-MM.tsv` -- Raku++'s own benchmark kernels, daily, on
  mutsu, Rakudo and Raku++ (the wall columns)

One file per UTC month, each with its own header line. Only the current month
is plain `.tsv` and appended to; finished months are `.tsv.gz` and never
rewritten. `docs/benchmarks.md` describes the columns.
"""


def die(msg):
    sys.exit(f"bench-data: {msg}")


def this_month():
    return datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m")


def gz_bytes(data):
    # mtime=0 and no file name: the same rows always compress to the same
    # blob, so re-running an archive step can never produce a spurious diff.
    return gzip.compress(data, compresslevel=9, mtime=0)


class DirSource:
    def __init__(self, root):
        self.root = root

    def listdir(self, sub):
        path = os.path.join(self.root, sub)
        return sorted(os.listdir(path)) if os.path.isdir(path) else []

    def exists(self, rel):
        return os.path.isfile(os.path.join(self.root, rel))

    def read(self, rel):
        with open(os.path.join(self.root, rel), "rb") as f:
            return f.read()


class RefSource:
    """A git ref, read without a checkout (`git ls-tree` / `git cat-file`)."""

    def __init__(self, ref):
        self.ref = ref
        try:
            out = subprocess.run(
                ["git", "ls-tree", "-r", "--name-only", ref],
                check=True, capture_output=True, text=True).stdout
        except subprocess.CalledProcessError as e:
            die(f"cannot read {ref}: {e.stderr.strip()} "
                f"(run `git fetch origin bench-data` first)")
        self.paths = set(out.splitlines())

    def listdir(self, sub):
        pre = sub + "/"
        return sorted(p[len(pre):] for p in self.paths
                      if p.startswith(pre) and "/" not in p[len(pre):])

    def exists(self, rel):
        return rel in self.paths

    def read(self, rel):
        return subprocess.run(["git", "cat-file", "blob", f"{self.ref}:{rel}"],
                              check=True, capture_output=True).stdout


def month_files(src, series):
    """[(month, name, compressed)] in month order; refuses a month that is
    present both plain and gzipped, which no writer may leave behind."""
    seen = {}
    for name in src.listdir(series):
        m = MONTH_FILE.match(name)
        if not m:
            continue
        if m.group(1) in seen:
            die(f"{series}/{m.group(1)} exists both as .tsv and .tsv.gz")
        seen[m.group(1)] = (name, bool(m.group(2)))
    return [(mo, *seen[mo]) for mo in sorted(seen)]


def read_text(src, rel, compressed):
    data = src.read(rel)
    return (gzip.decompress(data) if compressed else data).decode("utf-8")


def split_header(text):
    lines = text.splitlines()
    if not lines or not lines[0].startswith("date\t"):
        return None, [l for l in lines if l]
    return lines[0], [l for l in lines[1:] if l]


def read_series(src, series, since=None):
    """(header, rows) over every month file plus a legacy root file."""
    header, rows = None, []
    for month, name, compressed in month_files(src, series):
        if since and month < since:
            continue
        h, r = split_header(read_text(src, f"{series}/{name}", compressed))
        header = h or header
        rows.extend(r)
    legacy = SERIES[series]
    if legacy and src.exists(legacy):
        # Before `migrate` the whole history; after it, the rows a bench run
        # from before the switch appended to a file it recreated.
        h, r = split_header(read_text(src, legacy, False))
        if since:
            r = [l for l in r if (MONTH_OF_ROW.match(l) or [None, "9999"])[1] >= since]
        header = header or h
        rows.extend(r)
    return header, rows


# ---------------------------------------------------------------- writers

def write_header(path, header):
    """Create `path` with `header`, or check an existing file's header. A
    header that only gained trailing columns is updated in place: the file is
    the current month's, so rewriting its first line rewrites no finished
    month, and older rows keep reading as having no such field."""
    if not os.path.exists(path):
        with open(path, "w", encoding="utf-8") as f:
            f.write(header + "\n")
        return
    with open(path, encoding="utf-8") as f:
        text = f.read()
    first, _, rest = text.partition("\n")
    if first == header:
        return
    if header.startswith(first + "\t"):
        with open(path, "w", encoding="utf-8") as f:
            f.write(header + "\n" + rest)
        return
    die(f"{path}: header {first!r} does not match {header!r}; "
        f"only appending columns at the end is supported")


def append_rows(root, series, header, rows, month):
    d = os.path.join(root, series)
    os.makedirs(d, exist_ok=True)
    if os.path.exists(os.path.join(d, f"{month}.tsv.gz")):
        die(f"{series}/{month} is already archived; refusing to append to it")
    path = os.path.join(d, f"{month}.tsv")
    write_header(path, header)
    with open(path, "a", encoding="utf-8") as f:
        for row in rows:
            if row.strip():
                f.write(row.rstrip("\n") + "\n")


def archive(root, month):
    """Gzip every month before `month`. Returns the files archived."""
    done = []
    for series in SERIES:
        for mo, name, compressed in month_files(DirSource(root), series):
            if compressed or mo >= month:
                continue
            plain = os.path.join(root, series, name)
            with open(plain, "rb") as f:
                data = f.read()
            packed = gz_bytes(data)
            if gzip.decompress(packed) != data:
                die(f"{plain}: gzip round trip failed")
            with open(plain + ".gz", "wb") as f:
                f.write(packed)
            os.remove(plain)
            done.append(f"{series}/{name}.gz")
    return done


def migrate(root, month):
    """Convert legacy root files into the monthly layout. Idempotent: with no
    legacy file left it does nothing."""
    notes = []
    for series, legacy in SERIES.items():
        if legacy is None:
            continue
        lpath = os.path.join(root, legacy)
        if not os.path.isfile(lpath):
            continue
        with open(lpath, encoding="utf-8") as f:
            header, rows = split_header(f.read())
        if header is None:
            die(f"{legacy} has no header line")
        if month_files(DirSource(root), series):
            # Layout exists: a run that started before the switch recreated
            # the root file. Its rows are recent, and earlier months may be
            # archived, so they all go to the current month.
            append_rows(root, series, header, rows, month)
            notes.append(f"{legacy}: {len(rows)} late rows -> {series}/{month}.tsv")
        else:
            by_month = {}
            for row in rows:
                m = MONTH_OF_ROW.match(row)
                if not m:
                    die(f"{legacy}: row without a date: {row[:80]!r}")
                # Never into a future month: a clock skew must not create a
                # file the archive step would treat as current.
                by_month.setdefault(min(m.group(1), month), []).append(row)
            for mo in sorted(by_month):
                append_rows(root, series, header, by_month[mo], mo)
            notes.append(f"{legacy}: {len(rows)} rows -> {series}/ "
                         f"({', '.join(sorted(by_month))})")
        os.remove(lpath)
    if notes:
        readme = os.path.join(root, "README.md")
        if not os.path.exists(readme):
            with open(readme, "w", encoding="utf-8") as f:
                f.write(README)
    return notes


# ---------------------------------------------------------------- self-test

def self_test():
    def rows_of(root, series):
        return read_series(DirSource(root), series)

    with tempfile.TemporaryDirectory() as root:
        H = "date\tcommit\tbenchmark\tinstructions\ttoolchain\tallocations"
        legacy = [H.rsplit("\t", 1)[0] + "\tallocations",
                  "2026-10-31T23:00:00Z\taaa\tx\t1\tr",       # pre-column row
                  "2026-11-01T01:00:00Z\tbbb\tx\t2\tr\t5",
                  "2026-11-30T23:59:59Z\tccc\tx\t3\tr\t6"]
        with open(os.path.join(root, "bench-det-history.tsv"), "w") as f:
            f.write("\n".join(legacy) + "\n")
        before = rows_of(root, "det")
        assert before == (H, legacy[1:]), before
        notes = migrate(root, "2026-11")
        assert notes and not os.path.exists(os.path.join(root, "bench-det-history.tsv"))
        assert sorted(os.listdir(os.path.join(root, "det"))) == ["2026-10.tsv", "2026-11.tsv"]
        assert migrate(root, "2026-11") == [], "migrate is not idempotent"
        assert archive(root, "2026-11") == ["det/2026-10.tsv.gz"]
        assert archive(root, "2026-11") == []
        assert rows_of(root, "det") == before
        blob = open(os.path.join(root, "det", "2026-10.tsv.gz"), "rb").read()

        # A new month: the previous one is archived, the reader spans both.
        append_rows(root, "det", H, ["2026-12-01T00:00:01Z\tddd\tx\t4\tr\t7"], "2026-12")
        assert archive(root, "2026-12") == ["det/2026-11.tsv.gz"]
        assert rows_of(root, "det")[1] == legacy[1:] + ["2026-12-01T00:00:01Z\tddd\tx\t4\tr\t7"]
        assert open(os.path.join(root, "det", "2026-10.tsv.gz"), "rb").read() == blob
        assert read_series(DirSource(root), "det", since="2026-12")[1][0].startswith("2026-12")

        # A pre-switch run recreates the legacy file after the migration.
        with open(os.path.join(root, "bench-det-history.tsv"), "w") as f:
            f.write(H + "\n2026-12-01T00:00:02Z\teee\tx\t5\tr\t8\n")
        assert rows_of(root, "det")[1][-1].startswith("2026-12-01T00:00:02Z")
        migrate(root, "2026-12")
        assert rows_of(root, "det")[1][-2:] == ["2026-12-01T00:00:01Z\tddd\tx\t4\tr\t7",
                                                "2026-12-01T00:00:02Z\teee\tx\t5\tr\t8"]

        # An archived month refuses appends; a header may only grow at the end.
        for bad in (lambda: append_rows(root, "det", H, ["r"], "2026-11"),
                    lambda: append_rows(root, "det", "date\tother", ["r"], "2026-12")):
            try:
                bad()
            except SystemExit:
                pass
            else:
                raise AssertionError("expected a refusal")
        append_rows(root, "det", H + "\tnew", [], "2026-12")
        assert rows_of(root, "det")[0] == H + "\tnew"
    print("bench-data: self-test ok")


# ---------------------------------------------------------------- CLI

def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)

    c = sub.add_parser("cat", help="print one series, oldest row first")
    c.add_argument("series", choices=sorted(SERIES))
    g = c.add_mutually_exclusive_group()
    g.add_argument("--ref", default="origin/bench-data",
                   help="git ref to read (default: origin/bench-data)")
    g.add_argument("--dir", help="a checkout of the branch instead of a ref")
    c.add_argument("--since", metavar="YYYY-MM",
                   help="only months from this one on (skips reading older archives)")
    c.add_argument("-o", "--output", help="write here instead of stdout")

    a = sub.add_parser("append", help="append stdin rows to the current month")
    a.add_argument("series", choices=sorted(SERIES))
    a.add_argument("--dir", required=True)
    a.add_argument("--header", required=True)
    a.add_argument("--month", default=None, help=argparse.SUPPRESS)

    for name in ("migrate", "archive"):
        p = sub.add_parser(name)
        p.add_argument("--dir", required=True)
        p.add_argument("--month", default=None, help=argparse.SUPPRESS)

    sub.add_parser("self-test")
    args = ap.parse_args()

    if args.cmd == "self-test":
        self_test()
    elif args.cmd == "cat":
        src = DirSource(args.dir) if args.dir else RefSource(args.ref)
        header, rows = read_series(src, args.series, args.since)
        if header is None and not rows:
            die(f"no {args.series} history in {args.dir or args.ref}")
        out = open(args.output, "w", encoding="utf-8") if args.output else sys.stdout
        try:
            if header:
                out.write(header + "\n")
            for row in rows:
                out.write(row + "\n")
        except BrokenPipeError:
            pass
        finally:
            if args.output:
                out.close()
    elif args.cmd == "append":
        append_rows(args.dir, args.series, args.header, sys.stdin.read().splitlines(),
                    args.month or this_month())
    elif args.cmd == "migrate":
        for note in migrate(args.dir, args.month or this_month()):
            print(f"migrated {note}")
    elif args.cmd == "archive":
        for name in archive(args.dir, args.month or this_month()):
            print(f"archived {name}")


if __name__ == "__main__":
    main()
