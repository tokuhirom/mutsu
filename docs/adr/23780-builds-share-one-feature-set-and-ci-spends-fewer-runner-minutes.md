# ADR-23780: Builds share one feature set, and CI spends fewer runner minutes before it spends more runners

- **Status**: Proposed (2026-12-25)
- **Issue**: [#23780](https://github.com/tokuhirom/mutsu/issues/23780)
- **Related**: [ADR-11581](11581-ci-runner-budget.md) (kept: one job builds the release binary and
  runs the suites), [ADR-0075](0075-make-test-runs-tap-on-release-binary.md),
  [ADR-22566](22566-evaluator-split-prims-and-vm-crates.md)

## Context

All numbers are from `main` in December 2026, on a 4-core container or the 4-core GitHub runner.

**Local.** `cargo build` straight after `cargo test --no-run` recompiles the `mutsu` crate and takes
**187 s**, although no file changed. The library asks for `regex-syntax` with seven features. The
dev-dependency `regex` asks for its defaults, which add `unicode-case` and others. Cargo unifies
features per command, so the two commands need two builds of `regex-syntax` and of everything above
it. An agent that alternates tests and runs of the binary pays this every time.

With `regex = { default-features = false, features = [<the library's seven>] }` in the three
manifests that name it, the same command takes **0.3 s**, and so does the next
`cargo test --no-run`. The test suite has not been run with this change yet.

A one-line edit in the evaluator costs 45 s. Type checking is about 2 s of that; the rest is code
generation, debug info and linking. A cold build spends 84 s in code generation with full debug
info and 28 s with `line-tables-only`.

**CI.** The longest job of a pull request, `test-suites`, takes 18 to 20 minutes:

| step | seconds |
| --- | ---: |
| release build | 533 |
| TAP tests (`prove t/`) | 208 |
| RakuAST `EVAL` ratchet (the same `t/` files, through `.AST`) | 203 |
| roast | 139 |
| bundled-library suites | 69 |

The suites do not need each other, so splitting the job would shorten the longest path by about six
minutes. That helps only while runners are free, and whether they are depends on the day:

- Over the pull requests of 12-18 to 12-24 the median wait for a runner was 0.
- On 12-25, with eight bug-fix threads, 18 CI jobs ran at every moment from 06:48 to 07:14 JST (the
  account's limit is 20, shared with the other workflows), 22 of the 30 unfinished CI runs were
  still waiting, and one job in ten waited seven minutes or more.

A pull request that changes code uses about 40 runner minutes, plus 13 for Miri when GC or value
code changes. Twenty runners can therefore finish at most about 30 such runs an hour. In that state
only the minutes per run matter: a split adds checkouts, downloads and an upload, and makes
everyone wait longer. In the same hour 16 superseded runs were cancelled after using 158 runner
minutes, roughly a quarter of what CI used while it was full.

## Decision

**D1. A dependency has one feature list.** Normal and dev builds of the workspace resolve every
shared dependency to the same features. `make checks` compares
`cargo tree --workspace -e normal,build` with `-e normal,build,dev` and fails when a package of the
first list has other features in the second. (Tried by hand: it names `regex-syntax` on today's
`main` and nothing with the fix.)

**D2. The dev profile writes line tables only** (`debug = "line-tables-only"`). Backtraces and
`gdb` breakpoints by file and line keep working. Reading a local variable in `gdb` needs
`CARGO_PROFILE_DEV_DEBUG=full`, which the `debugging` skill will say.

**D3. `test-suites` stays one job.** ADR-11581's reason holds again on busy days, and those are the
days when CI time hurts.

**D4. Runner minutes are cut first, in this order.**

1. The release build, the largest step. A CI-only profile that inherits `release` with a lower
   `opt-level` or more codegen units is measured as build plus suites. It is adopted if the sum
   falls by more than a minute and no test hits its time limit. The published binaries keep today's
   profile, and the release gate tests with that one.
2. The `EVAL` ratchet runs on a pull request only when the parser, the RakuAST layer, the compiler
   or its list changed. The runs on `main` and the release gate always run it. This saves 3.4
   minutes on the other pull requests.

**D5. Fewer superseded runs.** `cancel-in-progress` is already on for pull requests, so what is left
is not to push early. The ticket workflow will say: push when the local gate has passed, collect
review fixes into one push, and do not merge `main` into a branch only to be up to date.

**D6. Load is reported.** A script prints, for recent runs, the wait for a runner by hour, the
runner minutes per run and the share spent on cancelled runs. A later proposal to split jobs starts
from a week of it.

## Consequences

- Alternating `cargo test` and `cargo build` stops costing three minutes.
- Item 2 of D4 takes about 8% off a pull request that does not touch the front end; on a full day
  that is room for two or three more runs an hour. The gain of item 1 is unknown until measured.
- A regression of the `EVAL` ratchet caused from outside the front end is found on `main` after the
  merge, as `debug-tap` failures are since ADR-11581.
- `.github/` changes are CODEOWNERS paths, so D4 waits for the maintainer.

## Alternatives considered

- **Split `test-suites` into a build and three suites.** About 14 instead of 20 minutes on an idle
  day, slower for everyone on a busy one.
- **Split only when runners are free**, decided by the `changes` job at the start of each run. It
  would work, at the price of two graph shapes to maintain. Worth another look if busy days turn out
  to be rare.
- **Give some pull requests priority.** GitHub Actions has no priorities. A `concurrency` group can
  limit how many runs start but keeps only one waiting, and cancels the others.
- **Split the evaluator crate first (ADR-22566).** It is still wanted for layering and package
  size. It helps an edit little, because type checking is 2 s of the 45.
- **More or self-hosted runners.** ADR-11581 rejected both, for cost and for security.

## Open questions

- Whether `lint-configs` (5 minutes, four clippy configurations) could share a runner with
  `test-check` without making it the longest job.
