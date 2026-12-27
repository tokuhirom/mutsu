# ADR-23780: Builds share one feature set, and CI spends fewer runner minutes before it spends more runners

- **Status**: Accepted (2026-12-25, tokuhirom); amendment of 2026-12-27 (D3) Accepted (2026-12-28, tokuhirom)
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
`cargo test --no-run`. The Rust tests of the packages CI covers pass with it.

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
   *Measured on 2026-12-25 and not adopted:* on one CI runner the workspace crates take 670 s at
   level 3 and 643 s at level 2 (684 s and 666 s with the dependencies), which is under the minute
   (PR 23888). A local four-core container had shown 729 s and 599 s. More codegen units were not
   measured: the profile already uses the default of 16 on four cores.
2. The `EVAL` ratchet runs in full on a pull request only when the parser, the RakuAST layer, the
   compiler or the ratchet's own scripts changed. Every other pull request runs it on the `t/`
   files it adds, changes or lists, which takes seconds. Nearly every bug fix adds such a file, and
   a new file that fails this way must fail on its own pull request. The runs on `main` and the
   release gate always run the whole list. This saves about 3.4 minutes on the other pull requests.

**D5. Fewer runs.** `cancel-in-progress` is already on for pull requests, so what is left is how
often a branch is pushed and how many branches there are. The ticket workflow will say:

- small fixes go together, a few to a pull request, when they touch the same area or are each a few
  lines. Many small pull requests at once were the main cause of the full hour above;
- push when the local gate has passed, and collect review fixes into one push;
- do not merge `main` into a branch only to be up to date.

**D6. Load is reported.** A script prints, for recent runs, the wait for a runner by hour, the
runner minutes per run and the share spent on cancelled runs. A later proposal to split jobs starts
from a week of it.

## Consequences

- Alternating `cargo test` and `cargo build` stops costing three minutes.
- Item 2 of D4 takes about 8% off a pull request that does not touch the front end; on a full day
  that is room for two or three more runs an hour. Item 1 turned out to gain under half a minute.
- A change outside the front end that breaks the `EVAL` form of an *existing* file is found on
  `main` after the merge, as `debug-tap` failures are since ADR-11581.
- D4 changes `.github/` and D5 the skills, both CODEOWNERS paths, so they wait for the maintainer.
  D1 and D2 touch neither and go ahead as an ordinary pull request.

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

## Amendment (2026-12-27, Accepted 2026-12-28): the suites run in three jobs

This replaces D3 and the matching part of ADR-11581's amendment of 2026-10-03.

**Why now.** D3 kept one job to spare runner slots on busy days. Since then the job has grown into
its time limit: on 2026-12-27 three pull requests were cut off at 30 minutes with every finished
step green. From 12-14 to 12-27, with the speed of the runner divided out by the time roast takes,
the release build grew 1.26x and `prove t/` 1.43x (the Rust sources 1.2x, the tests 1.4x). The 90th
percentile of a green `test-suites` went from 22 to 29 minutes, about half a minute a day.

**Decision.** `build-release` builds the binary and hands it over as an artifact. `test-tap`
(`prove t/`), `test-ast` (the RakuAST ratchets and the site's snippets) and `test-roast` (roast and
the bundled-library suites) run on it side by side, each with its own 30-minute limit. The limit
then holds for a build or for one suite, not for their sum. The required check stays `test`.

**Cost.** Two more jobs are queued per run at the moment the build ends, and each repeats the
checkout and fetches the binary. On a day without free runners the three jobs may start late.
`scripts/ci-load.py` shows the wait.

**Not chosen, measured on one CI runner on 2026-12-27.** Without thin-local LTO the build takes
594 s instead of 780 s, but the suites use about 15% more CPU, which leaves 1 to 1.7 minutes, and the
tested binary moves further from the published one. 64 codegen units without LTO took 640 s. On a
local 4-core container `cargo build -j8` was no faster than `-j4`.
