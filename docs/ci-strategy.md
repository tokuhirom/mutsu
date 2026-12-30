# CI strategy

What CI runs when, why, what was tried, and what each change did. A change to CI starts here: read
"Not chosen" first, add an entry to the log, and fill in its result once it has run for a day.

- How the jobs are laid out: [ci-pipeline.md](ci-pipeline.md).
- The decisions in full: [ADR-10738](adr/10738-stress-runs-leave-the-pr-gate.md) (stress runs),
  [ADR-11581](adr/11581-ci-runner-budget.md) (runner budget),
  [ADR-19929](adr/19929-wasm-e2e-runs-on-prs-that-touch-its-inputs.md) (`wasm-e2e`),
  [ADR-23780](adr/23780-builds-share-one-feature-set-and-ci-spends-fewer-runner-minutes.md)
  (runner minutes, the split of the suites).
- Tests that fail now and then: [flaky-test-policy.md](flaky-test-policy.md).

## What runs when

| When | What | Why there |
| --- | --- | --- |
| Pull request | release build, `t/`, RakuAST ratchets, roast, bundled libraries, unit tests, clippy (four configurations), ledger checks | Each of them finds failures that nothing else finds |
| Pull request that touches it | Miri (GC and value code), `wasm-e2e` (its inputs), the whole `EVAL` ratchet (the front end) | Slow, and only such a change can break them |
| Last step of a pull request | the pull request merged into the `main` of that moment must compile (`cargo check`) | Two pull requests that are green alone can break `main` together |
| `main`, once an hour while there are merges | everything on a pull request, plus `debug-tap`, `wasm-e2e` and rustdoc | One run covers every merge since the last one |
| Nightly | GC and JIT stress, the ecosystem sweeps | Too long for a pull request, and rarely about the change in it |
| Release | everything, on the tagged commit | Nothing ships that some job has not passed |

A change that touches only documentation skips the builds.

## What the choices rest on

**An ordinary week is the baseline.** That is four to seven agent threads at once. 2026-12-16 to
12-20 was one: five threads, 88 merges a day, about 3,500 runner minutes a day of pull request runs,
and no test file that failed on three or more branches. 2026-12-25 to 12-27 was not: twice the usual
token budget and an extra reset gave about 230 merges a day. Numbers from those days below show how
CI fails under load; do not measure a change against them unless the "after" days were as busy.

**The suites run on a release build because a debug build runs them too slowly.** A debug run of a
heavy file takes about 3.3 times as long. So the cost to compare is the build plus the longest suite
job, since the suites run side by side: a build that saves two minutes and slows the longest suite
by one saves one.

**Runners are scarce, minutes are not.** The repository is public, so minutes are free, but the
account runs at most 20 jobs at a time. A pull request that builds costs about 50 runner minutes, and
about 230 were merged a day in the last week of December 2026. On a quiet day a job starts at once; on 2026-12-25
one in ten waited seven minutes or more.

**The build is the long pole.** On 2026-12-27 the release build took 10 minutes in the median,
`t/` 4, the `EVAL` ratchet 3, roast 2. Removing tests gains little.

**Failures are mostly in tests the pull request did not touch.** From 12-25 to 12-27 (UTC), 119 runs
failed in `t/`; in 101 of them every failing file was outside the pull request's diff, and in only
11 of those was a failing file in the directory of a test the pull request did touch.

**A broken `main` costs more than a red pull request.** In the same three (unusual) days one test file at a
time failed on 9 to 14 branches within 30 to 70 minutes, four times over, in 55 of the 215 failed
runs. Every pull request behind them had been green alone. The fixes of three name code merged just
before the window (`scope-shapes-our-scalar.t`, `qualified-types-of-a-called-scope.t`,
`nil-list-methods-with-arguments.t`); the fourth, `stack-depth-release-recursion.t`, has the same
shape and was not traced. No run on
`main` saw any of them, because none started in those windows.

**GitHub drops scheduled runs.** `cron: '23 * * * *'` started 11 runs in those three days instead of
72. So `ci-main-hourly.yml` starts a run at a merge when the last one is an hour old.

## Not chosen

| Idea | Why not | When |
| --- | --- | --- |
| Run only the tests near a change | It would miss most of the failures above | 2026-12-28 |
| CI on `main` at every push | A run is always in flight in front of the pull requests ([ADR-11581](adr/11581-ci-runner-budget.md)) | 2026-10-03, asked again 2026-12-28 |
| Rustdoc on pull requests | About 85 s each; a broken link can wait for the release, and `scripts/dev gate` checks it | 2026-12-27 (#24963) |
| Take `lint-configs` off pull requests | It runs beside longer jobs, so nobody waits less. It is 12% of the runner minutes, and it alone found a wasm-only and a no-JIT failure in three days | 2026-12-28 |
| Take Miri off pull requests | It already runs only for GC and value code (38% of the runs) | 2026-12-28 |
| `opt-level = 2` for the CI build | Under half a minute (#23888) | 2026-12-25 |
| More codegen units without LTO | 640 s for 64 units, 594 s for 16 | 2026-12-27 |
| `cargo build -j8` on four cores | No faster | 2026-12-27 |
| `-Zthreads=4` (rustc's parallel front end) | No faster on CI: 703 s against 691 s on one runner, 563 s against 541 s on another | 2026-12-28 |
| Keep rustc's incremental state between runs | On one CI runner, seven merges after the state was saved: 676 s against 855 s, both including the dependencies that CI already caches (about a minute). That leaves about 1.5 minutes after the download. The state is 1.3 GB compressed, and one saved every hour would push the other caches out of the 10 GB GitHub keeps | 2026-12-28 |
| `opt-level = 1` for our crates, no LTO | On a local container: build 641 s against at most 919 s (that run shared the machine with other work, so the gain is smaller), but `t/` takes 38% longer, roast 20%, the `EVAL` ratchet 6%. Build plus longest suite job gains 1.5 minutes at best, and the tests and `footprint` would no longer see the code that ships | 2026-12-28 |
| Split the `mutsu` crate to build faster ([ADR-22566](adr/22566-evaluator-split-prims-and-vm-crates.md)) | Estimated from `cargo build --timings`: only the crate's front end (174 of about 900 s) leaves cores idle, so a separate VM crate gains about 5%, and no split more than 15%. Still wanted for layering | 2026-12-28 |
| AST walkers that take `&mut dyn Visit`, so that each is compiled once and not once per visitor | 7.5% less LLVM IR in the `mutsu` crate, but the build time moves within the noise of the runners: 598 to 586 s and 813 to 793 s with the dependencies built, 602 to 612 s and 757 to 794 s from scratch. Compiling a script costs about 2% more instructions | 2026-12-28 |
| `cargo build -j6` or `-j8`, so that `mutsu` need not wait for the codegen of the smaller crates (it could start at 69 s and starts at 151 s) | Opposite results on two runners: 585, 636 and 621 s for 4, 6 and 8 jobs on one, 773, 737 and 732 s on the other | 2026-12-28 |
| GitHub's merge queue | Needs the repository to belong to an organization. It would stop the breakages above | open |
| Batched merges by our own script: every 30 minutes, merge the waiting pull requests into one branch, test it once, merge them together | See "Batched merges" below. Not worth it at 50 merges a day | 2026-12-28 |
| Self-hosted or paid runners | Cost and security ([ADR-11581](adr/11581-ci-runner-budget.md)) | 2026-10-03 |

A row is a record, not a ban. When what it rests on has changed, measure again and say so in the log.
The split below is such a case: it was rejected on 12-25 and adopted on 12-27.

### Batched merges

The one idea that stops two green pull requests from breaking `main` together, without an
organization. Estimated from the merge times of 12-25 to 12-27 (674 merges; the lower rates are random
samples of them), with a build and the suites at 18 minutes and 28 runner minutes a batch, one batch
at a time, one every 30 minutes at most:

| | 50 merges a day | 88 (five threads) | 120 | 230 (12-25 to 12-27) |
| --- | --- | --- | --- | --- |
| Pull requests in a batch | 1.4 | 2.0 | 2.6 | 4.8 |
| Runner minutes a day | 1,000 | 1,220 | 1,290 | 1,340 |
| Added wait for a merge, median | 28 min | 32 min | 33 min | 33 min |
| Times `main` broke without it | not seen yet | 0 in five days | not seen yet | 4 in three days |

At the ordinary pace a batch is two pull requests, and every merge waits half an hour to avoid
something that did not happen in the week looked at. Breakages should grow with the number of pairs
of pull requests in flight together, so much faster than the merges: from the four of 12-25 to 12-27
that makes 1 to 2 a week at 88 merges a day and 2 to 3 at 120. Build it when `main` breaks this way
more than twice a week, two weeks running; busy days alone are no reason. A batch that fails is
halved and tested again until the pull request at fault is out.

## How to review

```
scripts/ci-review.py 2026-12-25 2026-12-27   # what ran, what failed, whose tests (days in UTC)
scripts/ci-load.py --runs 300                # how long jobs waited for a runner
```

Compare days with a similar number of runs. The hosted runners differ by up to 2x in speed, so use
the median of a day, not single runs; to compare the size of the work across weeks, divide by the time
roast takes, which hardly changes. To compare two builds, run both in one job on one runner.

Review once a week, and add the week's numbers here when they differ from the ordinary column. The
numbers to watch, with the level that asks for a change:

| Number | Ordinary (12-16 to 12-20) | 2026-12-27 | 2026-12-28, after the split | Act when |
| --- | --- | --- | --- | --- |
| Creation of a run to its last job, green runs that build | median 19 to 22, p90 27 to 29 min | median 25.1, p90 31.8 min | median 18.1, p90 21.6 min | the median passes 25 |
| Longest job, p90 | 23.2 min of a limit of 30 | 28.0 min | 15.6 min (`miri`, 17 runs: 20.1) | it passes two thirds of its limit |
| Wait for a runner, p90 by hour | not read | 0 min | 0.1 min | it passes 5 for several hours |
| Test files that fail on three or more branches in one window | 0 in five days | 0 (4 in 12-25 to 12-27) | 0 | more than two a week, two weeks running: batched merges |

## Log

One entry per change, newest first. **Aim**: which number should move, and how far. **Before** and
**After**: the same number, with the days it was read on. **Verdict**: keep, revert or adjust, and
why. An entry without an "After" is open; whoever makes the next CI change fills it in first.

### 2026-12-30: pull requests that change the same place land one after the other

- **Aim.** Fewer breakages of `main` by two pull requests that were each green alone, without the
  half hour that batched merges would add to every merge. Only the overlapping ones wait, for about
  one CI run each.
- **Change.** `scripts/pr-overlap.py <n>` names the earlier open pull requests with a hunk within 20
  lines of one of this one's; the author lands after them, with CI run on the result (`AGENTS.md`,
  "PR workflow", step 3).
- **Before.** Of the 200 pull requests opened before 12-30 08:20 JST, 20 pairs (33 pull requests)
  were open together and overlapped. Tried on three past breakages, it names two: #24682 with #24710,
  and #24089 with #24109. It misses #23803 with #23814, which share no file: a test listed behaviour
  the other one changed. That kind needs batched merges or a merge queue.
- **After.** Open.

### 2026-12-28: a merge starts CI on `main` when the last run is an hour old

- **Aim.** A run on `main` at least every hour while there are merges, so that a broken `main` is
  seen within about 90 minutes instead of not at all. Expected cost: about 16 runs of 88 runner
  minutes at 50 merges a day (5% of what 20 runners can do in a day), and a job of a few seconds per
  merge.
- **Change.** `ci-main-hourly.yml`; the cron in `ci.yml` stays for the last merge before a quiet
  spell. `ci-main-report.yml` reports a red run of either kind.
- **Before** (12-25 to 12-27 UTC): 11 scheduled runs in 72 hours; `main` broke four times and no run
  saw it.
- **After.** First run: the merge of the change itself started CI on `main` 6 seconds later
  (22:33:57 UTC, 12-27; the last run was 3.6 hours old) and was green. `ci-main-report.yml` did not
  see it: a run started with the workflow's own token triggers no `workflow_run`. #25258 moves the
  report into `ci-main-hourly.yml`. On 12-28 UTC there were 22 runs, 19 started by a merge and 3 by
  the cron, all green. The longest gap between two starts was 97 minutes (12-25 to 12-27: 11 scheduled
  runs in 72 hours). Open: a red run that reaches the `ci:main` issue, because none was red.
- **Verdict.** Keep. The report on a red run is still unproven.

### 2026-12-28: `sym!` keeps its slow path in one function (#25296)

- **Aim.** A shorter build of the `mutsu` crate: each of the thousands of uses had its own copy of the
  initialization.
- **Before and after.** LLVM IR of the crate 12.45 to 12.15 million lines (-2.4%), the binary 133.8 to
  130.4 MB, run cost unchanged. Build on two CI runners: 704 to 676 s and 475 to 476 s, so within the
  noise.
- **Verdict.** Kept for the size. It does not shorten CI.

### 2026-12-28: the suites run in three jobs (#25044)

- **Aim.** No green pull request is cut off at the 30-minute limit (three were on 12-27), and the
  longest path gets 4 to 7 minutes shorter. Expected cost: 40 s of runner time a run and a second
  wait for runners on busy days.
- **Change.** `test-suites` became `build-release`, then `test-tap`, `test-ast` and `test-roast` side
  by side ([ADR-23780](adr/23780-builds-share-one-feature-set-and-ci-spends-fewer-runner-minutes.md),
  amendment).
- **Before** (12-27 UTC, 204 green runs): creation to last job median 25.1, p90 31.8 minutes;
  `test-suites` median 20.9, p90 28.0.
- **After** (12-28 UTC, 59 green runs): creation to last job median 18.1, p90 21.6 minutes, so 7 and
  10 minutes shorter. The longest jobs are now `test-check` (median 12.6, p90 15.6) and, for GC and
  value code, `miri` (15.6, 20.1). No run was cut off: the three cancelled ones ended within 6 minutes.
  The day was quieter, but runners were not the difference: the wait was 0 minutes in the median on
  both days, and `lint-configs`, which the split did not touch, stayed at about 6 minutes. The second
  wait has not been tested on a day when runners are short.
- **Verdict.** Keep. Read the second wait again on the next busy day.
