# CI pipeline (`.github/workflows/ci.yml`)

How the CI workflow is laid out and why a docs-only PR skips most of it. The rules that depend on
this — run both full suites before publishing, trust `main`, fix forward — are in `AGENTS.md`.
What runs when, why, what was tried and what each change did: [ci-strategy.md](ci-strategy.md).

## Job layout

CI does not invoke `make test`; it runs the steps individually. **`build-release` builds the release binary once, and three jobs run the suites on it side by side** ([ADR-23780](adr/23780-builds-share-one-feature-set-and-ci-spends-fewer-runner-minutes.md), amendment of 2026-12-27): `test-tap` the TAP suite (`prove t/`), `test-ast` the RakuAST ratchets and the site's snippets, `test-roast` the roast whitelist and the bundled-library suites. All use `MUTSU_BIN=target/release/mutsu`; local `make test` matches (see `docs/adr/0075-make-test-runs-tap-on-release-binary.md`, superseding ADR-0014). `test-check` runs fmt, clippy and the unit tests (`cargo test --test-threads=1` with `MUTSU_GC=on`, the configuration that ships). The **`debug-tap` job runs `prove t/` on its own debug binary** with default runtime settings — that is where the `debug_assert!`s in `src/` get their suite-wide pass, so do not "align" it onto release. `debug-tap` and `wasm-e2e` are **post-merge only** ([ADR-11581](adr/11581-ci-runner-budget.md)): skipped on pull requests, run on `main` and in the release gate. The exception is `wasm-e2e`, which also runs on a PR that touches its own inputs ([ADR-19929](adr/19929-wasm-e2e-runs-on-prs-that-touch-its-inputs.md)). `test` is an **aggregator job**: it runs nothing and exists only to keep the required-status-check name the `main` ruleset asks for, failing when `test-check`, `build-release`, a suite job or (outside a pull request) `debug-tap` did. `cargo test` is debug everywhere. A *debug* run of a heavy file is ~3.3x slower than release, so a local timeout on one does not by itself indicate a real failure — confirm on `target/release/mutsu` before assuming a regression.

## Runner budget ([ADR-11581](adr/11581-ci-runner-budget.md))

The repository is public, so hosted-runner *minutes* are free; what is scarce is **concurrency** —
the free plan's 20 concurrent hosted jobs, shared by every PR run, every run on `main`, Bench, Pages
and the nightly sweeps. At ~100 merges a day, PR runs queued for 5-15 minutes per job. So since
2026-10-03:

- **`wasm-e2e` and `debug-tap` do not run on most pull requests.** They run on every other `ci.yml`
  run: hourly on `main`, `workflow_dispatch`, and the release gate. A PR still fails if the wasm32
  build does not compile (`lint-configs`) or a `cargo test` debug assertion fires (`test-check`).
  The exception is a PR that touches `wasm-e2e`'s own inputs: it runs `wasm-e2e`
  ([ADR-19929](adr/19929-wasm-e2e-runs-on-prs-that-touch-its-inputs.md)). The inputs are `site/`,
  the wasm bridge, `Cargo.toml`/`Cargo.lock`, the npm package build, the bench dashboard generator
  and `ci.yml` itself; `scripts/ci-docs-only.sh --wasm-e2e` holds the list. A PR touching other
  wasm-specific code or debug-assertion paths should still dispatch `ci.yml` on its branch ("Use
  workflow from") before merging.
- **The frontend has no opt-out to test.** The default level is what `prove t/` runs. The write
  direction of the RakuAST layer has its own ratchet, `scripts/rakuast-frontend.sh eval-check` (in
  `test-ast`): every file in `ci/rakuast-ast-eval-passing.txt` runs as `EVAL(slurp($f).AST)` and
  must still pass. A PR that leaves the front end alone (`scripts/ci-docs-only.sh --front-end`: the
  parser, the RakuAST layer, the compiler, the ratchet's scripts) runs only the listed files it adds
  or changes and those it adds to the list (`eval-check --since <commit>`,
  [ADR-23780](adr/23780-builds-share-one-feature-set-and-ci-spends-fewer-runner-minutes.md)); every
  other run takes the whole list, so an existing file broken from elsewhere shows on `main`. It replaced the `MUTSU_RAKUAST=convert` test mode. Run it with a release build
  and the precompile cache removed (CI is always cold, and a warm cache hid failures).
- **The `.AST` text has its own ratchet** (`scripts/ast-text-corpus.sh check`, `test-ast`): a pinned
  sample of roast files whose `.AST` text, hashed per statement, is rakudo 2026.09's
  (`ci/ast-text-corpus/rakudo.tsv`, made with `golden` since the runner has no `raku`), and the list of
  statements that matched when it was last updated (`ci/ast-text-corpus/identical.tsv`, only ever
  grows). A listed statement that stops matching fails the step; a roast file that changed since the
  golden was made is skipped. After a roast re-vendor or a rakudo bump, run `golden` then `update`.
- **How busy the runners are**: `scripts/ci-load.py` prints, per hour, how long jobs waited and how
  many ran at once, and the runner minutes spent on cancelled runs.
- **CI on `main` runs hourly** and on `workflow_dispatch`. GitHub drops most runs of the cron
  (`23 * * * *`), so `ci-main-hourly.yml` starts one at a merge when the last is an hour old. The `changes`
  job looks up the head of the last green non-PR run on `main` and classifies the diff since then
  exactly as it would a push: an unchanged `main` skips every build job, and a stretch of
  documentation-only merges skips them the way a docs-only PR does. Those runs still save the cargo
  caches every PR restores (`save-if: github.ref == 'refs/heads/main'`). A red hourly run can cover
  several merges, so bisect over the PRs merged in that hour.
- **A release runs everything.** `release.yml` calls `ci.yml` (`workflow_call`, `full: true`) on the
  tagged commit; every job runs, Miri included, and the npm publish and the GitHub Release need it.
- **Bench**: the deterministic callgrind series runs on every push to `main` (pending runs
  replaced); the wall-clock series runs hourly and skips a commit it already measured.
- **Pages deploys every thirty minutes** (`17,47 * * * *`; ADR-11581 amendment 2026-11-29), plus after a tagged Release and after the
  daily Ecosystem sweep, and on `workflow_dispatch`. The site (roast figure, bench trend) lags
  `main` by at most that interval.

## Stress runs (`.github/workflows/stress.yml`)

The GC-stress (`MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`) and JIT-stress (`MUTSU_JIT=on MUTSU_JIT_THRESHOLD=2 MUTSU_JIT_VERIFY=1`) configurations are **not on the PR gate**. They run in `stress.yml` — `gc-stress-tap`, `gc-stress-roast`, `jit-stress-tap`, `jit-stress-roast` — nightly on `main`, and on demand via `workflow_dispatch` against any branch ("Use workflow from"). A failed nightly run opens, or comments on, the open issue labelled `ci:stress`. A PR that changes the cycle collector, the JIT or the concurrency runtime should dispatch it on its branch before merging and link the run. Why they moved — 28 stress-only PR failures in three weeks, none of them a GC or JIT defect, at ~31 of each run's ~65 runner-minutes — is in [ADR-10738](adr/10738-stress-runs-leave-the-pr-gate.md); the history of the jobs themselves is in `news/2026-09/ci-stress-jobs-stop-paying-for-a-serial-tap-run.md` and `news/2026-09/ci-builds-the-release-binary-once.md`.

## Required checks

The required status checks live in the **repository ruleset** for `main`, not in classic branch protection: `test`, `wasm-e2e`, `lint-configs`, `miri`, `changes`. `miri-cell-reads` (ADR-18637's lock-free cell reads under Miri, split from `miri` so the two run in parallel) gates a merge only once it is added to that list too. `gh api repos/tokuhirom/mutsu/rules/branches/main` lists them (the classic `branches/main/protection` endpoint is not where they are). A required check whose job is renamed or removed is never created, which leaves every PR pending forever with no error, so change the ruleset in the same step as the workflow.

## Code-owned paths wait for a human review

The `main` ruleset also requires review from code owners, and `.github/CODEOWNERS` lists the CI,
release and agent-configuration paths (workflows, `.claude/`, `.agents/`, `AGENTS.md`, the scripts
that run in privileged jobs). A PR touching one stays unmerged after its checks pass until the
maintainer reviews it; with auto-merge enabled it then merges by itself. That wait is expected, not
a stuck PR: report it once and move on. Agents act under the maintainer's account, which is an
admin, so an agent must never merge such a PR itself or use a ruleset bypass
(`docs/security.md`, "CI, release and agents").

## Documentation-only PRs

**A documentation-only PR skips the build jobs on purpose.** `ci.yml`'s `changes` job classifies the diff (`scripts/ci-docs-only.sh`); when every changed path is on that script's allowlist, the build jobs (`test-check`, `build-release` and the suites on it, `debug-tap`, `lint-configs`, `wasm-e2e`) report `skipped`, which counts as success for branch protection, and the aggregator job that carries the required check name `test` passes on seeing that classification. So a checks listing showing those as skipped on a docs PR is **correct**, not a stuck CI — the PR is mergeable. The allowlist is not only prose: it is everything **no build job reads** — `docs/`, `news/`, `old-design-docs/`, `raku-doc/`, `.claude/`, `.agents/`, `ecosystem/` (the zef parity ledger), `.github/**` *except* `ci.yml` and the `install-wasm-pack.sh` it runs, `scripts/*.py` *except* the ones a build job runs (`migrate-t-layout.py`, the `make checks` ratchets — listed in `is_doc_path`), and top-level `*.md` / `*.tsv` / `*.svg`. Anything else runs the full suite, including any nested `README.md`, all of `site/` (the wasm-e2e job loads `site/ecosystem.html` and checks it against `site/content/ecosystem.json`), every shell/`.mjs` script under `scripts/`, and `.github/workflows/ci.yml` itself — that file *defines* those jobs, so skipping them would merge an edit to the test pipeline that never ran once.

If you add a new documentation directory, add it to the allowlist in that script, extend its `--self-test` cases, and add it to `bench.yml`'s `paths-ignore`. The reverse direction is enforced for you: `scripts/ci-docs-only.sh --check-inputs` (a `changes`-job step) scans the Makefile, `ci.yml` and the two site tests `ci.yml` runs (`site/e2e.test.mjs`, `site/concurrency.test.mjs`) for every repository path they name and fails if any of them is on the allowlist, so wiring an allowlisted file into the build can no longer make an untested change look like documentation.

## Runner labels are pinned

Every workflow names an explicit runner image (`ubuntu-24.04`, `ubuntu-24.04-arm`, `macos-26`), never a floating `ubuntu-latest` / `macos-latest`. GitHub re-points a `-latest` alias to a new OS image on its own schedule, which changes the toolchain, the glibc the release tarballs link against, the preinstalled apt packages and the core count under an unchanged commit; a red run then looks like a regression in whatever PR was open. Moving to a newer image is a deliberate edit of the pin, reviewed and run through CI like any other change. `make check-runner-pins` (`scripts/check-runner-pins.sh`) rejects a `-latest` label; it runs in the always-on `changes` job, because a PR that edits only a workflow other than `ci.yml` is docs-only and skips `test-check`.

## Cancelled runs show up as red aggregators

A push to a PR branch cancels the previous commit's in-flight run. The aggregator job then sees
its halves as `cancelled` and reports **failure** on the *old* head (`debug-tap: cancelled`
... `did not succeed`). That red is not a test failure and needs no action; judge the PR by the run
on its current head SHA.
