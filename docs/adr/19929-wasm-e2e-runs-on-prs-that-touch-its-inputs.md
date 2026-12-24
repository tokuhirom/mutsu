# ADR-19929: `wasm-e2e` runs on pull requests that touch its inputs

- **Status**: Accepted (maintainer decision 2026-12-25, after the fact: implemented, #19929 closed
  2026-12-03).
  Supersedes decision 2 of
  [ADR-11581](11581-ci-runner-budget.md) for `wasm-e2e` only. `debug-tap` stays post-merge only.
- **Date**: 2026-12-03
- **Deciders**: tokuhirom, Claude
- **Issue**: [#19929](https://github.com/tokuhirom/mutsu/issues/19929)
- **Related**: [#19402](https://github.com/tokuhirom/mutsu/issues/19402),
  [#19899](https://github.com/tokuhirom/mutsu/pull/19899), `docs/ci-pipeline.md`,
  `scripts/ci-docs-only.sh`, `.github/workflows/ci.yml`

## Context

ADR-11581 moved `wasm-e2e` off the PR gate to save runner budget: about 10 runner-minutes a PR,
nine of them spent building the wasm package. Its consequence was that "a wasm runtime regression
is found after merge, by the next hourly run on `main`". Its mitigation was a habit: a PR changing
wasm-specific code or `site/` should dispatch `ci.yml` on its branch first.

That mitigation did not hold, and the cost turned out to be more than "found an hour later":

- **#19402.** On 2026-11-28 three bench-dashboard PRs (#19333 among them) each changed
  `scripts/bench-visualize.py` and `site/e2e.test.mjs`. Each was green on its own PR because
  `wasm-e2e` did not run there, and none dispatched it.
- **Four days red.** Together the three changes left `main`'s `wasm-e2e` red from 2026-11-28 to
  2026-12-02.
- **Hidden faults.** The first failed assertion aborted the rest of the suite, so two further
  mismatches stayed hidden behind it (#19899).
- **Nobody owned it.** A post-merge failure belongs to no PR. It sat in a generic "CI on main is
  red" issue until someone was assigned to it.
- **Some PRs skipped CI entirely.** `scripts/bench-visualize.py` was on the documentation allowlist
  of `scripts/ci-docs-only.sh` (`scripts/*.py`). A PR changing only the dashboard generator skipped
  every build job. `--check-inputs` scanned only the `Makefile` and `ci.yml`, not the site tests
  that read the generator, so it could not see this.

## Decision

1. **`wasm-e2e` runs on a pull request whose diff touches what the job builds or reads.** These
   are the job's inputs:
   - `site/**`;
   - the wasm bridge: `src/lib.rs`, `src/thread_compat.rs`, `src/wasm_*`;
   - `Cargo.toml` and `Cargo.lock`;
   - the npm package build: `scripts/build-npm-package.sh`, `scripts/prepare-npm-package.mjs`,
     `.github/scripts/install-wasm-pack.sh`;
   - what the site tests read from outside `site/`: `scripts/bench-visualize.py`,
     `benchmarks/bench-tracking.toml`, `scripts/gen-internals-manifest.py`;
   - the job's definition: `.github/workflows/ci.yml` and `scripts/ci-docs-only.sh`.

   `scripts/ci-docs-only.sh --wasm-e2e` makes the classification. It uses the same fail-safe
   default as `--gc-value`: a diff that cannot be read in full prints `true`.
2. **Every other PR keeps ADR-11581's trade-off.** General `src/` code also reaches the wasm build,
   but gating on it would put the job back on nearly every PR, which is the cost ADR-11581 removed.
   Runs on `main`, by `workflow_dispatch` and in the release gate are unchanged.
3. **The site tests are build inputs to the documentation classifier.** `--check-inputs` also scans
   `site/e2e.test.mjs` and `site/concurrency.test.mjs`, which `ci.yml` runs. A path they read can no
   longer sit on the documentation allowlist. `scripts/bench-visualize.py` is denied there now.

## Consequences

- A PR changing the site, the dashboard generator, the wasm bridge, dependencies or CI itself runs
  `wasm-e2e` before it merges and owns its own failure. That is the class of PR behind #19402.
- Those PRs pay about 10 more runner-minutes each. They are a small share of PRs; the
  classification is derived from the diff, so the share is whatever the diff mix is.
- A PR that changes only `scripts/bench-visualize.py` now runs the full PR gate instead of none of
  it.
- A wasm runtime regression from general `src/` code is still found after merge, by the hourly run,
  exactly as under ADR-11581.

## Alternatives considered

- **Run `wasm-e2e` on every PR again.** This undoes ADR-11581's budget for the ~95% of PRs that
  cannot affect the site.
- **Rely on authors to dispatch `ci.yml`.** This is ADR-11581's mitigation, and #19402 shows it is
  not followed.
- **A cheaper site-only job that skips the wasm build.** The site tests drive the wasm REPL and
  playground, so most of them need the package. Splitting the bench/manual pages out would be a
  second job to maintain for part of the coverage.
