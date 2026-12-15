# ADR-20342: Measure REA-only distributions in an isolated sweep

- **Status**: Accepted
- Date: 2026-12-06
- Issue: [#20342](https://github.com/tokuhirom/mutsu/issues/20342)

## Context

The ecosystem parity harness measures distributions from fez. Its dependency resolver already merges fez with the Raku Ecosystem Archive (REA), but REA-only distributions are not measurement targets. Reports that REA modules fail on mutsu therefore have no systematic coverage. Running all REA distributions would repeat the substantial fez corpus.

The existing sweep also writes per-distribution records to the `ecosystem-data` branch and updates the published ledger. This proposed sweep is intended to explore REA coverage without changing that public dataset or website.

## Decision

Add a separate, manually dispatched GitHub Actions workflow that measures only distributions present in the pinned REA index and absent from the pinned fez index. Distribution identity is the exact `META6` distribution name; version differences do not make a name REA-only. The target set is computed as `REA names - fez names` from the same run's index snapshots.

Reuse the existing parity harness, sandbox, Rakudo baseline, dependency resolver and test-file grading. Resolve transitive dependencies against the merged fez + REA index, as the existing parity methodology does. A dependency's presence in fez does not exclude an REA-only target; only target selection uses the set difference.

The workflow must pin and retain both source index snapshots and their hashes with the run output. It must use the same mutsu and Rakudo versions across all shards, run unaudited distribution code only inside the existing bubblewrap sandbox, and fail closed if the sandbox is unavailable.

Store results as workflow artifacts with a finite retention period. Do not commit records to `ecosystem-data`, append the canonical ecosystem history, or publish these measurements to the site. Give the REA run its own record namespace/schema marker so it cannot be mistaken for canonical fez-ledger data. A future decision may promote selected findings into the canonical ledger, but that is outside this ADR.

The workflow may shard by distribution-name prefix and should expose a manual scope for a single named target or prefix for diagnosis, while its default dispatch measures the full REA-only set. A planning step reports target counts and overlap before expensive setup.

## Consequences

- REA-only distributions receive the same interpreter comparison and safety controls as fez targets.
- Fez/REA overlap is not re-measured as a target, even when the REA copy has a newer version; this keeps the corpus definition stable and avoids duplicating fez coverage.
- Shared dependencies remain available from either index, so REA tests are measured under the established parity closure rather than an artificially incomplete REA-only environment.
- These results are an exploratory companion dataset, not directly comparable to the published fez KPI and are not automatically visible on the site.
- Index snapshots, hashes, target-set metadata, tool versions and per-dist result provenance are required to reproduce a run.

## Alternatives considered

1. **Add REA-only records to the canonical ledger.** Rejected for this initial workflow because it changes the published corpus and headline metrics, contrary to the requested scope.
2. **Run every REA distribution.** Rejected because it duplicates targets already measured from fez.
3. **Use REA-only dependencies as well as REA-only targets.** Rejected because it would make ordinary shared dependencies unavailable and reduce comparability with the established methodology.
4. **Fork the measurement harness.** Rejected because duplicated sandboxing, TAP parsing and grading would drift. The workflow should add a selector/planner around the shared harness rather than copy it.

## Open questions

- The exact REA index format and download locations must be validated against live and archived snapshots before implementation.
- The existing `ecosystem_common.Index` currently represents the merged index; implementation needs an explicit source-membership view so it can select REA-only names without changing existing fez sweep behavior.
- Issue #20334 describes `provides`-only module resolution blind spots. This sweep shares that limitation until the harness's identical `-I` view is expanded from `META6.provides` on both interpreter sides; REA-only selection does not itself fix that measurement defect.

## Amendment, 2026-12-15: nightly, kept on `rea-data`, shown on the site

The maintainer decided (2026-12-15) that the REA-only sweep should run as
often as it takes to catch regressions, and that its results belong on the
site. The REA-only pass rate is above 96%, so the value of the dataset has
moved from exploring coverage to noticing which merge broke a distribution
that used to pass; with two runs a week and artifacts as the only record, that
was hard to tell. This changes three parts of the decision above:

- **Cadence.** Once a day at 14:23 UTC (23:23 JST) instead of Monday and
  Thursday. Not twice a day like the fez sweep: hosted-runner concurrency is
  shared with PR CI, and the nominal time keeps the run clear of the fez
  sweeps (06:20 and 18:20 UTC), the stress run and the nightly.
- **Storage.** A complete run on `main` (every REA-only target, sweep job
  green) is committed to its own orphan branch, `rea-data`, by a separate
  `publish` job; the sweep job keeps no write token. Not `ecosystem-data`:
  the fez sweep's `collect` job refuses to rebase a rejected push by design,
  so a second writer on that branch could cost it a landing. The branch holds
  the latest run's records under `rea/dists/` (replaced wholesale),
  `rea/summary.json` and `rea/history.tsv`, written by
  `scripts/rea-rollup.py`. The records keep their `rea-only-v1` dataset
  marker. A prefix/only dispatch measures a subset and publishes nothing.
- **Site.** `site/ecosystem.html` shows the REA-only figures in their own
  section, below and separate from the fez KPI, with the regressions (not
  green now, green in an earlier published run, with the date and mutsu
  commit of the last green run) and the list of distributions that do not
  pass. The fez KPI, its history and the canonical ledger are unchanged: the
  REA-only figures are still a companion dataset and are never added into
  them.
