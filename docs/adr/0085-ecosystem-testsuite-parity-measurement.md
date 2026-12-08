# ADR-0085 — The ecosystem KPI is per-distribution test-suite parity against rakudo

- Status: Accepted and **fully implemented** (design confirmed 2026-09-10; P1-P5 landed by 2026-09-12 — see "Implementation status"; D9 amended 2026-09-10 to allow an operator-dispatched CI sweep, again 2026-09-11 to schedule it nightly on measured cost, and 2026-10-03 to move the records from `main` to the `ecosystem-data` branch)
- Date: 2026-09-10
- Issue: [#7785](https://github.com/tokuhirom/mutsu/issues/7785)
- Operations manual (the "how"): [docs/ecosystem-parity.md](../ecosystem-parity.md)

## Context

mutsu's stated goal is a batteries-included Raku implementation, and its
positioning claim is *compatibility*: real ecosystem code runs. Today the
project has no number for that claim.

What exists measures something narrower:

- **roast** (`roast-whitelist.txt`, 1436/1464) is at its ceiling and is a
  *language spec* measure, not an *ecosystem* one. PLAN.md §3 already records
  that it is no longer the productive axis.
- **The batteries gate** (`scripts/battery-testsuite.sh`, `batteries.lock`) runs
  the upstream suites of the ~40 dists mutsu *bundles*. It is a regression gate
  on a hand-picked set, not a survey.
- **The dist-compat sweep** (`scripts/dist-compat-sweep.py`,
  [docs/dist-compat-sweep.md](../dist-compat-sweep.md)) samples random fez dists
  and asks only whether `use <module>` succeeds. Its own "Planned deepenings §1"
  names the missing level: *run each dist's own test suite*. Its `--run-tests`
  flag is a prototype of exactly that, but it is a sampler (random seed, first
  failure wins, results land in `tmp/`), not a ledger.

So the question a user actually asks — **"does my module work on mutsu?"** — has
no answer in the repository, and the project has no KPI that moves when real
compatibility improves.

Issue #7785 asks for that: run every zef distribution's test suite on both
rakudo and mutsu, treat the difference as the headline KPI, keep the data in the
repository in machine-readable form with the versions it was measured at, allow
re-measurement per distribution (and per first letter), and publish it.

The issue also sets a precondition: *"This campaign should only begin after you
start using Test.rakumod."* That precondition is **met as of 2026-09-10**: a bare
`use Test` resolves to rakudo's unmodified `modules/Rakudo-Core/lib/Test.rakumod`
and there is nothing else it could load — the native TAP provider was retired
that day ([#7566](https://github.com/tokuhirom/mutsu/issues/7566)) and the
`MUTSU_REAL_TEST` switch went with it (`modules/Rakudo-Core/README.md`).

The precondition matters because it is load-bearing for every number this
campaign produces. A natively-provided `Test` would be comparing mutsu's own
assertion implementation against rakudo's, so each side would be counting
`ok` lines its *own* harness decided to emit. Since the two sides now run the
same `Test.rakumod` source, a TAP line means the same thing on both.

## Decision

Adopt **per-distribution test-suite parity against a same-host rakudo run** as
mutsu's ecosystem KPI, measured by a dedicated, exhaustive, re-runnable harness
whose per-distribution results are committed to the repository.

The nine decisions below are the ones that are costly to reverse once thousands
of records exist. Everything else — CLI spelling, output formatting, phasing —
is operational and lives in [docs/ecosystem-parity.md](../ecosystem-parity.md).

### D1. The unit of measurement is a distribution; the unit of comparison is a test file

A "zef module" in the issue is a **distribution** (`Dist::Name` in the fez
index): the thing that has a version, a tarball, a `META6.json`, and a test
suite. A *module* is one entry in its `provides`. The vocabulary is fixed that
way everywhere in this campaign — records are keyed by distribution.

Inside a distribution the comparable unit is one **test file** run as one
process, because that is the unit both `prove` and `zef test` use and the unit a
TAP plan describes. Assertions are counted within a file but are not the unit:
`ok 7` in rakudo and `ok 7` in mutsu are only comparable when the file reached
the same point.

### D2. Rakudo is the denominator, run on the same host in the same sweep

The recorded number is never mutsu's absolute pass rate. It is always a ratio to
a rakudo run of **the same distribution version, the same test file, the same
dependency set, the same working directory, the same environment, and the same
timeout**, executed in the same sweep on the same machine.

This is not fussiness. A large fraction of ecosystem suites fail for reasons
that have nothing to do with the interpreter: they need the network, a database,
a specific OS, an author-only fixture, or they are simply broken at their latest
published version. An absolute pass rate would report all of that as mutsu's
failure and would drift with the host. A ratio to rakudo cancels it.

Consequence: a test file rakudo does not pass cleanly is **excluded from the KPI
denominator** and recorded as `no_baseline`. It is never counted as a mutsu
failure, and never as a mutsu success.

### D3. Three parity numbers with separated roles — `dist_parity` is published, `file_parity` drives the work

Let *B* be the set of test files that rakudo passes cleanly in this sweep.

| metric | definition | role |
|---|---|---|
| `dist_parity` | `count(dists whose whole baseline set passes on mutsu) / count(dists with a non-empty baseline set)` | **the published headline** — it answers the user's question, "does my module work?", and weights every distribution equally |
| `file_parity` | `count(f in B where mutsu passes f) / count(B)` | **the number the work is steered by** — moves smoothly enough to tell whether a slice helped |
| `assertion_parity` | `sum over B of min(mutsu_ok, raku_ok) / sum over B of raku_ok` | the finest signal; moves even when no file flips |

The split is deliberate, because one number cannot do both jobs. `dist_parity`
is what a user means by compatibility, but it is a step function: a
distribution with 51 test files stays at zero until the last one goes green, so
a release that halves the failures can show no movement at all. `file_parity`
moves continuously, but it weights a 51-file distribution 51× a 1-file one, so
it is a poor claim to publish. Reporting one as *the* KPI would either hide
progress or overstate reach.

All three are reported, and both sides' raw TAP counts are stored per file, so
any other aggregate can be recomputed later **without re-running anything**.
That is the reason the store keeps per-file counts rather than a rolled-up
verdict: a metric definition we change in six months must not cost a re-sweep.

### D4. Dependencies are resolved as a flat `-I` closure from the ecosystem index — never installed

For each distribution, resolve the transitive closure of `depends` +
`test-depends` **offline, from the fez index itself** (its `provides` map covers
9214 module names), download and extract each dependency tarball, and pass
`-I <dep>/lib` for every member of the closure — the *same* list to both
interpreters.

Rejected alternatives:

- **`zef install` for rakudo and `mzef install` for mutsu.** Two different
  installers, two different repository formats, precompilation on one side and
  not the other: the two sides would no longer be running the same code, and a
  bootstrap failure in `mzef` (itself running on mutsu) would silently become a
  mutsu compatibility number.
- **Installing into a shared site repository.** Same asymmetry, plus it makes a
  run depend on the order dists were installed in.

A flat `-I` closure is deterministic, cacheable, identical for both
interpreters, and needs no package manager at either end.

**Amendment, 2026-12-06 (#20334):** For a distribution whose `META6.json`
maps a provided module to a nonstandard path, the harness makes a temporary
standard-layout symlink overlay and places it immediately before that
distribution's `lib` in the same `-I` list passed to both interpreters. It
does this for the subject and every dependency, without changing extracted
sources or installing either interpreter's repository. Otherwise, Rakudo's
load failure is a harness limitation mislabeled `no_baseline`.

**The index must be fez + the [Raku Ecosystem Archive](https://github.com/Raku/REA),
not fez alone.** Measured on 2026-09-10 snapshots of both, resolving the
*transitive* closure over the 1623 fez distributions:

| index | closures that resolve | blocked |
|---|---|---|
| fez only | 1164 (72%) | 459 |
| fez + mutsu's bundled batteries | 1260 (78%) | 363 |
| **fez + REA** | **1584 (98%)** | 39 |
| fez + REA + bundled batteries | 1584 (98%) | 39 |

(The 85% figure that a first-level-only count gives is misleading for a
resolver that recurses to a fixed point; 72% is the operative number.) The
blockers fez alone cannot supply are legacy p6c/CPAN-era dependencies that
never moved to fez — `File::Which` (69 dependents), `Hash::Merge` (60),
`Distribution::Builder::MakeFromJSON` (58), `Getopt::Long` (52) — and REA
carries all of them. The 39 that remain are almost entirely malformed
`depends` entries in the source `META6.json` (prose fragments such as `has`,
`path`, `as`), not real distributions.

Note the fourth row: **once REA is in, mutsu's bundled batteries add nothing
to coverage.** That is what makes D5 cheap rather than a sacrifice.

### D5. A distribution whose dependency closure cannot be resolved is skipped on *both* sides

When the closure cannot be completed (a dependency published only to a legacy
ecosystem, or genuinely absent), the distribution is recorded as `blocked_dep`
and is **not run on either interpreter**.

The temptation is to run it anyway and let mutsu's bundled batteries
(`modules/`, resolved below `-I` in the precedence chain) satisfy the gap. That
would be a real advantage of the product — and exactly the wrong thing to put in
a parity number, because rakudo would fail on a missing dependency while mutsu
passed, and the KPI would rise without any compatibility improving.

The value of the bundle is instead recorded *separately*: each `blocked_dep`
record notes whether a bundled battery would have supplied the missing
dependency (`bundled_would_supply`). That is a batteries statistic, reported as
such, not folded into parity.

The measurement in D4 shows this rule costs almost nothing: with fez + REA the
bundle rescues **zero** additional distributions (1584 either way), and the
population it applies to is 39 distributions, most of them malformed metadata.
The rule was worth stating anyway — without it the KPI would have a standing
way to rise without any compatibility improving — but it is not a trade.

### D6. The store is one JSON file per distribution, sharded by first letter

```
ecosystem/dists/<S>/<Dist--Name>.json
```

with `<S>` the uppercased first character (`_` when not an ASCII letter) and
`::` written `--` in the filename.

One file per distribution is chosen for the same reason `news/` is one file per
entry and for the reason `docs/dist-compat-sweep.md` had to adopt one-row-per-dist
tables: **a shared file conflicts with every parallel PR.** Here it also makes
the issue's two re-measurement modes fall out of the layout for free —
re-measuring one distribution rewrites exactly one file, and "all modules
starting with A" is one directory.

Derived artifacts (`ecosystem/summary.json`, `ecosystem/summary.md`,
`site/content/ecosystem.json`) are **generated from that tree** and never hand
edited, so a conflict in them is resolved by regenerating rather than by
merging.

*(Since the fourth D9 amendment the tree is on the `ecosystem-data` branch, not
on `main`; the layout under `ecosystem/` is unchanged.)*

### D7. Every record carries the versions it was measured at, and staleness is visible

Each record stores the mutsu commit and version, the rakudo version and backend,
the distribution version, the index snapshot it was drawn from, the dependency
closure digest, the host platform, and the sandbox mode. A record whose
`mutsu_commit` is not an ancestor of the current `main`, or whose `raku_version`
differs from the current oracle, is **stale by definition** and the tooling can
select exactly those for re-measurement.

Timestamps are recorded at **date** granularity. A re-run that reproduces the
same verdicts on the same day therefore produces a byte-identical file and no
diff; a sweep on a new day rewrites the records it executed with a one-line
provenance delta, which is a truthful "re-verified at commit X" record and an
acceptable churn budget for a weekly-or-slower full sweep.

### D8. Both interpreters run sandboxed and identically configured, and the harness enforces it

Running the test suites of ~1600 unaudited distributions is arbitrary code
execution at scale. Both sides run inside the same bubblewrap confinement the
dist-compat sweep already uses (no network, read-only filesystem, throwaway
HOME, own PID namespace, rlimits) — *both* sides, because a network-dependent
suite must fail symmetrically or it would show up as a mutsu regression.
`--sandbox none` exists for a single distribution the operator already trusts;
a corpus sweep without a sandbox is not a supported mode.

Two environment rules are part of the measurement contract and are enforced by
the harness at startup, not left to the operator:

- `MUTSU_FUDGE` must be **unset** — it is roast-only, and a stray `#?rakudo skip`
  in a dist would silently drop the next statement.
- `use Test` must resolve to the vendored `Test.rakumod` on the mutsu side, not
  to a native provider or to a copy shadowed by the `-I` closure. The provider
  is retired, so this is a guard against regression rather than a switch, but a
  sweep that cannot confirm it aborts rather than publishing a flattered
  number.

### D9. The sweep is operator-run, not CI-scheduled  *(superseded by the two amendments below: it is CI-dispatched and nightly-scheduled)*

A full sweep is ~20 CPU-hours. It runs **on the maintainer's box, started by
hand**, and its results reach `main` as an ordinary pull request. There is no
scheduled GitHub Actions workflow.

The alternative — a weekly hosted-runner sweep — buys automation the project
does not need yet and costs 20 CPU-hours of Actions time every week, on runners
with a fraction of the cores, for a number that moves on the timescale of
interpreter fixes rather than of pushes. A 12-core box does the same work in
about 2.5 hours for nothing, and `bwrap` is easier to guarantee there.

Two consequences follow and are not to be papered over:

- **The KPI updates only when someone runs it.** A stale headline is a
  documented state (D7 makes staleness computable), not a silent one.
- **This does not close PLAN.md §1 B1's "working-module regression CI."** That
  remains a separate, unstarted item; an earlier draft of this design claimed
  otherwise.

Because the sweep is tied to one machine, `measured.host` is part of every
record (D7) so a number produced elsewhere is identifiable rather than quietly
mixed in.

#### Amendment, 2026-09-10: operator-dispatched CI is allowed; scheduled is still not

`.github/workflows/ecosystem-sweep.yml` gives the sweep a **`workflow_dispatch`**
entry point: one dispatch measures a selection (`stale` / `all` / one shard / a
list of distributions / one status), fans the corpus out across the 27 letter
shards, and lands the updated records as an ordinary pull request that
**auto-merges when CI passes**.

That last part is deliberate and was initially got wrong: the first version left
the pull request open for a human, reading §8's "check that `measured.host` is
uniform before landing" as a call for review. It is not. A records diff is
thousands of machine-generated measurements, and a reviewer cannot tell a right
number from a wrong one by reading it — while the uniformity check itself is
automated (`scripts/ecosystem-ci.py provenance`, whose verdict gates the history
row). Every other guard is upstream of the diff too, so review added a manual
step that decided nothing and left correct measurements sitting unlanded. CI is
the gate; the pull request is the audit trail and the revert handle. `publish:
branch` remains for a sweep someone does want to inspect first.

What this changes is *who needs the hardware*, not *when the sweep runs*. The
argument above rejected a **weekly** sweep and that stands — there is no
`schedule:` in the workflow, and adding one needs a new decision, not an edit
here. Refreshing the numbers no longer requires a 12-core box with `bwrap`
configured, so "the KPI updates only when someone runs it" now costs one button
instead of an afternoon on a specific machine. PLAN.md §1 B1's "working-module
regression CI" is still a separate item: this workflow is a measurement anyone
can start, not a gate on anything.

Three properties of D8's fairness contract had to be *engineered* to survive a
hosted, sharded run, and they are the reason the workflow is shaped the way it
is rather than being 27 independent sweeps:

- **One binary.** The `build` job compiles once and every shard downloads that
  artifact. Per-shard builds would let 27 slightly different compilations
  contribute to one number.
- **One rakudo.** `build` resolves the prebuilt release and every shard installs
  that exact version, rather than each asking for "the newest" hours apart.
- **One ecosystem index.** `build` fetches the fez + REA indexes once and seeds
  every shard's cache with them, so no two shards resolve different versions of
  the same distribution.

Two honesty guards come with it. `measured.host` reads `gha-*` for anything
measured on a runner (`MUTSU_ECO_HOST`), because a runner and the maintainer's
box are both `linux-x86_64` and D7's identifiability would otherwise be lost;
and a run whose records do not share one `(mutsu commit, rakudo, host)` triple —
or that measured only part of the corpus — lands its records but is refused a
`history.tsv` row, since that row reports one triple and one corpus-wide rate.

The costs are accepted and recorded: hosted runners have ~4 cores, so a corpus
sweep is wall-clock slower per shard and its `--timeout 120` bites at a
different point than on a 12-core box (symmetrically for both interpreters, so a
timing difference lands in `no_baseline` rather than being charged to mutsu); and
a pull request opened with the default `GITHUB_TOKEN` does not start CI, so the
workflow uses the repository's GitHub App token when it is configured and says
so in the run summary when it is not.

#### Second amendment, 2026-09-11: the sweep IS scheduled now, nightly

The first amendment said adding a `schedule:` "needs a new decision, not an edit
here". This is that decision, and it reverses D9's original answer: the workflow
now carries `schedule: - cron: '20 18 * * *'` — 03:20 JST every day — measuring
the whole corpus.

What changed is the **cost**, which D9 had estimated rather than measured. Its
rejection rested on "20 CPU-hours of Actions time every week". The first real
corpus run on hosted runners ([run
34566091231](https://github.com/tokuhirom/mutsu/actions/runs/34566091231)) took
**78 minutes of wall time and about 5.5 hours of job time** across 27 shards at
`max-parallel: 8`, with the heaviest single shard at 43 minutes. That is a
quarter of the assumed figure, it is free on a public repository, and it fits
inside a night. An estimate that is wrong by 4x is the whole reason the original
trade-off came out the way it did.

The second half of D9's argument — "a number that moves on the timescale of
interpreter fixes rather than of pushes" — argued for *less* frequency than
pushes, and nightly is exactly that: mutsu takes several merges a day, so a
daily sweep is already coarser than the thing it measures, while being fine
enough that a regression is attributable to one day's merges instead of to
however long it had been since someone remembered to run it. It also turns
`history.tsv` into a real series rather than a handful of irregular points, which
is what makes the KPI chart worth drawing (and retires this document's own note
about index-vs-time spacing being needed for "operator-run and irregular"
sweeps — the reason still holds for a dispatched run in between).

D9's first consequence is therefore **retired**: the KPI no longer updates "only
when someone runs it". Its second stands unchanged — this is still a
*measurement*, not a gate, so PLAN.md §1 B1's "working-module regression CI"
remains a separate, unstarted item. Nothing about a nightly sweep fails a build
or blocks a merge; a red shard produces a warning, fewer records, and a refused
history row.

Three mechanics this required, each a place a scheduled run differs from a
dispatched one:

- **`inputs.*` are empty on a `schedule` event** — a `workflow_dispatch` default
  does not apply — so every input is read as `inputs.x || <default>` and the two
  booleans as `inputs.x || github.event_name == 'schedule'`. Without that the
  nightly run would plan an empty scope. This is the trap for whoever adds the
  next input.
- **`concurrency: ecosystem-sweep` with `cancel-in-progress: false`** already
  existed and now earns its keep: a dispatched sweep and the nightly one queue
  instead of racing the same records, and a cancelled sweep would throw away
  hours of measurement.
- **A no-change night is silent.** `changed == 0` skips the rollup and opens no
  pull request, so an unchanged corpus costs runner time and nothing else — no
  empty PR, no history row.

The cadence is a knob, not a principle: if the daily data PR or the runner time
turns out not to pay for itself, the cron moves to weekly with no other change.
What must not change quietly is the `scope: all` + all-shards-green condition on
the history row, which is what keeps the series comparable.

#### Third amendment, 2026-10-03: the workflow pushes a branch; a Claude Code routine opens the PR

Until now the `collect` job opened the records pull request itself. A pull
request opened with the default `GITHUB_TOKEN` never starts CI, so the job minted
a token from the release GitHub App. That App is a bypass actor on the `main`
ruleset, and its private key sat in a job that handles third-party test output
(docs/security.md, "CI, release and agents").

Now the job pushes `ecosystem/sweep-<date>-<run>` with `GITHUB_TOKEN` and holds no
secret. A scheduled Claude Code routine runs the
[`ecosystem-sweep-landing`](../../.agents/skills/ecosystem-sweep-landing/SKILL.md)
skill. That skill verifies the branch: exactly one commit on a `main` ancestor,
only `ecosystem/` paths, and valid JSON. It then opens the pull request under the
maintainer's account, enables auto-merge and drives it to merged. It also files
issues for new root-cause clusters (§9), which the workflow never did.

Everything this ADR decided about the numbers is unchanged:
- one binary, one rakudo and one index per run;
- the sandbox;
- "the newer mutsu commit wins" (applied in `collect`, and again by the skill if
  it has to rebuild a conflicted branch);
- the guards on the summary and the history row.

`publish: branch` and sweeps from a feature ref push `ecosystem/hold-*` instead,
and the routine never lands those.

#### Fourth amendment, 2026-10-03: the records live on the `ecosystem-data` branch

*(Supersedes the third amendment's routine, and the "Store the data on a side
branch" rejection under "Alternatives considered".)*

The measurements — `ecosystem/dists/**.json`, `summary.{json,md}`,
`history.{tsv,svg}` and `index-snapshot.json` — move off `main` onto an orphan
branch, `ecosystem-data`, which the `collect` job commits to **directly** with
the default `GITHUB_TOKEN`. That is the `bench-data` pattern. `main` keeps the
hand-maintained inputs (`ecosystem/README.md`, `exclude.txt`,
`accepted-divergences.toml`), which are policy and get reviewed like code.
`scripts/ecosystem-ledger.sh pull` materializes the measurements into a
checkout's gitignored `ecosystem/`, so every script still reads the same paths.

The pull request was paying for nothing:

- **It was not a gate.** A records-only diff is classified docs-only
  (`scripts/ci-docs-only.sh`), so CI ran nothing on it. Every guard that makes
  the numbers trustworthy (one binary/rakudo/index, the sandbox, provenance,
  "the newer mutsu commit wins", the history-row conditions) runs inside the
  workflow, before any commit exists.
- **It needed a whole agent routine to exist.** A pull request opened with
  `GITHUB_TOKEN` starts no CI, so the third amendment had a scheduled Claude
  Code session open, auto-merge, rebuild-on-conflict and clean up every
  night's branch — a moving part with its own failure modes, for a merge
  nobody reviewed.
- **It bloated `main`.** One corpus sweep rewrites ~1600 files (~15k lines);
  nightly, that is the bulk of `main`'s history by volume.
- **It made the records a merge-conflict surface.** Feature PRs that also
  rewrote a record conflicted with the nightly sweep, which is why the
  `ecosystem-dist-roulette` flow already stopped committing records
  (2026-10-01). With the records off `main`, the sweep is their only writer.

The rejected alternative's two reasons no longer hold. "The issue says *in the
repository*": the branch is in the repository. "Invisible to someone browsing
the project or reviewing a PR that changes compatibility": the browsing surface
is `site/ecosystem.html`, which `pages.yml` now rebuilds when a sweep completes
(the same `workflow_run` trigger `bench-data` uses), and the nightly records PRs
were by this ADR's own decision never reviewed. A PR that moves a distribution
states the re-measured verdict in its body instead
(`ecosystem-dist-fix`, step 7).

What does not change: everything this ADR decided about the numbers, the
`collect` job's "newer mutsu commit wins" rule (now against the ledger tip),
and `publish: branch` / feature-ref sweeps, which push `ecosystem/hold-*` on top
of the ledger for a human to fast-forward. A push the ledger rejects (it moved
during the run, which only a hand push can cause since sweeps are serialized)
fails the job instead of rebasing, because the apply decision was made against
the old tip; `scope: stale` re-measures what is left. Filing issues for new
root-cause clusters (§9), which the routine also did, is now its own skill,
[`ecosystem-cluster-filing`](../../.agents/skills/ecosystem-cluster-filing/SKILL.md),
run on demand or by a routine.

## Consequences

- The project gains a compatibility number that is defensible, reproducible, and
  moves when real compatibility improves — and a user-facing answer to "does my
  module work on mutsu?".
- `scripts/dist-compat-sweep.py` keeps its job as the **diagnostic sampler**
  (load-level buckets, root-cause grouping into `TODO_dist/TICKETS.md`); the new
  harness is the **exhaustive ledger**. The two share one implementation of the
  index reader, the tarball cache, the sandbox wrapper and the TAP parser, so
  the security-relevant code exists once.
  [docs/dist-compat-sweep.md](../dist-compat-sweep.md) "Planned deepenings §1"
  is fulfilled by this campaign and points here.
- The `regression` records become the highest-volume source of real,
  impact-ordered interpreter bugs the project has, at a moment when roast is
  mined out (PLAN.md §3). They feed the existing queue in the shape
  `scripts/dist-compat-tickets.py` already produces — root cause first, dists
  affected as the impact count — rather than a new process. **Borne out** by the
  first P5 batch, with one correction: the grouping had to be done over the
  ledger's own records rather than over that sampler's TSV rows (hence
  `scripts/ecosystem-tickets.py`), because the exhaustive ledger carries the
  `blocked_load` module errors and the per-file `first_failure` that the sampler
  does not.
- A rakudo upgrade moves the denominator. That is recorded per record and noted
  in the KPI history, and is the accepted cost of D2.
- Suites that need the network are invisible to the KPI (they fail on both
  sides, landing in `no_baseline`). This is a known, recorded blind spot, not a
  silent one.
- Committing ~1600 records is a few megabytes of JSON and a bounded per-sweep
  diff. Accepted in exchange for the data being *in the repository*, which the
  issue requires and which makes it browsable, diffable and reviewable.

## Implementation status

Phases are listed in [docs/ecosystem-parity.md](../ecosystem-parity.md) §7. **All
five are done**, and #7785 was closed on 2026-09-12: what this ADR describes is
now infrastructure that runs, and the work it feeds is per distribution and per
root cause, tracked one issue per cause rather than as one ecosystem issue.

| phase | state |
|---|---|
| **P1** — harness, dependency resolver, sandbox, record store, `--only`/`--prefix`/`--rollup` | **done** — `scripts/ecosystem-sweep.py` + `scripts/ecosystem_common.py`; validated on eight distributions, which surfaced real interpreter findings on the first pass |
| **P2** — first corpus sweep, the first KPI numbers | **done** (2026-09-11) — [run 34566091231](https://github.com/tokuhirom/mutsu/actions/runs/34566091231), all 1624 dists at one commit, 27/27 shards green: 41.2% dist / 53.6% file / 62.4% assertion parity, first `history.tsv` row appended |
| **P3** — `ecosystem/history.svg` in the README, `site/ecosystem.html` | **done** — the page is generated from the ledger by `scripts/gen-ecosystem-manifest.py`, wired into `pages.yml`, covered by `site/e2e.test.mjs` |
| **P4** — operator runbook | **done** — `.github/workflows/ecosystem-sweep.yml` is the nightly/dispatch path (D9's amendments) and docs/ecosystem-parity.md §8 documents both it and the local one. The local `make`-level wrapper P4 also listed was **dropped** (user decision, 2026-09-11): it would alias a documented command, and a Makefile line naming `scripts/ecosystem-sweep.py` fails `scripts/ci-docs-only.sh --check-inputs` (verified), whose only escape is taking the sweep scripts off the documentation allowlist and putting five build jobs back on every data PR |
| **P5** — root-cause grouping of the actionable records into issues | **first batch done** (2026-09-11) — `scripts/ecosystem-tickets.py` clusters the ledger by root cause, ranked by distributions affected; fifteen issues filed, covering ~330 distribution slots. Method, and the "a cluster is a hypothesis" rule it produced, in [docs/ecosystem-parity.md](../ecosystem-parity.md) §9 |

Two decisions were tested by the implementation rather than only argued:

- **D4/D5 (the flat closure) held.** The two sweeps now disagree usefully on the
  same distribution: `dist-compat-sweep.py` calls `Trie` `missing_dep
  (OrderedHash)`, while this harness resolves `OrderedHash` from REA and
  measures the distribution. That is the coverage the merged index buys.
- **D8 (the environment contract) is enforced at startup**, not documented and
  hoped for: a set `MUTSU_FUDGE`, a missing `bwrap` on a corpus run, or a `use
  Test` that does not reach the vendored `Test.rakumod` each abort the sweep.

`ecosystem/` deliberately carries no `summary.*` or `history.tsv` until P2: a
rollup over a handful of hand-picked distributions reads like a KPI and is not
one.

## 11. Campaign slice: inline modifiers in bracket subscripts (2026-09-14)

The next confirmed long-tail lead from #7988 was a statement modifier inside a
hash subscript: `%meta{S/…/ with $n.name}`. The minimised form is
`my %m; my $n = "ab"; %m{S/b/c/ with $n} = 1`, which rakudo evaluates with
`{:ac(1)}` while mutsu rejected the modifier as a second term.

The shared `parse_bracket_indices_inner` parser now hands its first expression
to the existing `try_inline_modifier` helper. This covers both hash and array
subscripts and reuses the same lowering already used by array and
parenthesised composers; no runtime dispatch special case is involved. The
regression is in
`t/collections/hash/hash-subscript-inline-modifier.t`.

The targeted `App::Ebread` remeasurement on 2026-09-14 (mutsu
`54ac7cb2a`, rakudo 2026.07, bubblewrap) changed all four provided modules from
the previous `blocked_load`/`raku_also_fails` state to `ok`. Its record is now
`red`, because `t/00-use.rakutest` triggers mutsu's separate exported-`MAIN`
usage dispatch after the `use-ok` assertion, while rakudo passes; the other two
test files had no rakudo baseline because their temporary-directory setup
failed. That runtime issue is outside this parser slice and remains for a
separate ticket.

The Red → `Red::Operators` import chain remains unclassified and is left for a
later #7988 slice. #8340 is a separate, already-closed issue and is not part of
this record.

## 12. Campaign slice: a custom minus prefix does not shadow pointy lambdas (2026-09-14)

The next Red lead was the `Red` → `Red::Operators` import chain. `Red::Operators`
declares `prefix:<->` and then uses pointy lambdas in method arguments, for
example:

```raku
$b.map(-> $v { $v ~~ Enumeration ?? $v.value !! $v })
```

The parser's user-defined prefix branch ran before the ordinary primary parser.
It matched the `-` in `->` as the custom minus operator, leaving `>` where the
pointy-lambda parser expected its parameter list. The built-in prefix matcher
already excludes `->`; the user-defined branch now does the same, reserving the
complete spelling for the pointy-lambda declarator.

The focused regression is
`t/oo/user-prefix-does-not-shadow-pointy-lambda.t`: it checks both an ordinary
pointy lambda and the `Red::Operators` ternary/map shape. `Red::Operators`
loads successfully under both mutsu and rakudo after the change. Remaining failures in the full Red
distribution are separate downstream dependency or runtime findings and are
not folded into this parser slice.

## 13. Campaign slice: `elsif` accepts a condition without intervening whitespace (2026-09-14)

The next Red lead was `elsif($attr.rw)` in
`MetamodelX::Red::Relationship`. Rakudo accepts a conditional branch whose
condition begins immediately with `(`, but mutsu required whitespace after the
`elsif` keyword and therefore reported the failure at the preceding `if`.
`parse_elsif_chain` now uses the existing zero-or-more whitespace parser before
the condition. The focused regression is
`t/control/if-elsif-condition-without-whitespace.t`, and the result was recorded
in the Red ecosystem ledger after re-measurement.

## 14. Campaign slice: preserve the boundary after a block-valued `do if` (2026-09-14)

The next Red lead was `Red::Driver::CommonSQL`, where a block-valued `do if`
expression is followed by a `qq[...]` expression on the next line. The full
statement parser consumed the newline after the `do if` block. In expression
context that left the outer parser with two adjacent terms and produced
`Confused: Two terms in a row`, although Rakudo treats the newline as the
statement boundary.

`restore_do_stmt_terminator` now restores a consumed trailing newline as well as
the existing semicolon case. The focused regression is
`t/lang/quoting/qq-after-do-if-block.t`. This is a parser-boundary fix; the
other Red failures, including `Red::Driver::Mock` and
`Red::Driver::SQLite::SchemaReader`, remain independent slices.

The targeted remeasurement on 2026-09-14 (mutsu `9d921b3fc`, Rakudo 2026.07,
bubblewrap) records `Red::Driver::CommonSQL` as `ok`. Its dependents now reach
their own role-composition failures instead of inheriting the parse error, and
`Red::Driver::SQLite` reaches the separate `SchemaReader` token-category
failure. Red remains `blocked_load` because those independent failures still
prevent the distribution's complete module load.

## 15. Campaign slice: generic rule-category names in grammar action methods (2026-09-14)

The next Red lead was `method modifier:<null>($/)` in
`Red::Driver::SQLite::SchemaReader`. This is an ordinary grammar action method
for the `modifier:<null>` candidate of a `proto rule modifier`, not a
user-defined operator declaration. mutsu left the angle-qualified suffix
unconsumed for unknown method categories, so it reported `Cannot add tokens of
category 'modifier'`; its action walk also only considered the `:sym<...>` and
bare-adverb spellings after the candidate's variant value had been selected.

The method-name parser now consumes angle-qualified and guillemet-qualified
generic suffixes on the method path, while the plain `sub` path retains the
Rakudo-compatible category diagnostic. Grammar action dispatch checks the
corresponding shorthand name after the existing `:sym<...>` and bare-adverb
forms. The focused regression is
`t/grammar/grammar-action-generic-rule-category.t`.

The targeted remeasurement on 2026-09-14 (mutsu `905aa67cc`, Rakudo 2026.07,
bubblewrap) leaves Red `blocked_load` with no comparable test files. The
`Red::Driver::SQLite::SchemaReader` lead moved from the token-category failure
to the independent `EXPORT` redeclaration failure in its import chain, while
`Red::Driver::SQLite` now exposes the same chain's role-composition failure.
Those remaining roots are separate #7988 campaign slices.

## 16. Campaign slice: nested multi `EXPORT` hooks (2026-09-14)

The next Red lead was the `Redeclaration of routine 'EXPORT'` failure in the
`Red` import chain. Red declares `multi EXPORT(+@experimentals)`, while
`JSON::Fast`, which Red loads transitively, declares an ordinary `sub EXPORT`.
The existing per-compilation-unit `EXPORT` scoping guard recognised the bare
`GLOBAL::EXPORT` key but not the arity-suffixed key used for a multi, so the
inner module saw the outer hook as a conflicting declaration.

The guard now recognises `GLOBAL::EXPORT/<arity>` entries and removes them for
the duration of a nested module load. The custom export path also dispatches a
multi hook with the actual `use` arguments when no bare hook exists. The focused
regression is
`t/modules/import-export/nested-export-sub-scoping.t`, which now covers a
`multi EXPORT(+@args)` outer hook as well as ordinary and `my` hooks.

The targeted Red remeasurement on 2026-09-14 moved the observed first failure
from `EXPORT` redeclaration to the independent
`X::Role::Composition::Conflict` in `Red::Driver::Pg`; the latter remains for a
separate #7988 slice.

## 17. Campaign slice: transitive role multi overrides (2026-09-14)

The next Red lead was the `X::Role::Composition::Conflict` raised while loading
`Red::Driver::Pg`. `Red::Driver::CommonSQL` does `Red::Driver` and defines
same-signature `multi` methods such as `is-valid-table-name` and `inflate`.
Rakudo treats the child role's candidate as replacing the inherited candidate;
mutsu retained both in the class method table and rejected the class before
dispatch.

Role composition now identifies role sources that are ancestors of a more
derived source with the same multi signature. The inherited source is removed
before dispatch unless the class explicitly composes that ancestor as well;
`class C does Child does Parent` therefore keeps the real conflict. The role
graph is used for this decision, while value-level constraints remain distinct
candidates. The focused regression is
`t/routines/dispatch/transitive-multi-override.t`.

The targeted Red remeasurement on 2026-09-14 (mutsu `f6d3f5c35`, Rakudo
2026.07, bubblewrap) confirms that `Red` and `Red::Driver::Pg` load past the
role-composition failure. The next independent load failures are the missing
`Metamodel` role in `MetamodelX::Red::SubModelHOW`, the required `prepare`
method conflict in `Red::Driver::Cache::Memory`, and the existing parser and
relationship/migration gaps; these remain leads for later #7988 slices.

## 18. Campaign slice: qualified `is` parents on roles (2026-09-14)

The next Red lead was `unit role MetamodelX::Red::SubModelHOW is
Metamodel::SubsetHOW`. Both block and unit role parsers read the name after
`is` with `ident()`, so they stopped at `Metamodel` and left `::SubsetHOW` in
the input. Red consequently failed with `Unknown role: Metamodel`, even
though Rakudo loaded the role successfully.

Both role declaration paths now use `qualified_ident()`, matching the class
and grammar declaration parsers. The focused regression is
`t/oo/role/role-qualified-is-parent.t`, with the unit-role fixture in
`t/lib/QualifiedRoleIsParent.rakumod`.

The targeted Red remeasurement on 2026-09-14 (mutsu `21a85185f`, Rakudo
2026.07, bubblewrap) changes `MetamodelX::Red::SubModelHOW` from the parse
failure to `ok`. Red remains `blocked_load` because the independent
`Red::Driver::SQLite::SQLiteMaster` type-object attribute lookup failure still
blocks its SQLite chain; `Red::Driver::Cache::Memory` and migration/relationship
leads remain separate slices.

## 19. Campaign slice: custom HOW methods keep explicit `$self` separate (2026-09-14)

The next Red lead was the independent type-object failure in
`Red::Driver::SQLite::SQLiteMaster`. Red's declaration-time role traits call
methods on a custom HOW using the `.^method` spelling, and those methods have
an explicit `Mu:U $self` parameter in addition to the HOW's implicit
invocant. mutsu dispatched the caret method against the type object itself and
then bound the explicit `$self` to the same `self` environment slot. A role
attribute default evaluated during that call consequently saw the HOW
invocant, not the value being composed.

The caret-method path now resolves the receiver's HOW and invokes the named
method with the receiver as its first explicit argument. Method compilation
and both method binders keep an ordinary `$self` parameter under the reserved
`$self` lexical key, separate from the implicit `self` invocant. During role
composition, attribute defaults run with a temporary `self` value representing
the partial mixin, and the surrounding environment is restored afterwards.

The acceptance test is
`t/oo/role/custom-how-explicit-self-and-role-default.t`. It exercises both the
read-only fast method path and the general binder, and passes identically under
mutsu and rakudo. The Red SQLiteMaster probe now reaches the independent
typed-hash failure in `%!relationships` (`∪=` stores a `Bool` where Red expects
an `Attribute`) instead of the type-object attribute lookup error. That
operator/typed-container issue, along with Cache::Memory and migration/
relationship leads, remains outside this slice.

The invariant pinned here is: for a method invoked as `Type.^m(...)`, bare
`self` is the HOW receiver and an ordinary `$self` parameter is the first
argument after it; role defaults must evaluate with the value currently being
composed. The Red ledger is remeasured after this slice so the changed frontier
and the new independent blocker remain visible in the campaign record.

## 20. Campaign slice: hash sub-signatures on later pointy parameters (2026-09-14)

The next Red lead was the `Missing block` reported at line 126 of
`Red::Driver::Mock`. Its `verify` method iterates over a hash with
`for %!when-str.kv -> Str $str, % (:$counter = 0, :$times, |)`. The first
parameter's pointy-header path already attached a following sub-signature, but
the path for later parameters only handled a plain variable or a standalone
destructuring pattern. It left the `(` after the anonymous hash parameter
unconsumed, so the enclosing parser reported the later `subtest` block as
missing.

The later-parameter path now delegates sigiled parameters carrying a
sub-signature to the existing complete signature parser and marks the result as
a block parameter. This preserves the existing `ParamDef` representation and
binding semantics for named defaults, nested destructuring, and the capture
slurpy. The focused regression is
`t/routines/signature/for-multi-param-hash-subsignature.t`, which passes under
both mutsu and rakudo.

The targeted Red remeasurement on 2026-09-14 (mutsu `4c8c5126e`, Rakudo
2026.07, bubblewrap, three attempts) changes `Red::Driver::Mock` from the
parse failure to the independent typed-hash `%!relationships` / `Bool`
failure. Red remains `blocked_load`; `Red::Driver::Cache::Memory`, the
relationship/migration leads, and the SQLite chain remain separate slices.

## 21. Campaign slice: literal multi candidates and role stubs (2026-09-15)

The next Red lead was the required `prepare` method conflict while loading
`Red::Driver::Cache::Memory`. `Red::Driver::Cache` requires a multi
`prepare(Str)`, while its parent `Red::Driver` also supplies the literal
`prepare("")` candidate. The role-stub matcher compared only positional type
signatures, so mutsu counted the literal candidate as a second implementation
of the general requirement and rejected the composed class.

Role-stub matching now includes literal values in the multi candidate
signature. A literal candidate therefore remains distinct from a general
implementation, while a general candidate cannot satisfy a literal role stub.
Runtime multi dispatch also ranks a matching literal candidate ahead of its
general type candidate. The focused regression is
`t/oo/role/role-stub-literal-candidate.t`, which passes identically under mutsu
and rakudo.

The targeted Red remeasurement on 2026-09-15 (mutsu `63fe9c1f5`, Rakudo
2026.07, bubblewrap, three attempts) changes `Red::Driver::Cache::Memory` to
`ok`. Red remains `blocked_load`; the typed-hash `%!relationships` / `Bool`,
migration and relationship, and SQLite leads remain separate #7988 slices.

## 22. Campaign slice: private typed object-hash union assignment (2026-09-15)

The next Red lead was the typed-hash failure while loading
`Red::Driver::SQLite::SQLiteMaster` and the related driver and migration
modules. Red declares `%!relationships{Attribute}` and populates it with
`%!relationships ∪= $attribute`. Set union stores `Bool` membership values, so
the attribute writeback path must apply `Any` to values and `Attribute` to keys;
it must not treat the complete `Any{Attribute}` declaration as a value type.

Private attribute container assignment now splits object-hash constraints into
their value and key parts, checks only the value part, and re-embeds both parts
in the stored hash metadata. This also preserves the typed `Attribute` key
after the set result is coerced back to a hash. The focused regression is
`t/oo/private-typed-hash-set-union.t`.

The targeted Red remeasurement on 2026-09-15 (mutsu `151f398fe`, Rakudo 2026.07,
bubblewrap, three attempts) moves `Red::Driver::Mock`, `Red::Driver::SQLite`,
`Red::Driver::SQLite::SQLiteMaster`, `Red::Driver::SQLite::SchemaReader`, and
`Red::Migration::Migration` past the typed-hash failure to the independent
missing `declares_method` method on `MetamodelX::Red::Model`. The migration
`Column` and `Table` API failures remain separate leads.

## 23. Campaign slice: local metamodel `declares_method` introspection (2026-09-15)

The next shared Red lead was a missing
`Metamodel::MethodContainer.declares_method` method while `MetamodelX::Red::Model`
composed its model roles. Red uses the local-declaration probe to decide whether
it must wrap a model's `BUILD` or `TWEAK`; an MRO lookup would be incorrect
because an inherited method must not count as a declaration by the model.

Class and grammar HOW dispatch now implements `declares_method` from the
canonical registry. It reports public methods, submethods, public accessors,
role-composed methods, and grammar tokens declared by the target itself. It
does not report private methods or inherited declarations. The native-MOP
dispatch gates and ClassHOW lookup recognize the method so both
`Type.^declares_method($name)` and the explicit HOW call form reach the same
implementation. The focused regression is
`t/oo/mop/metamodel-declares-method.t`, which passes under both mutsu and
rakudo.

The targeted Red remeasurement on 2026-09-15 (mutsu `ac3c83e2b`, Rakudo
2026.07, bubblewrap, three attempts) moves `Red::Driver::Mock`,
`Red::Driver::SQLite`, `Red::Driver::SQLite::SQLiteMaster`,
`Red::Driver::SQLite::SchemaReader`, and `Red::Migration::Migration` past the
missing method to the independent `Unknown function: create-resultseq` lead.
Red remains `blocked_load`; the migration `Column` and `Table` API failures
remain separate leads.

## 24. Campaign slice: exported routines in unit roles (2026-09-15)

`Red::ResultSeq` is a unit role which exports `create-resultseq`.  mutsu
deferred every role-body statement until composition, so `use Red::ResultSeq`
did not install that routine before `MetamodelX::Red::Model` called it while
composing a model.  Ordinary unit-module exports were unaffected.

Exported role-body subs now register at role declaration time in the role's
own package.  Their bodies still run only when called; the existing deferred
role-body path continues to handle composition-time statements.  The focused
regression covers ordinary, raw, capture-parameter, and unit-role exports.

The targeted Red remeasurement on 2026-09-15 (mutsu `04e87f887`, Rakudo
2026.07, bubblewrap, three attempts) moves `Red::Driver::Mock` past the
`create-resultseq` failure to `raku_also_fails`.  The SQLite and migration
leads remain independent.

## 25. Campaign slice: imported value terms preserve qualified names (2026-10-20)

The refreshed #7988 expectation-dump cluster contains eight distributions.
GEOS 0.0.5 still failed to load `GEOS::Geometry` at
`GEOS::Geometry.new`: the imported value-term parser consumed the `GEOS`
prefix and left `::Geometry` as a second term. A standalone fixture exporting
a value `A` beside a separately declared `A::B` reproduces the same failure
without NativeCall. The local term-symbol path already refuses a match followed
by `::`; the imported value-term path now applies that same boundary rule.

The focused regression is
`t/modules/import-export/imported-term-qualified-name.t`. Its six assertions
pass under Rakudo 2026.07 and both mutsu frontend modes. The existing RakuAST
frontend passing list was also exercised: 8,034 files passed on debug, and the
18 files hitting debug timeouts or performance ceilings passed on release
(204 assertions).

The three-attempt bubblewrap remeasurement at `6a5a319ad9` loads all five GEOS
modules, including Geometry, Reader and Writer. Its seven test files are
`no_baseline` on this host because Rakudo cannot locate `libgeos_c.so`; this
records a verified load-level parser fix, not whole-suite parity.

Two independent findings remain separate: #14145 records Iter::Able's private
nominal return constraint being mistaken for a definite return expression and
sent to EVAL; #14148 records Config::BINDish's parenthesized `handles(<keys
Bool>)` parser gap. The latter is the next concrete parser remainder.

## 26. Campaign slice: parenthesized handles word lists (2026-10-20)

The next named #7988 remainder, #14148, is Config::BINDish 0.0.18's
`has %!blocks is Map is built(:bind) handles(<keys Bool>)`. Parenthesized
handles items accepted quoted names and pairs but lacked the word-list form
already accepted outside parentheses. Both paths now use the ordinary
quote-word parser and the same static method-name lowering.

A bounded `Visit` implementation flattens nested positional lists for that
lowering, replacing a second copy of the literal/pair conversion. It preserves
the written handles term for RakuAST: parentheses contain a quoted string with
the `words` and `val` processors, including the original internal spacing.
New static lists do not become expression-backed delegation specs or introduce
runtime evaluation. Existing dynamic forms retain their previous positions;
excessively deep lists are refused instead of exhausting the Rust stack.

The regression files are `t/oo/trait/handles-parenthesized-wordlists.t` and
`t/rakuast/rakuast-handles-wordlists.t` (15 assertions, checked against Rakudo
2026.07 and both mutsu frontend modes). Internal tests pin static lowering,
the nesting bound, and refusal to add a new nested dynamic-evaluation surface.

The real Config::BINDish::Grammar load now advances past the line-64 parser
failure to an independent metamodel type check: its GrammarHOW does not
smartmatch Metamodel::ClassHOW, so AttrX::Mooish's attribute trait rejects it.
The reduced comparison answers True on Rakudo and False on mutsu; #14154
records this next, non-parser blocker. This parser slice does not claim that
the complete distribution is at parity.

## 27. Campaign slice: statement boundaries after modified try (2026-10-20)

The next named #7988 remainder, #14156, is RakuPM 1.1.3's
`try $tar.unlink if $built-internally;` before an `unless` statement.
The shared statement-modifier parser consumed the semicolon belonging to its
enclosing statement, allowing that enclosing parser to interpret the next
conditional as another modifier. Modifiers now leave explicit separators
to statement and semilist parsing, including the binding-statement path.

Statement-prefix terminator restoration shares validated current-buffer
slices with statement-list and modifier boundary checks. Heredocs can return
a rewritten buffer; inferring a consumed span by subtracting its length from
the original source could land inside a Unicode delimiter. Registered
heredoc buffers retain their existing static lifetime as a safe string
reference, without introducing another allocation or an unsafe conversion.

`t/exceptions/parser-try-statement-boundaries.t` pins ten cases against
Rakudo 2026.07 and both mutsu frontend modes: conditional and loop modifiers,
binding, caught and subsequent exceptions, empty statements, and a Unicode
heredoc condition. The real RakuPM::Author module loads with the complete
checkout dependency closure on both interpreters. Load success alone does
not establish whole-distribution test-suite parity.

## 28. Campaign slice: imported terms and package declarations (2026-10-21)

The next named #7988 remainder, #14179, is AttrX::Mooish 1.0.10's custom-HOW
test. Its CustomHOW module contributes constants named `class` and `role`
inside EXPORTHOW::SUPERSEDE; the primary parser consumed `role` as an
imported value before recognizing the anonymous role passed to `.^mixin`.
An exported same-named constant reproduces the problem too. Rakudo gives
package declaration syntax precedence over those values, while an explicit
categorical `term:<role>` still wins over declaration syntax.

Primary dispatch now separates explicit declared terms from the imported
value fallback, with class/role/grammar expressions between them. The parser
retains the existing ImportedTerm source distinction through RakuAST, so a
resolved imported `e` does not become the setting's numeric constant when
lowered. Value import names are lexical to their importing block; possible
hook re-exports are collected separately by a nested module-scan collector
that restores its enclosing collection on every exit path. This preserves
hook re-exports without leaving a block's imported names in its caller.

The focused regressions contain 22 assertions checked on Rakudo 2026.07 and
both mutsu frontend modes: private/exported declaration-name constants,
anonymous/named declaration expressions, categorical-term precedence,
lexical import scope, hook re-exports, public RakuAST shape and EVAL.

The real custom-HOW test now executes its first subtest instead of refusing
the line-185 role. Its remaining runtime findings are tracked independently:
#14241 records the missing EXPORTHOW::SUPERSEDE replacement of built-in HOWs;
#14242 reduces the attribute clearer's guarded proxy-construction recursion.
The lazy-builder failure remains under #14162 / #13264. Clearing the parser
refusal does not establish whole-distribution test-suite parity.

## Alternatives considered

- **Keep sampling instead of sweeping the corpus.** A random sample answers
  "how are we doing" but never answers "does *my* module work", which is half of
  what the issue asks for, and its number jumps with the seed.
- **Store the data on a side branch** (the `bench-data` pattern). Cheaper diffs,
  but the issue says *in the repository*, and a side branch is invisible to
  someone browsing the project or reviewing a PR that changes compatibility.
  *(Adopted after all by D9's fourth amendment, 2026-10-03, which explains why
  these two reasons no longer hold.)*
- **Measure only load success (extend the existing L0 sweep to the whole
  corpus).** Much cheaper, and genuinely useful — but "it loads" is not "it
  works", and the gap between the two is precisely the interesting part.
- **Publish an absolute pass rate.** Simpler to explain, but it reports the
  ecosystem's own breakage and the host's limitations as mutsu's failure, and it
  cannot be compared across machines or across time.
