# PLAN.md — mutsu implementation plan

> **This file is an outline of unfinished work — nothing more.** Each item says *what* is left and
> *where the detail lives*; it does not carry investigation notes, measurements, or progress logs.
>
> | kind of information | where it lives |
> |---|---|
> | completed work | [news/](news/) — one file per accomplishment |
> | open findings | GitHub issues on `tokuhirom/mutsu`, labelled `todo:ticket` / `todo:deep` / `todo:perf` — [docs/issue-workflow.md](docs/issue-workflow.md) |
> | which finding to pick up next | the `tier:*` labels on the issues themselves — `tier:S` first, then `tier:B`, `tier:N`; `tier:icebox` is out of the queue. Untiered `todo:*` issues are where the next triage pass starts |
> | architectural decisions | [docs/adr/](docs/adr/) |
> | non-whitelisted roast files | [docs/roast-compatibility.md](docs/roast-compatibility.md#non-whitelisted-roast-files-and-why) |
> | performance numbers | the bench CI (`bench-data` branch); how to read them: [docs/benchmarks.md](docs/benchmarks.md) |
>
> Do **not** append progress notes here. A GitHub issue or a new file under `news/` conflicts with
> nothing on merge; an append to this file conflicts with every other in-flight PR.

## Goal — a batteries-included Raku implementation

Build a **Raku interpreter where installing mutsu alone gives you a well-documented standard bundled
library, so you can write practical code immediately** — the Raku version of the positioning bun took
for JavaScript. Bundling is not new to Raku: [Rakudo Star](https://rakudo.org/star) has shipped the
compiler with a set of ecosystem modules (installed through zef, ~76 entries in its `etc/modules.txt`)
since 2010. mutsu's position is the delivery: one self-contained binary (mise, Docker, WebAssembly)
whose batteries are vendored verbatim, run against their own upstream test suites, and documented.
Four components:

1. **Fast-startup compatible interpreter** — maintain and expand raku compatibility. → §3
2. **Standard bundled libraries (batteries)**, every one documented. → §1
3. **Bundled package manager `mzef`**, vendoring the real Zef. → §1 B2
4. **Substrate quality** — GC (done, default on), JIT (done, default on), performance, error
   messages. → §2 / §4

### Standing rules

- **1 operation = 1 implementation** (user policy 2026-06-07). Write each Raku operation exactly once
  in the VM/native layer (`src/vm/` + `src/builtins/`); other call paths (EVAL, embedded regex
  blocks) **delegate** to it. When you find a duplicate, make the native one canonical and delete the
  copy.
- **Phase order is fixed by [ADR-0001](docs/adr/0001-gc-strategy-and-phasing.md)**: A (catch up) →
  A' → B (value representation + GC) → C (JIT). A, B and C have all landed; read the ADR before
  touching GC, Track B, NaN-boxing, or JIT.
- **Bundling policy is [ADR-0096](docs/adr/0096-batteries-adoption-policy.md)**, implemented by
  [BATTERIES.md](BATTERIES.md): adopt the upstream module verbatim and grow mutsu until it runs.
  Providing a module "natively" is banned going forward, and a performance measurement does not
  buy an exemption — speed justifies a transparent optimization, never a substitution under the
  real module's name. The JSON interception is retired
  ([#8183](https://github.com/tokuhirom/mutsu/issues/8183)), and `NativeCall` is being moved to
  the vendored upstream module ([ADR-11203](docs/adr/11203-nativecall-runs-upstream-via-the-backend-neutral-path.md),
  [#11203](https://github.com/tokuhirom/mutsu/issues/11203)).

### Release cadence and gate

(user decision, 2026-11-24)

- **About one release a month.** A month that does not meet the gate skips its release instead of
  shipping around it.
- **The gate:**
  1. The headline **dist parity in `ecosystem/summary.md` is 100%.** The KPI is defined in
     [docs/ecosystem-parity.md](docs/ecosystem-parity.md): out-of-scope distributions
     (`exclude.txt`) and accepted divergences (ADR-0130) stay out of it.
  2. The ledger's "Regressed since the previous ledger" section is empty.
  3. No open `release:A` issue.
- **Release work starts 24 hours before the release** (user decision, 2026-12-24). From then on
  `main` takes only the release's own work, and development goes on in a `post-vX.Y` branch. The
  whole cycle, including the upstream survey for the next release, is in
  [docs/release-process.md](docs/release-process.md).
- **Release mode.** In the days before that, only bug fixes, small fixes and localized perf
  land. New issues are triaged:
  - `release:A`: must fix before the release.
  - `release:B`: a small, safe wrong-answer fix.
  - `release:C`: a localized perf change.
  - Anything structural waits for the next cycle and gets no label.
- The mechanics of cutting a release are the
  [`cut-release`](.agents/skills/cut-release/SKILL.md) skill.

### Next release — v2.0 on 2026-12-25

(user decision, 2026-12-13)

- Feature, refactoring and ADR-implementation merges stop on **2026-12-23 JST**; from then on only
  bug fixes land. Until that date the lanes keep doing their own work as usual: the release is not
  a reason to defer or shrink an ADR, a feature or a refactor.
- The gate above applies. Ecosystem dist parity is **99.0%** (1338/1351, ledger 2026-12-15); the
  remaining red/partial/blocked distributions are the ecosystem lane's queue.

## Current phase (2026-12)

roast and the fez ecosystem run essentially end to end: roast is a regression guard (§3), the
nightly ecosystem sweep is at 99.0% dist parity, and the daily REA-only sweep (published on the
site from the `rea-data` branch) is at 560/569. The work now is:

1. **Performance.** The benchmark suite rows are mostly under Raku++; the clearly slow places are
   the ones *off* the benchmarks, recorded as `todo:perf` issues. Prefer a fix to a cost shared by
   many modules over tuning one slow module at a time — see §4.
2. **Small bug fixes** — `todo:ticket` issues, ecosystem and REA regressions.
3. **The rest of REA** — modules that do not run yet. A module that depends on rakudo internals
   (NQP, the compiler grammar) is out of scope, and a module whose own bug only happens to work on
   rakudo is not accommodated: such an issue is closed with the reason.
4. **The open architecture projects** of §0.

---

## 0. Architecture projects that must be finished

Each project here replaces a mechanism the interpreter outgrew, is spread over many PRs, and ends
in a **deletion** (for a coverage project, an empty missing list): it is done when the old path
is gone, not when the new one mostly works. None is a background campaign to drop when it gets
hard — keep working them alongside §1 (user decision, 2026-10-02). The list is open: a new project of this kind is added as one more item, with its ADR
and its deletion criterion.

- [x] **RakuAST is the frontend IR** — done
      ([ADR-10723](docs/adr/10723-rakuast-is-the-frontend-ir.md) §6.130; roadmap
      [#7564](https://github.com/tokuhirom/mutsu/issues/7564) closed 2026-12-15). Stages 1-3 are
      complete: the parser builds typed RakuAST nodes, the default frontend is the round trip and the
      legacy path is deleted. Stage 4 (slangs by execution, RakuDoc v2, `.DEPARSE`) and the leftover
      RakuAST bugs are individual issues.
- [ ] **Built-in methods are handler rows in the one method table** —
      [ADR-11276](docs/adr/11276-built-in-methods-are-handler-rows.md),
      [#11276](https://github.com/tokuhirom/mutsu/issues/11276): a built-in method is one
      registered row `(owner, name, shape, flags, handler)`, and calls reach it through that row
      and the call-site cache. This replaces the name-matching `match` cascades
      (`builtins/methods_0arg/`, `builtins/methods_narg/`, the slow-path arms in
      `runtime/methods*.rs`). Slices 1a/1b (the table, the `CallMethodMut` lane and its per-site
      memo) have landed; the remaining slices and their live status are in ADR §10 and the issue
      body; the end state (frame-bound built-ins, dispatch protocol intercepts, the `Seq` shape) is
      [ADR-21132](docs/adr/21132-method-rows-end-state.md) /
      [#21132](https://github.com/tokuhirom/mutsu/issues/21132), whose D6 is #11276's close
      condition. Each slice deletes the arms it moves. The completion criterion is ADR §6 slice 5: the cascades,
      `try_native_method_raw`'s name checks, `should_bypass_native_fastpath`,
      `native_method_row_table.rs` and the `native_call_unmodeled` counter are deleted, so rows are
      the only source of truth for both dispatch and `.^can`/`.^methods`. Progress is recorded in
      ADR-11276 §9, not here.
- [ ] **The slow-path fallbacks are retired.** AGENTS.md bans new slow-path / tree-walk
      fallbacks; the ratchet that makes the existing debt measurable landed with
      [#11510](https://github.com/tokuhirom/mutsu/issues/11510), and this item ends in its deletion.
      `make check-slow-path` counts `TODO: compile to bytecode` markers and the
      `call_method_with_values(` call sites under `src/vm/` per file
      (`scripts/slow-path-baseline.txt`; a count may fall without an edit, never rise), and
      `scripts/slow-path-survey.sh` sums the distinct `Class.method` shapes that still enter
      `run_instance_method` over `t/` and the roast whitelist. The completion
      criterion is the deletion of `run_instance_method`'s role as a fallback and of the
      `runtime/methods*.rs` slow-path cascades that serve **user-class** dispatch and the
      `eval_block_value` carriers. The built-in cascades are the previous item's (ADR-11276); this
      one covers what that ADR does not reach.
- [ ] **`Interpreter` is split into subsystems, and the lower layers stop naming the upper ones** —
      [ADR-10779](docs/adr/10779-interpreter-subsystems-and-upward-call-traits.md),
      [#10779](https://github.com/tokuhirom/mutsu/issues/10779). `struct Interpreter` keeps only the
      VM frame core and holds one type per subsystem. Each subsystem type owns its fields and states
      its own thread policy in `fork_for_thread`. The `pending_*` side channels become explicit
      parameters (D3); the end state of the remaining handoff fields is
      [ADR-21711](docs/adr/21711-remaining-handoff-fields-end-state.md)
      ([#21711](https://github.com/tokuhirom/mutsu/issues/21711)). The AST, parser, `Value`, `opcode`, `Env` and the GC reach the runtime only
      through narrow traits (D5). The field map behind the subsystem list is
      [docs/interpreter-state-map.md](docs/interpreter-state-map.md).
      - [ ] Phase 3 — extract the subsystems, one per PR. `make check-interp-fields` blocks new
            direct fields; an extraction adds its holder name to
            `scripts/interp-fields.d/<subsystem>.txt`. Phases 1-2 (helpers moved down, the
            field × file map) are done; which subsystems remain is in ADR-10779 §Implementation
            status.
      - [ ] Phase 4 — the crate split, a separate measured decision (ADR D7).
      The completion criterion is reached when these are deleted:
      - every `Interpreter` field outside the frame core and the subsystem holders;
      - the `pending_*` handoff fields;
      - the per-field body of `clone_for_thread`, which becomes one `fork_for_thread` call per
        subsystem;
      - every compiler → evaluator reference (done: the compiler is its own crate,
        `mutsu-compiler`, ADR-22524).

      Progress is recorded in ADR-10779 §Implementation status, not here.
- [ ] **The parser is its own crate (`mutsu-syntax`)** —
      [ADR-21905](docs/adr/21905-parser-in-its-own-crate-for-external-tools.md),
      [#21905](https://github.com/tokuhirom/mutsu/issues/21905): the tokenizer, parser and RakuAST
      frontend move into a crate that external tools can depend on without the runtime. Done when
      the parser builds as that crate with no dependency on the runtime.
- [x] **Every documented `nqp::` op is implemented** — done
      ([#11488](https://github.com/tokuhirom/mutsu/issues/11488) closed 2026-12-12):
      [docs/nqp-op-coverage.md](docs/nqp-op-coverage.md) shows 574 / 574 reachable ops implemented,
      with the rest recorded under "Not applicable". New representation-fidelity findings are
      individual issues.

RakuAST and the regex engine meet at the regex source tree ([ADR-0088](docs/adr/0088-rakuast-regex-boundary-tree.md)):
a regex the parser keeps as a tree is both what RakuAST renders and what `RxVm` compiles, so the
RakuAST work may not reintroduce a regex kept only as source text.

---

## 1. 🔋 Batteries — bundled libraries and distribution (main effort)

42 libraries are vendored under `modules/` and resolved with zero configuration; the release-time
gate runs their upstream suites against the shipped copies
([docs/batteries/testsuite-gate.md](docs/batteries/testsuite-gate.md)) and is **all-green, so a drop
below the whitelisted baseline is a regression to fix, not a baseline to accept**. Adding a battery
re-opens work: whitelist what passes with `scripts/battery-testsuite.sh --update`, then close the
gaps with general interpreter fixes.

### B1. Bundle set and documentation

- [ ] **Finalize the bundle list.** Selection criterion: "a web blog can be written with the bundle
      alone". Method and per-battery selection records:
      [docs/batteries/](docs/batteries/), [BATTERIES.md](BATTERIES.md). Candidate slots ranked by
      value: [python-stdlib-comparison.md](docs/batteries/python-stdlib-comparison.md).
- [ ] **Documentation per battery** — a usage document (no install needed, API, examples) for each
      bundled library. "Well-documented" is an explicit goal requirement, so this is mandatory when
      adding a module.
- [ ] **Working-module regression CI** (report-only, on main push; user policy 2026-06-28):
      continuously detect whether modules that once worked keep working.

### B2. mzef — the bundled package manager

Installing mutsu gives you `mzef`, which drives **upstream Zef itself** (`vendor/zef/`) — also the
project's strongest compatibility north star. Install, fetch, dependency resolution, and the test
phase all work end to end.

- [ ] **Live tracker: [docs/mzef-install-pipeline.md](docs/mzef-install-pipeline.md)** — phase table,
      what each fix unblocked, and the current frontier. Read it before picking up mzef work.

### B3. Distribution and tooling

Release tarballs (4 targets), the GHCR container image, and `mise use -g github:tokuhirom/mutsu` all
work; see `docs/mzef-install-pipeline.md`. The **REPL** (`--repl`,
`src/repl.rs`, plus the in-browser one at `site/repl.html`) and the **public WASM playground**
(`site/playground.html`, deployed to GitHub Pages by `.github/workflows/pages.yml`) both ship.

- [ ] **Language server** — designed in [docs/adr/0065-language-server-targets-ai-agents.md](docs/adr/0065-language-server-targets-ai-agents.md)
      (an AI agent is the primary consumer); implementation and status in
      [docs/language-server.md](docs/language-server.md). Next is **S5b: `references`** — start
      from [#7547](https://github.com/tokuhirom/mutsu/issues/7547) (a parser side table rather than
      spans on AST variants; first measure the phantom-reference rate that parser backtracking
      causes). S2's method half is deferred on a real design question (the receiver type); see
      the ADR's S2 findings.
- [ ] Debugger.
- [ ] Native binary output.

### B4. Module-compatibility frontier (the base of batteries)

- [ ] **★Ecosystem parity: per-distribution work** — the KPI itself is **built and running**; what
      remains is turning red records green, one distribution (or one root cause) at a time. The
      corpus is measured nightly and published, with per-distribution records and the chart
      `ecosystem/history.svg` on the `ecosystem-data` branch (`scripts/ecosystem-ledger.sh pull`). Pick work one of two ways — by **root cause** from the clustered
      issues (`scripts/ecosystem-tickets.py`, see docs/ecosystem-parity.md §9; the ten largest
      clusters are filed as `todo:*` issues), or by **distribution** (named, checked out with
      `scripts/checkout-dist.py`, or the next entry of
      `scripts/ecosystem-tickets.py --queue`, a fixed order over every failing distribution, each
      claimed through its tracking issue so parallel agents do not collide; what a sweep made worse
      is the "Regressed since the previous ledger" section of `ecosystem/summary.md`). Prefer a root cause when one covers several distributions; working the whole queue
      in order, never skipping an entry for looking hard, is what keeps the published figure honest.
      Method: [docs/ecosystem-parity.md](docs/ecosystem-parity.md);
      decisions: [ADR-0085](docs/adr/0085-ecosystem-testsuite-parity-measurement.md). The sweep is
      the **release gate** ("Release cadence and gate" above) but not a per-PR CI gate, so it does **not** close B1's
      "working-module regression CI" — that stays a separate item.
- [ ] **★Real-dist compatibility sweep** — run real fez dists under mutsu and fix the general bugs
      they surface. Ledger: [docs/dist-compat-sweep.md](docs/dist-compat-sweep.md). **The `--run-tests`
      axis is the sharper frontier**: running each loading dist's own suite with raku as the baseline.
      The next step is a fresh full-corpus sample (`scripts/dist-compat-sweep.py --run-tests`). Per bug: minimal repro → general fix → `t/`
      pin → PR. **Standing rule when reading a sweep**: verify any non-`missing_dep` bucket against
      `raku -I lib` before treating it as a mutsu bug — most turn out not to be.
- [ ] Other open module-compat findings are individual `todo:ticket` / `todo:deep` issues.

---

## 2. Substrate — GC, NaN-boxing and JIT have landed

The cycle collector (ADR-0003), NaN-boxing and the Cranelift JIT (ADR-0004) are done and default
on; biased refcounting (layer 3c) is frozen until a measured trigger. Do **not** restart a "GC
campaign". What is left:

- [ ] Profile-driven GC follow-ups (clone-traffic pruning, layer-3a hardening H1–H5):
      `docs/gc-post-3a-roadmap.md`. Optimization, not correctness.

---

## 3. roast — a regression guard

1440 of the 1455 roast files are whitelisted, `integration/` included, and every remaining file is
*non-goal*, *no oracle* or *unpassable*
([docs/roast-compatibility.md](docs/roast-compatibility.md#non-whitelisted-roast-files-and-why)).
Roast is not a work source: keep the whitelist green, and pick up a remaining file only when other
work happens to unblock it.

---

## 4. perf — the main effort of the current phase

The benchmark-suite rows are under Raku++ in their medians (the native-kernel and container-access
campaigns [#19288](https://github.com/tokuhirom/mutsu/issues/19288) and
[#19294](https://github.com/tokuhirom/mutsu/issues/19294) closed 2026-12-15), and `JSON::Fast` is at
its target ([#8673](https://github.com/tokuhirom/mutsu/issues/8673),
[#14774](https://github.com/tokuhirom/mutsu/issues/14774) closed). What is left is the code the
benchmarks do not cover.

**How to pick work.** Work from the recorded `todo:perf` issues; do not trawl the ecosystem ledger's
run times for new slow distributions. Prefer a cost that many modules share — found by profiling
many distributions together — over one slow module at a time. Canonical numbers come from the bench
CI, never a local run; compare warm before asserting a win
([ADR-0099](docs/adr/0099-regex-engine-performance-strategy.md) §2). Measurement protocol: the
[`perf-tuning`](.agents/skills/perf-tuning/SKILL.md) skill,
[ADR-0006](docs/adr/0006-baseline-interpreter-optimizations.md),
[docs/perf-callpath-scouting.md](docs/perf-callpath-scouting.md).

The shared heavy costs, in the order they pay off:

- [ ] **The routine / method call frame** —
      [#14633](https://github.com/tokuhirom/mutsu/issues/14633) (a call frame materializes no
      name-keyed `Env`), [#8880](https://github.com/tokuhirom/mutsu/issues/8880) (a method call
      re-resolves by name), [#18267](https://github.com/tokuhirom/mutsu/issues/18267) (the lean call
      frame and call plan, ADR-18244 stage D) and
      [#18274](https://github.com/tokuhirom/mutsu/issues/18274) (free variables as indexed outer
      references), with the method-object / wrapped-call replay of
      [ADR-12875](docs/adr/12875-wrapped-and-method-object-calls-replay-the-call-plan.md).
      [#7573](https://github.com/tokuhirom/mutsu/issues/7573) measures it on roast
      (`S04-declarations/state.t` is the one goal file still above rakudo).
- [ ] **Module load cost** — [#18012](https://github.com/tokuhirom/mutsu/issues/18012) (a warm,
      precompiled load re-runs BEGIN blocks and trait applications, ADR-0134 §1),
      [#18003](https://github.com/tokuhirom/mutsu/issues/18003) (`is native` traits) and
      [#7565](https://github.com/tokuhirom/mutsu/issues/7565) (`use Test` taxes hot loops).
- [ ] **Application benchmarks** — [#21074](https://github.com/tokuhirom/mutsu/issues/21074),
      Anton's Raku-Application-Benchmarks.
- Regex/grammar performance: read [ADR-0099](docs/adr/0099-regex-engine-performance-strategy.md)
  before touching it; new findings are individual `todo:perf` issues.
- [ ] Opcode leftovers: [docs/opcode-design-review.md](docs/opcode-design-review.md) §2/§5/§6.
- [ ] Biased reference counting (ADR-0001 layer 3c) — frozen; start only on a measured trigger and an
      updated ADR.

---

## 5. Concurrency and structural refactoring

Do not re-plan these — they are done: the
[shared worker pool](docs/adr/0020-shared-worker-pool.md) (ADR-0020), the whole-`locals`
clone/restore in `BlockScope` ([ADR-0018](docs/adr/0018-slot-addressed-lexical-capture-and-env-sync.md);
`docs/archive/lexical-scope-slot-campaign.md` is a historical record now), and `.^methods`/`.can` deriving
from the real dispatch table (ADR-0019 F1/F2).

- [ ] **Non-blocking `await` — ADR-0020's rejected alternative (b), kept as a standing axis.**
      mutsu's `await` is a blocking condvar wait (`SharedPromise::wait`,
      `src/value/value_async.rs`), as are `Lock`/`Semaphore` critical sections, so a blocked frame
      costs an OS thread and nested `await` of depth N materializes ~N of them.
      [ADR-0020](docs/adr/0020-shared-worker-pool.md) §2 chose the elastic pool that makes this
      correct rather than deadlocking; rakudo instead parks the frame on a continuation
      (`$*AWAITER`) and returns the worker to a *capped* pool. Doing the same here means turning
      every blocking point (`await`, channel receive, lock, sleep) into a suspension point and
      teaching the VM to unwind and restore native Rust stack frames — VM-scale, hence still
      deferred. [ADR-15967](docs/adr/15967-start-blocks-submission-order.md) §4.2 (Accepted
      2026-11-09) records the measured trigger (one OS thread per pending `await`: 303 vs rakudo's 4
      at nested depth 300) and the chosen mechanism when the axis opens (stackful tasks pinned to
      their worker, not heap frames); starting it still takes its own ADR, after ADR-15967 §4.1's
      shared-world / per-worker execution context. **No roast pressure remains** (all 99 S17 files are whitelisted); the motive is
      thread consumption under heavy concurrency, so start this only on a measured trigger and an
      updated ADR. **The [#8380](https://github.com/tokuhirom/mutsu/issues/8380) `Test::Scheduler`
      deadlock is NOT that trigger**: [ADR-0105](docs/adr/0105-promise-resolution-dispatches-through-the-promise-scheduler.md)
      (Accepted 2026-09-16, implemented 2026-09-26) measured that Rakudo's continuation is not what
      orders it, and fixed it with scheduler-routed promise resolution, a woken awaiter borrowing
      the resuming worker's slot, and no task overtaking its running submitter — leaving this axis
      untouched.
- [ ] **Improve error-message quality and bring edge-case panics to zero** — driven by roast
      pass/fail: `integration/error-reporting.t` and `weird-errors.t` for quality, and the
      deep-recursion `fatal runtime error: stack overflow` process abort for crashes. The panic
      surface itself is now ratcheted (`make check-panic-surface`,
      `scripts/check-panic-surface.py`), so it can only shrink from here — this item is the
      actual shrinking work.
- Individual concurrency bugs are individual `todo:ticket` / `todo:deep` issues.

---

## 6. QA & finalization — the compatibility gap roast no longer sees

Roast is a regression guard (§3), so the defects that remain are by definition the ones it does not exercise.
The backbone is **differential testing against the reference `raku`**: any program where mutsu and
raku disagree is a candidate defect, found objectively rather than guessed.

**Labor split (load-bearing).** Discovery, minimal-repro reduction, and triage are wide, mechanical
and parallelizable — farm them out. Interpreter **fixes stay under tighter control**: a breadth-first
agent is exactly what adds the slow-path fallbacks and test-specific hacks this repo forbids. The
deliverable of a discovery campaign is a **ranked backlog of minimal repros grouped by root cause**,
not a pile of speculative fixes.

**Align the language version.** Local raku is 6.d-default; docs may use 6.e. Prefer the stronger
signal "mutsu differs from raku **and** from the documented expectation" over a raw raku diff.

- [ ] **Doc-example differential sweep** — harness and triage rules:
      [docs/qa-doc-diff-harness.md](docs/qa-doc-diff-harness.md); backlog:
      [docs/doc-diff-backlog.md](docs/doc-diff-backlog.md). Start a resumed campaign with a fresh
      full-corpus sweep on current `main`; never trust an older survey after fixes merged.
- [ ] **Per-type method-coverage matrix** — harness landed (`scripts/method-coverage.raku`); run the
      full-corpus triage and fold the per-type hole list into the backlog.
- [ ] **Panic-zero sweep** — mutsu must never Rust-panic or process-abort on any input. Extend with
      parser fuzzing driven through the same harness with a "did it panic?" oracle. The panic-family
      surface (`unwrap`/`expect`/`panic!`/`unreachable!`/`todo!`/`unimplemented!` in `src/`, test
      scaffolding excluded) is ratcheted by `make check-panic-surface`
      ([#8186](https://github.com/tokuhirom/mutsu/issues/8186)); this item is driving it toward
      zero.
- [ ] **Error / exception parity** — differential-test that mutsu throws the right `X::` type with a
      matching message and payload, not merely that it fails. Corpus: `Type/X*.rakudoc`.

---

## Metrics

| Metric | Current | Target |
|---|---|---|
| Bundled libraries | **42 vendored**, upstream suites gated at release | 10+ bundled, all documented |
| mzef | install / fetch / resolution / test phase all work E2E | Full pipeline on the real fez index |
| Binary distribution | 4 release targets + GHCR image + mise ✅ | Achieved |
| Ecosystem dist parity (release gate) | **99.0%** (1338/1351, ledger 2026-12-15) | 100% at every release |
| REA-only sweep | **560 / 569** measurable dists (2026-12-15, daily, `rea-data` branch) | every in-scope dist green |
| roast whitelist | **1440 / 1455** | Achieved; every remaining file is non-goal, no oracle or unpassable |
| GC / JIT | **default on** ✅ | Achieved |
| RakuAST frontend (§0) | default and only frontend ✅ | Achieved |
| `nqp::` op coverage (§0) | **574 / 574** ✅ | Achieved |
| Built-in method rows (§0) | tracked in ADR-11276 §9 | every family migrated, then the cascades deleted |
| Slow-path fallbacks (§0) | `make check-slow-path`, `scripts/slow-path-survey.sh` ([#11510](https://github.com/tokuhirom/mutsu/issues/11510)) | marker and call-site counts at 0, survey shape count 0, then `run_instance_method` as a fallback deleted |
| Startup vs raku | **0.04×** | maintain |
| Benchmark suite vs Raku++ | medians under 1.0 on the bench CI | maintain; close the off-benchmark gaps (§4) |
