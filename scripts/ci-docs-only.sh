#!/usr/bin/env bash
#
# Decide whether a push/PR touches documentation ONLY, so CI can skip the
# ~25-30 min build+roast jobs for a change that cannot possibly affect them.
#
# Prints `true` or `false` on stdout. Always exits 0: any uncertainty
# (unknown event, missing API data, a path not on the allowlist below) prints
# `false`, i.e. run the full suite. A wrong `false` costs runner minutes; a
# wrong `true` lets an untested code change reach main, so every ambiguous
# case must resolve to `false`.
#
# Why an allowlist and not a `paths-ignore` denylist: `paths-ignore` at the
# workflow level makes GitHub never create the check run at all, which leaves
# the required status checks (`test`, `wasm-e2e`, ... -- see the
# repository ruleset for `main`) pending forever
# and the PR unmergeable. The supported way to skip a *required* check is to
# let the job exist and skip it with a job-level `if:` — a skipped job counts
# as success for branch protection. This script feeds that `if:`.
#
#   scripts/ci-docs-only.sh              # classify the current CI event
#   scripts/ci-docs-only.sh --self-test  # verify the classifier (runs in CI)
#   scripts/ci-docs-only.sh --check-inputs  # no build input may look like a doc
#   printf 'a\nb\n' | scripts/ci-docs-only.sh --classify   # classify a list
#
# It also answers the inverse question for the Miri gate (ADR-0013 §4 phase 4),
# which is expensive (~25 min) and only meaningful for GC/container code:
#
#   scripts/ci-docs-only.sh --gc-value                     # classify the event
#   printf 'a\nb\n' | scripts/ci-docs-only.sh --classify-gc-value
#
# Same fail-safe discipline, opposite default: an unclassifiable diff prints
# `true` there, because a skipped soundness check is a silently-unchecked merge
# while a needless one only costs runner minutes.
#
# And a third for `wasm-e2e` (ADR-19929), which is post-merge only (ADR-11581)
# except on a pull request that touches what that job tests:
#
#   scripts/ci-docs-only.sh --wasm-e2e                     # classify the event
#   printf 'a\nb\n' | scripts/ci-docs-only.sh --classify-wasm-e2e
#
# Same default as --gc-value: an unclassifiable diff prints `true`.
#
# And a fourth for the `EVAL($ast)` ratchet (ADR-23780 D4): `true` when the diff
# touches the front end, so that a pull request must run the whole list and not
# only the t/ files it touches:
#
#   scripts/ci-docs-only.sh --front-end                    # classify the event
#   printf 'a\nb\n' | scripts/ci-docs-only.sh --classify-front-end

set -u

# A path is documentation iff it matches one of these. Everything else --
# src/, t/, roast/, site/, modules/, vendor/, benchmarks/, crates/, tools/,
# Cargo.*, Makefile, roast-whitelist.txt, flaky-tests.txt, and every shell/mjs
# script under scripts/ -- forces the full suite.
#
# The test each entry has to pass is NOT "does this look like prose". It is
# "can any of the five build jobs read this file". `check_inputs` below turns
# that from a claim into something CI derives and enforces, so read it before
# adding an entry here.
#
# Deliberately NOT `**/*.md`: a README under modules/ or site/ sits next
# to files the build reads, and the blast radius of guessing wrong there is a
# silently-untested merge. Top-level *.md (PLAN, README, AGENTS,
# BATTERIES) is safe and covers the common case. Top-level
# *.tsv / *.svg is the same case in a different extension: HISTORY.tsv and
# HISTORY-pass.svg are the roast-history record and its chart, appended by
# scripts/roast-history.sh and read by nothing that builds or tests.
#
# `.claude/**` and `.agents/**` are agent configuration and agent-facing
# documentation (skills, settings). Nothing in the build reads either -- not
# cargo, not `prove`, not the roast runner -- so a change there cannot move a
# single test result, and adding a skill used to cost a full ~25 min suite for
# one markdown file. They are on the allowlist as whole directories rather than
# just their `skills/**` subtrees because the same argument covers everything
# CI ignores.
# (`.agents/` is where this repo's own skills live -- the table at the top of
# AGENTS.md points at `.agents/skills/` -- so leaving it off meant every
# SKILL.md edit paid the full suite. It was an oversight, not a distinction.)
#
# `ecosystem/**` is the zef-distribution parity ledger's directory. Its
# measurements moved to the `ecosystem-data` branch on 2026-10-03 (ADR-0085);
# what is left on main is its README and the sweep's two hand-maintained inputs
# (exclude.txt, accepted-divergences.toml). All of it is about *measuring*
# mutsu, never an input to it: nothing the build or the test suites run reads
# it. (The self-test cases below still use record paths: they pin the
# classification, whichever branch such a file would appear on.)
# NOTE the asymmetry with `site/`, which stays OFF the allowlist even for the
# generated ecosystem projection: `site/e2e.test.mjs` (the wasm-e2e job) loads
# `site/ecosystem.html` and cross-checks it against `site/content/ecosystem.json`,
# so those two really are build inputs.
#
# `.github/**` except ci.yml: issue templates, the release-note config, and the
# other workflows (pages, bench, docker, release, label-pr, ecosystem-sweep,
# claim-label, stress) are read by GitHub, not by any job here -- and each one is
# exercised by its own run, which the five build jobs tell you nothing about.
# `.github/workflows/ci.yml` is the exception and must stay off the allowlist,
# because it *defines* those five jobs: a change to it is precisely the change
# they exist to demonstrate, and skipping them would merge an edit to the test
# pipeline that has never once been executed. (`is_gc_value_path` below lists
# ci.yml for the same reason, in the same direction.)
#
# `scripts/*.py`: the Python under scripts/ is reporting and campaign tooling --
# ecosystem sweeps, roast/bench/backlog plots, manifest generation, one-off
# surveys. None of it is on the `make test` / `make roast` / ci.yml path, with
# the exceptions denied below. The shell and .mjs scripts are a different
# story (CI runs run-t-test.sh, run-roast-test.sh, check-site-snippets.sh, ...),
# so scripts/ as a whole stays off the allowlist.
is_doc_path() {
  case "$1" in
    docs/*|news/*|old-design-docs/*|raku-doc/*) return 0 ;;
    .claude/*|.agents/*) return 0 ;;
    ecosystem/*) return 0 ;;
    # Before `.github/*`: order decides, and this one must lose.
    .github/workflows/ci.yml) return 1 ;;
    # ci.yml's wasm-e2e job runs it, so a change to it must run that job.
    .github/scripts/install-wasm-pack.sh) return 1 ;;
    .github/*) return 0 ;;
    # `make check-t-layout` (a `make test` prerequisite and a CI step) runs it.
    scripts/migrate-t-layout.py) return 1 ;;
    # `make check-panic-surface` (likewise a `make test` prerequisite and a CI
    # step, #8186) runs it -- and it carries the ratchet's own baseline, so a
    # change to it must never skip the suite that enforces it.
    scripts/check-panic-surface.py) return 1 ;;
    # ci.yml's wasm-e2e job runs it to generate the Internals pages' data
    # before the site e2e test reads it.
    scripts/gen-internals-manifest.py) return 1 ;;
    # site/e2e.test.mjs renders the bench dashboard with it (#19402).
    scripts/bench-visualize.py) return 1 ;;
    # `make check-ast-walkers` and `make check-interp-construction` (part
    # of `make checks`) run these. Both sat on the allowlist unnoticed because
    # the CI checkout this guard ran in did not contain scripts/ at all.
    scripts/check-ast-walkers.py) return 1 ;;
    scripts/check-interp-construction.py) return 1 ;;
    # `make check-slow-path` (#11510), likewise one of `make checks`.
    scripts/check-slow-path.py) return 1 ;;
    # `make check-process-flags` (ADR-23783 D1), a prerequisite of it.
    scripts/check-process-flags.py) return 1 ;;
    # `make check-interp-fields` (ADR-10779 D4) runs it with --check.
    scripts/interp-field-matrix.py) return 1 ;;
    # `make check-frame-fixtures` (ADR-14843), likewise a `make checks` guard.
    scripts/check-frame-fixtures.py) return 1 ;;
    # `make check-exec-route` (a `make checks` step, #12299) runs it with --check.
    scripts/gen-exec-route.py) return 1 ;;
    # The PGO build and `make check-pgo-corpus` run this selector (#19700).
    scripts/pgo-corpus.py) return 1 ;;
    # `make check-pgo-corpus` and the PGO build run it (ADR-22730 D1).
    scripts/pgo-workloads.py) return 1 ;;
    # `make check-pgo-corpus` (its self-test) and ci.yml's footprint job run it (ADR-22730 D2).
    scripts/footprint.py) return 1 ;;
    scripts/*.py) return 0 ;;
    LICENSE) return 0 ;;
    */*) return 1 ;;          # any other nested path: not documentation
    *.md|*.tsv|*.svg) return 0 ;;   # top-level records only
    *) return 1 ;;
  esac
}

# Guard: nothing the build reads may be classified as documentation.
#
# Every entry in `is_doc_path` is a claim about *consumers* -- "no job in
# ci.yml reads this tree". Such a claim rots silently and in the dangerous
# direction: wire a new `scripts/*.py` into `make test` the way
# `scripts/migrate-t-layout.py` already is, and a change to it starts reading
# as documentation, skipping the very suite that runs it. Nothing would say so.
#
# So derive the claim instead of trusting it. Every repository path named by
# the Makefile or by ci.yml is a build input by construction; this fails if any
# of them is on the allowlist. Adding a genuinely-new input then costs one
# `return 1` line here rather than a silently-untested merge.
#
# Comment lines are stripped first: both files cite documentation in prose
# (`docs/flaky-test-policy.md`, `docs/adr/0075-...`), and a citation is not an
# input. Paths that do not exist are dropped -- the scan also picks up runner
# paths (`/etc/apt/sources.list`) and `target/<profile>/mutsu` fragments, which
# are noise, not repository files. Except under scripts/: every scripts/ path
# the two files name is a real file, so a missing one means this checkout is
# incomplete (ci.yml's `changes` job is a sparse checkout), and dropping it
# would turn the guard into a silent no-op. That is exactly what happened: the
# job checked out only this script, so every `scripts/*.py` input was dropped
# and two ratchet scripts sat on the allowlist for weeks.
#
# Only ONE hop is scanned. A path reached *through* a shell script that CI runs
# is not covered (scanning those too drowns the signal: run-roast-test.sh and
# friends cite docs/ and news/ in running text). When you add that kind of
# indirection, either name the file in the Makefile or ci.yml as well, or deny
# it in `is_doc_path` by hand. The two site tests ci.yml runs are scanned as
# well: they are the wasm-e2e job's own definition of what it reads, and
# scripts/bench-visualize.py (which site/e2e.test.mjs renders the bench
# dashboard with) sat on the allowlist while not scanned, so a dashboard-only
# PR skipped the job that tests it (#19402, ADR-19929). Their `//` comments
# are not stripped; every path they cite is a real input.
CI_INPUT_SOURCES="Makefile .github/workflows/ci.yml site/e2e.test.mjs site/concurrency.test.mjs"

check_inputs() {
  local f missing=0
  for f in $CI_INPUT_SOURCES; do
    [ -f "$f" ] || { echo "not ok - $f is not in this checkout" >&2; missing=1; }
  done
  if [ "$missing" -ne 0 ]; then
    echo "ci-docs-only --check-inputs: cannot run without the files above" >&2
    return 1
  fi

  local failures=0 path
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    if [ ! -f "$path" ]; then
      case "$path" in
        scripts/*)
          echo "not ok - $path is named as a build input but is not in this checkout" >&2
          failures=$((failures + 1)) ;;
      esac
      continue
    fi
    if is_doc_path "$path"; then
      echo "not ok - $path is read by the build but is on the documentation allowlist" >&2
      failures=$((failures + 1))
    fi
  done <<EOF
$(sed -E 's/^[[:space:]]*#.*$//' $CI_INPUT_SOURCES \
    | grep -ohE '(\.agents|\.claude|\.github|benchmarks|crates|docs|ecosystem|modules|news|old-design-docs|raku-doc|roast|scripts|site|src|t|tests|tools|vendor)/[A-Za-z0-9_./-]+' \
    | sed -E 's/[.,:;)]+$//' | sort -u)
EOF

  if [ "$failures" -ne 0 ]; then
    echo "ci-docs-only --check-inputs: $failures problem(s) with the build inputs above" >&2
    echo "Classified as documentation: deny the path in is_doc_path, or stop reading it from the build." >&2
    echo "Not in this checkout: widen the \`changes\` job's sparse-checkout in ci.yml." >&2
    return 1
  fi
  echo "ci-docs-only --check-inputs: no build input is on the documentation allowlist"
}

# Reads file paths on stdin, one per line. Empty input => `false`: an empty
# diff means we could not determine what changed, not that nothing changed.
classify() {
  local saw_any=0 path
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    saw_any=1
    if ! is_doc_path "$path"; then
      echo false
      return
    fi
  done
  if [ "$saw_any" -eq 0 ]; then
    echo false
  else
    echo true
  fi
}

# The Miri gate's trigger: does this change touch the GC / container-value code
# whose aliased-write soundness ADR-0013 pins? `crates/mutsu-core/src/gc/**` is the collector and
# the `Gc` primitive; `crates/mutsu-core/src/value/**` is every container representation that
# takes an aliased in-place write. The workflow and this classifier count too --
# a change to either must re-run the thing it controls.
#
# `src/vm/vm_call_state_guard.rs` is also explicitly listed: it is the ONE file
# outside `crates/mutsu-core/src/gc/**`/`crates/mutsu-core/src/value/**` that hand-rolls raw-pointer aliasing
# (RAII guards reaching `Interpreter` state across a live call boundary) and
# was the site of a real Stacked-Borrows UB bug that slipped through review
# TWICE because this gate did not cover it -- it was only caught when an
# unrelated `crates/mutsu-core/src/value/**` PR happened to trip the gate against the already-
# merged bug. Gate it explicitly so a regression here is never silently
# unverified again.
is_gc_value_path() {
  case "$1" in
    crates/mutsu-core/src/gc/*|crates/mutsu-core/src/value/*) return 0 ;;
    src/vm/vm_call_state_guard.rs) return 0 ;;
    .github/workflows/ci.yml|scripts/ci-docs-only.sh) return 0 ;;
    *) return 1 ;;
  esac
}

# Reads file paths on stdin. Empty input => `true`: an undeterminable diff must
# run the check, not skip it (the opposite default from `classify`, because the
# consequences are reversed -- see the header).
classify_gc_value() {
  local saw_any=0 path
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    saw_any=1
    if is_gc_value_path "$path"; then
      echo true
      return
    fi
  done
  if [ "$saw_any" -eq 0 ]; then
    echo true
  else
    echo false
  fi
}

# The inputs of the `wasm-e2e` job (ADR-19929): what it builds into the browser
# package and what its tests read. A pull request touching one of these runs the
# job; any other PR leaves it to the hourly run on `main` (ADR-11581). General
# `src/` code also reaches the wasm build, but gating on all of it would put the
# job back on nearly every PR -- the cost ADR-11581 removed -- so only the
# wasm-specific bridge is listed.
is_wasm_e2e_path() {
  case "$1" in
    site/*) return 0 ;;
    src/lib.rs|crates/mutsu-core/src/lib.rs|crates/mutsu-core/src/thread_compat.rs|crates/mutsu-core/src/wasm_*) return 0 ;;
    src/repl_session.rs|crates/mutsu-wasm/*) return 0 ;;
    Cargo.toml|Cargo.lock) return 0 ;;
    scripts/build-npm-package.sh|scripts/prepare-npm-package.mjs) return 0 ;;
    .github/scripts/install-wasm-pack.sh) return 0 ;;
    # Read by site/e2e.test.mjs and the job's own steps from outside site/.
    scripts/bench-visualize.py|benchmarks/bench-tracking.toml) return 0 ;;
    scripts/gen-internals-manifest.py) return 0 ;;
    .github/workflows/ci.yml|scripts/ci-docs-only.sh) return 0 ;;
    *) return 1 ;;
  esac
}

# Reads file paths on stdin; `true` when one is a wasm-e2e input. Empty input
# => `true`, as for classify_gc_value: an undeterminable diff runs the job.
classify_wasm_e2e() {
  local saw_any=0 path
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    saw_any=1
    if is_wasm_e2e_path "$path"; then
      echo true
      return
    fi
  done
  if [ "$saw_any" -eq 0 ]; then
    echo true
  else
    echo false
  fi
}

# What the `EVAL($ast)` ratchet tests (ADR-23780 D4): the parser, the RakuAST
# layer, the compiler, and the ratchet's own scripts. The list itself is not
# here: the files a pull request adds to it are run either way.
is_front_end_path() {
  case "$1" in
    crates/mutsu-syntax/*|crates/mutsu-compiler/*) return 0 ;;
    src/*rakuast*|crates/mutsu-core/src/*rakuast*) return 0 ;;
    modules/Rakudo-Core/lib/RakuAST/*) return 0 ;;
    scripts/rakuast-frontend.sh|scripts/run-t-ast-eval.sh|scripts/ast-eval-driver.raku) return 0 ;;
    scripts/flaky-retry.sh) return 0 ;;
    Cargo.toml|Cargo.lock) return 0 ;;
    .github/workflows/ci.yml|scripts/ci-docs-only.sh) return 0 ;;
    *) return 1 ;;
  esac
}

# Reads file paths on stdin; `true` when one is part of the front end. Empty
# input => `true`: an undeterminable diff runs the whole list.
classify_front_end() {
  local saw_any=0 path
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    saw_any=1
    if is_front_end_path "$path"; then
      echo true
      return
    fi
  done
  if [ "$saw_any" -eq 0 ]; then
    echo true
  else
    echo false
  fi
}

changed_files() {
  case "${GITHUB_EVENT_NAME:-}" in
    pull_request)
      # The API list is authoritative for a PR (the checkout is a merge commit,
      # so a local `git diff` against the base is not). --paginate covers PRs
      # larger than one page; the endpoint stops at 3000 files, which
      # `list_is_complete` below detects rather than guesses at.
      gh api --paginate \
        "repos/${GITHUB_REPOSITORY}/pulls/${PR_NUMBER}/files" \
        --jq '.[].filename'
      ;;
    push)
      # `github.event.before` is all-zeroes for a branch's first push and
      # unreachable after a force-push; both print nothing here, and an empty
      # list classifies as `false`.
      case "${GITHUB_EVENT_BEFORE:-}" in
        ''|0000000000000000000000000000000000000000) return 0 ;;
      esac
      gh api --paginate \
        "repos/${GITHUB_REPOSITORY}/compare/${GITHUB_EVENT_BEFORE}...${GITHUB_SHA}" \
        --jq '.files[]?.filename'
      ;;
  esac
}

# How many files the diff has according to the API, for the one event where that
# is knowable exactly. Empty when it is not.
api_file_count() {
  case "${GITHUB_EVENT_NAME:-}" in
    pull_request)
      gh api "repos/${GITHUB_REPOSITORY}/pulls/${PR_NUMBER}" --jq '.changed_files'
      ;;
  esac
}

# Did we read the WHOLE diff? Only a complete list may be classified, because
# truncation hides files and the hidden one could be `src/vm/vm.rs`.
#
# This replaces a count threshold (`over 300 files => refuse to classify`) that
# was a guess standing in for the question, and a bad one: the pull-request
# endpoint serves 3000 files, so the threshold refused ten times more diffs than
# could possibly be short, and every full-corpus `ecosystem/` sweep -- ~1300
# records, all of them on the allowlist, produced by a workflow that measures
# mutsu and cannot change it -- paid for five build jobs to confirm that
# recording what mutsu did does not change what mutsu does.
#
# So ask instead of guessing. A pull request states its own `changed_files`, so
# completeness is an equality, exact at any size: 1269 read of 1269 is complete
# and 3000 read of 4200 is not. A push has no such number to compare against --
# the compare endpoint answers with at most 300 files and does not say how many
# it left out -- so there, and only there, a count is still the whole signal:
# under 300 nothing was dropped, at 300 something may have been.
list_is_complete() { # list_is_complete <event> <api count> <count we read>
  local event="$1" api="$2" seen="$3"
  case "$seen" in ''|*[!0-9]*) echo false; return ;; esac
  case "$event" in
    pull_request)
      case "$api" in ''|*[!0-9]*) echo false; return ;; esac
      if [ "$api" -eq "$seen" ]; then echo true; else echo false; fi
      ;;
    push)
      if [ "$seen" -lt 300 ]; then echo true; else echo false; fi
      ;;
    # An event we do not know how to read a diff from is not a complete diff.
    *) echo false ;;
  esac
}

self_test() {
  local failures=0
  check() { # check <expected> <label> <files...>
    local expected="$1" label="$2"; shift 2
    local got
    got=$(printf '%s\n' "$@" | classify)
    if [ "$got" != "$expected" ]; then
      echo "not ok - $label (expected $expected, got $got)" >&2
      failures=$((failures + 1))
    else
      echo "ok - $label"
    fi
  }

  check true  'adr + news entry'        docs/adr/0016-x.md news/2026-07/y.md
  check false 'retired todo directory'  todo/tickets/z.md
  check true  'top-level plan'          PLAN.md
  check true  'roast data under docs/'  docs/data/raku-baseline.tsv
  check true  'vendored docs'           raku-doc/doc/Type/Str.rakudoc
  check true  'non-md under docs/'      docs/probes/pool-spawn.raku
  check true  'agent skill'             .claude/skills/rustc-too-old/SKILL.md
  check true  'agent settings'          .claude/settings.json
  check true  'repo skill'              .agents/skills/cut-release/SKILL.md
  check true  'repo skill helper'       .agents/skills/install-raku/install-raku.sh
  check false 'repo skill + src'        .agents/skills/x/SKILL.md src/vm/vm.rs
  check true  'skill + news entry'      .claude/skills/x/SKILL.md news/2026-09/y.md
  check false 'skill + src'             .claude/skills/x/SKILL.md src/vm/vm.rs
  check false 'src change'              src/vm/vm.rs
  check false 'docs + src'              docs/adr/0016-x.md src/vm/vm.rs
  check false 'workflow change'         .github/workflows/ci.yml
  check false 'test change'             t/regex.t
  check false 'roast whitelist'         roast-whitelist.txt
  check false 'script change'           scripts/run-roast-test.sh
  check false 'nested README'           modules/YAMLish/README.md
  check false 'Cargo manifest'          Cargo.toml
  check false 'empty diff'              ''
  check true  'ecosystem record'        ecosystem/dists/S/String--Utils.json
  check true  'ecosystem sweep'         ecosystem/dists/B/BTree.json ecosystem/history.tsv ecosystem/history.svg
  check false 'ecosystem + its site projection' ecosystem/dists/B/BTree.json site/content/ecosystem.json
  check false 'ecosystem + src'         ecosystem/dists/B/BTree.json src/vm/vm.rs
  check true  'issue template'          .github/ISSUE_TEMPLATE/ticket.md
  check true  'another workflow'        .github/workflows/pages.yml
  check true  'release-note config'     .github/release.yml
  check false 'ci.yml itself'           .github/workflows/ci.yml
  check false 'a script ci.yml runs'    .github/scripts/install-wasm-pack.sh
  check false 'ci.yml among workflows'  .github/workflows/pages.yml .github/workflows/ci.yml
  check true  'roast history record'    HISTORY.tsv HISTORY-pass.svg
  check true  'reporting python'        scripts/plot_roast_history.py
  check true  'ecosystem tooling'       scripts/ecosystem-sweep.py scripts/ecosystem_common.py
  check false 'a python make test runs' scripts/migrate-t-layout.py
  check false 'the PGO corpus selector' scripts/pgo-corpus.py
  check false 'the PGO workload corpus' scripts/pgo-workloads.py
  check false 'the footprint ratchet'   scripts/footprint.py
  check false 'the panic ratchet'       scripts/check-panic-surface.py
  check false 'internals site data'     scripts/gen-internals-manifest.py
  check false 'the bench dashboard'     scripts/bench-visualize.py
  check false 'the AST-walker ban'      scripts/check-ast-walkers.py
  check false 'the interp ratchet'      scripts/check-interp-construction.py
  check false 'the interp-fields ratchet' scripts/interp-field-matrix.py
  check false 'the frame-fixtures ban' scripts/check-frame-fixtures.py
  check false 'shell script'            scripts/run-t-test.sh
  check false 'node script'             scripts/check-site-snippets.mjs
  check false 'nested tsv'              t/fixtures/data.tsv

  check_complete() { # check_complete <expected> <label> <event> <api count> <read count>
    local expected="$1" label="$2"; shift 2
    local got
    got=$(list_is_complete "$@")
    if [ "$got" != "$expected" ]; then
      echo "not ok - complete/$label (expected $expected, got $got)" >&2
      failures=$((failures + 1))
    else
      echo "ok - complete/$label"
    fi
  }

  # A pull request states its own file count, so completeness is exact at any
  # size -- including the corpus-sweep data PR, which the retired 300-file
  # threshold refused for no reason.
  check_complete true  'pr: counts agree'        pull_request 1269 1269
  check_complete true  'pr: small diff'          pull_request 3 3
  check_complete true  'pr: empty diff'          pull_request 0 0
  check_complete false 'pr: list stops at 3000'  pull_request 4200 3000
  check_complete false 'pr: we read too many'    pull_request 1268 1269
  check_complete false 'pr: no count from api'   pull_request '' 5
  check_complete false 'pr: api count garbage'   pull_request 'null' 5
  # A push has no such number, so the compare endpoint's own 300-file ceiling is
  # the only thing that can be asked.
  check_complete true  'push: under the ceiling' push '' 299
  check_complete false 'push: at the ceiling'    push '' 300
  check_complete false 'push: over the ceiling'  push '' 301
  check_complete false 'unknown event'           schedule '' 4
  check_complete false 'unreadable count'        pull_request 5 ''

  check_gc() { # check_gc <expected> <label> <files...>
    local expected="$1" label="$2"; shift 2
    local got
    got=$(printf '%s\n' "$@" | classify_gc_value)
    if [ "$got" != "$expected" ]; then
      echo "not ok - gc/$label (expected $expected, got $got)" >&2
      failures=$((failures + 1))
    else
      echo "ok - gc/$label"
    fi
  }

  check_gc true  'gc primitive'          crates/mutsu-core/src/gc/gc_ptr.rs
  check_gc true  'container value'       crates/mutsu-core/src/value/aliased_mut.rs
  check_gc true  'gc among others'       src/vm/vm.rs crates/mutsu-core/src/gc/collect.rs
  check_gc true  'the workflow itself'   .github/workflows/ci.yml
  check_gc true  'this classifier'       scripts/ci-docs-only.sh
  check_gc true  'call-state-guard file' src/vm/vm_call_state_guard.rs
  check_gc true  'empty diff'            ''
  check_gc false 'unrelated src'         src/vm/vm.rs crates/mutsu-syntax/src/parser/mod.rs
  check_gc false 'docs only'             PLAN.md docs/adr/0013-x.md
  check_gc false 'value in another tree' modules/URI/lib/value.rakumod

  check_wasm() { # check_wasm <expected> <label> <files...>
    local expected="$1" label="$2"; shift 2
    local got
    got=$(printf '%s\n' "$@" | classify_wasm_e2e)
    if [ "$got" != "$expected" ]; then
      echo "not ok - wasm/$label (expected $expected, got $got)" >&2
      failures=$((failures + 1))
    else
      echo "ok - wasm/$label"
    fi
  }

  check_wasm true  'a site page'            site/index.html
  check_wasm true  'the e2e test'           site/e2e.test.mjs
  check_wasm true  'the wasm bridge'        src/lib.rs
  check_wasm true  'the wasm scheduler'     crates/mutsu-core/src/wasm_sched.rs
  check_wasm true  'the wasm crate'         crates/mutsu-wasm/src/lib.rs
  check_wasm true  'the session it wraps'   src/repl_session.rs
  check_wasm true  'dependencies'           Cargo.lock
  check_wasm true  'the npm package build'  scripts/build-npm-package.sh
  check_wasm true  'the bench dashboard'    scripts/bench-visualize.py
  check_wasm true  'bench tracking entries' benchmarks/bench-tracking.toml
  check_wasm true  'the internals manifest' scripts/gen-internals-manifest.py
  check_wasm true  'wasm-pack installer'    .github/scripts/install-wasm-pack.sh
  check_wasm true  'the workflow itself'    .github/workflows/ci.yml
  check_wasm true  'this classifier'        scripts/ci-docs-only.sh
  check_wasm true  'site among others'      src/vm/vm.rs site/assets/app.js
  check_wasm true  'empty diff'             ''
  check_wasm false 'unrelated src'          src/vm/vm.rs crates/mutsu-syntax/src/parser/mod.rs
  check_wasm false 'a test'                 t/regex/foo.t
  check_wasm false 'docs only'              PLAN.md docs/ci-pipeline.md
  check_wasm false 'other bench data'       benchmarks/bench-fib.raku
  check_wasm false 'a lib.rs elsewhere'     crates/mutsu-lsp/src/lib.rs

  check_front() { # check_front <expected> <label> <files...>
    local expected="$1" label="$2"; shift 2
    local got
    got=$(printf '%s\n' "$@" | classify_front_end)
    if [ "$got" != "$expected" ]; then
      echo "not ok - front/$label (expected $expected, got $got)" >&2
      failures=$((failures + 1))
    else
      echo "ok - front/$label"
    fi
  }

  check_front true  'the parser'            crates/mutsu-syntax/src/parser/mod.rs
  check_front true  'the compiler'          src/vm/vm.rs crates/mutsu-compiler/src/lib.rs
  check_front true  'the internal AST'      crates/mutsu-syntax/src/ast/routine_trait.rs
  check_front true  'the node model'        crates/mutsu-core/src/rakuast_model/mod.rs
  check_front true  'the node accessors'    src/builtins/method_table/instances/rakuast_accessors/a.rs
  check_front true  'the driver'            scripts/ast-eval-driver.raku
  check_front true  'the workflow itself'   .github/workflows/ci.yml
  check_front true  'this classifier'       scripts/ci-docs-only.sh
  check_front true  'empty diff'            ''
  check_front false 'the runtime'           src/vm/vm.rs src/runtime/builtins_sort.rs
  check_front false 'a test and the list'   t/regex/foo.t ci/rakuast-ast-eval-passing.txt

  # The allowlist cases above only pin what the rules *say*. Run the guard too
  # whenever the checkout has the files it reads, so a local run catches a
  # build input that drifted onto the allowlist; CI calls it as its own step so
  # a sparse checkout that omits them fails loudly instead of skipping it.
  local f have_sources=1
  for f in $CI_INPUT_SOURCES; do
    [ -f "$f" ] || have_sources=0
  done
  if [ "$have_sources" -eq 1 ]; then
    check_inputs || failures=$((failures + 1))
  else
    echo "ok - (skipping --check-inputs: $CI_INPUT_SOURCES not in this checkout)"
  fi

  if [ "$failures" -ne 0 ]; then
    echo "ci-docs-only self-test: $failures failure(s)" >&2
    return 1
  fi
  echo "ci-docs-only self-test: all cases pass"
}

case "${1:-}" in
  --self-test)          self_test; exit $? ;;
  --check-inputs)       check_inputs; exit $? ;;
  --classify)           classify; exit 0 ;;
  --classify-gc-value)  classify_gc_value; exit 0 ;;
  --classify-wasm-e2e)  classify_wasm_e2e; exit 0 ;;
  --classify-front-end) classify_front_end; exit 0 ;;
esac

files=$(changed_files 2>/dev/null)
count=$(printf '%s\n' "$files" | grep -c .)
complete=$(list_is_complete "${GITHUB_EVENT_NAME:-}" "$(api_file_count 2>/dev/null)" "$count")

if [ "${1:-}" = "--gc-value" ]; then
  # A diff we could not read in full must read as "run it" here, the opposite of
  # the docs-only default below.
  if [ "$complete" != true ]; then
    echo true
    exit 0
  fi
  printf '%s\n' "$files" | classify_gc_value
  exit 0
fi

if [ "${1:-}" = "--wasm-e2e" ]; then
  # As for --gc-value: a diff we could not read in full runs the job.
  if [ "$complete" != true ]; then
    echo true
    exit 0
  fi
  printf '%s\n' "$files" | classify_wasm_e2e
  exit 0
fi

if [ "${1:-}" = "--front-end" ]; then
  # As for --gc-value: a diff we could not read in full runs the whole list.
  if [ "$complete" != true ]; then
    echo true
    exit 0
  fi
  printf '%s\n' "$files" | classify_front_end
  exit 0
fi

# A diff we could not read in full must never read as "docs only".
if [ "$complete" != true ]; then
  echo false
  exit 0
fi
printf '%s\n' "$files" | classify
