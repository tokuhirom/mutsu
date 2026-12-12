# Agent environments: the local box vs. a remote container

`AGENTS.md` is written as a set of shell recipes, and most of them were first written on the
maintainer's own machine. Sessions actually run in **two different kinds of environment**, and a
recipe that is exactly right in one can be refused in the other — `gh pr create` works locally but
is refused in a remote container, and `.claude/worktrees/` sub-agent batches sized for a 12-core box
wedge a 4-core one. This file is the single place where those differences are recorded. When a
recipe elsewhere in the repo assumes the wrong environment, translate it with the tables below
rather than concluding that the task cannot be done.

## Which one am I in?

Check, do not assume — the same repo, the same branch and the same `AGENTS.md` are present in both.

| Signal | Local dev box | Remote container |
| --- | --- | --- |
| `$CLAUDE_CODE_REMOTE` | unset | `true` |
| `/root/.ccr/` | absent | present (agent proxy CA bundle, `README.md`) |
| `SessionStart` output | hook is a no-op | `session-start: environment ready` (see below) |
| `nproc` | 12 | typically 4 |
| `gh api graphql …` | works | refused with HTTP 403 ("GitHub GraphQL is not available from Claude Code sessions") |

One command that settles it: `[ -n "$CLAUDE_CODE_REMOTE" ] && echo remote || echo local`.
(`command -v gh` no longer tells them apart: remote containers ship `gh` too.)

**Local dev box** — the dedicated mutsu LXC container the maintainer develops in. `gh` is
authenticated via `~/.config/gh/hosts.yml`, rustup and rakudo are already installed, `.mise.toml`
pins the toolchain, and `target/` is warm across sessions.

**Remote container** — a fresh, ephemeral container created for a session started from the Claude
app or Claude Code on the web. The repo is cloned at session start, outbound HTTPS goes through a
session proxy, `gh` is installed and authenticated **for the REST API only**, and the container is
reclaimed when the session ends.

## GitHub operations

On the local box use `gh` as usual. In a remote container `gh` is present and authenticated, but
the session proxy refuses every **GraphQL** request, and `gh pr …`, `gh issue …`, `gh label …` and
`gh repo view` are built on GraphQL, so they fail with HTTP 403. What works there:

- **`gh api <REST path>`** — every operation below has a REST form;
- `gh run list|view` (including `--log-failed`) and `gh workflow list|run`, which use REST;
- the PR operations GitHub only offers through GraphQL (auto-merge, ready-for-review,
  review-thread resolution) via the proxy's `…/pulls/{n}/ccr/…` REST routes;
- a GitHub MCP server, when one is configured for the session (`mcp__github__*`; most sessions
  have none) — its tools work too.

Do not try to work around the 403 with `curl` and `GH_TOKEN`/`GITHUB_TOKEN`; use `gh api`. On the
local box `gh` must never be wrapped in `dotenvx run --`: the `GH_TOKEN` in `.env` is stale and
would override the working token.

`R` below is `repos/tokuhirom/mutsu`.

| Operation | Local (`gh`) | Remote (`gh api` REST) |
| --- | --- | --- |
| Open a PR | `gh pr create` | `gh api R/pulls -f title=… -f head=<branch> -f base=main -f body=…` |
| Read a PR / merge state | `gh pr view <n> --json state,mergeStateStatus` | `gh api R/pulls/<n> --jq '{state,merged,mergeable_state}'` (`dirty` = conflict) |
| PR diff | `gh pr diff <n>` | `gh api R/pulls/<n> -H 'Accept: application/vnd.github.diff'` |
| PR changed files | `gh pr diff <n> --name-only` | `gh api 'R/pulls/<n>/files?per_page=100' --jq '.[].filename'` |
| CI status of a PR | `gh pr checks <n>` | `gh api R/commits/<sha>/check-runs --jq '.check_runs[] \| {name,status,conclusion}'` |
| Failing job logs | `gh run view <id> --log-failed` | the same (`gh run` works), or `gh api R/actions/jobs/<job>/logs` |
| Enable auto-merge | `gh pr merge --auto --merge <n>` | `gh api -X PUT R/pulls/<n>/ccr/auto_merge -f merge_method=merge` |
| List workflow runs | `gh run list --branch <b>` | the same, or `gh api 'R/actions/runs?branch=<b>'` |
| Dispatch a workflow | `gh workflow run ecosystem-sweep.yml -f scope=stale` | the same, or `gh api -X POST R/actions/workflows/ecosystem-sweep.yml/dispatches -f ref=main -f 'inputs[scope]=stale'` |
| File an issue | `gh issue create --label …` | `gh api R/issues -f title=… -F body=@tmp/issue.md -f 'labels[]=todo:ticket' -f 'labels[]=lane:core'` |
| Add / remove a label | `gh issue edit --add-label …` | `gh api R/issues/<n>/labels -f 'labels[]=…'` / `gh api -X DELETE R/issues/<n>/labels/<name>` |
| Comment on an issue | `gh issue comment` | `gh api R/issues/<n>/comments -f body='Claiming: <branch>'` |
| Read an issue + comments | `gh issue view <n> --comments` | `gh api R/issues/<n>` and `gh api 'R/issues/<n>/comments?per_page=100'` |
| List issues | `gh issue list --label todo:ticket` | `gh api 'R/issues?state=open&labels=todo:ticket&per_page=100&page=N'` (also lists PRs: drop entries with a `pull_request` key) |
| Search issues / PRs | `gh pr list --search '<n> in:body'` | `gh api -X GET search/issues -f q='repo:tokuhirom/mutsu is:pr <n> in:body'` |
| Parent / sub-issues | `gh api graphql` (`parent`) | the issue's `parent_issue_url`; `gh api R/issues/<n>/sub_issues` |
| Update the branch from base | `git fetch origin main && git rebase origin/main` | the same |

`git` itself works identically in both (the remote container pushes through a git proxy), so
`git checkout -b`, `git commit`, `git push -u origin <branch>`, `git fetch`, and rebases need no
translation. `scripts/next-issue` works in both: it falls back to the REST endpoint when GraphQL
is refused.

Consequences worth spelling out:

- **`--merge`, never `--squash`.** Squash merging is disabled on this repository. In REST terms
  that is `merge_method=merge` (`rebase` is also allowed); `squash` fails and leaves auto-merge off.
- **Page explicitly.** `gh api --paginate` can stop after the first page in a remote container;
  loop over `per_page=100&page=N` until a page comes back short.
- **Adding a label with `POST …/labels` keeps the others.** The hazard is the other forms:
  `PATCH R/issues/<n>` with `labels`, `PUT …/labels` and the MCP `issue_write` `update` all
  *replace* the whole label set, silently dropping an issue's kind and tier. The rest of the issue
  conventions are in [issue-workflow.md](issue-workflow.md).
- **Wait to be woken by CI; do not poll it.** Locally, ONE `run_in_background` command that blocks
  until `gh pr checks` reports nothing pending and then exits — the harness notifies you when it
  does. Remotely, call `subscribe_pr_activity` and let CI results and review comments wake the
  session. Re-reading check runs on a run that is still going buys nothing; long local jobs follow
  the same rule through `scripts/dev wait` ([AGENTS.md](../AGENTS.md#long-jobs--scriptsdev-run-and-scriptsdev-wait-never-a-hand-written-wait)).

## Provisioning: rust, raku, the native C libraries and the sandbox

`.claude/hooks/session-start.sh` (registered as a `SessionStart` hook in `.claude/settings.json`)
installs the highest Rust version the repo declares, runs `.agents/skills/install-raku/install-raku.sh`
when `raku` of the release pinned in `.rakudo-version` is missing, installs the C shared libraries the bundled batteries `dlopen`, installs and
verifies `bubblewrap`, and warms the crate cache with `cargo fetch`. It is idempotent (~0.3s when
everything is in place) and does nothing on a local checkout unless `MUTSU_SETUP_FORCE=1` is set —
a developer machine is pinned by `.mise.toml` and owns its own toolchain.

The native-library list is the `NATIVE_LIBS` array at the top of `setup_native_libs()`, one
`"<soname> <apt package>"` row each. It currently holds a single entry, `libmysqlclient.so.21` /
`libmysqlclient21` (`libpq` and `libsqlite3` already ship in the base image). Note that
`default-libmysqlclient-dev` is *not* a substitute: on Ubuntu it pulls MariaDB's `libmariadb.so.3`,
which DBIish's `NativeLibs::Searcher.try-versions('mysqlclient', 16..21)` does not match. Installing
it costs about 2s on a cold container; the whole hook then takes ~0.14s on every later run.

`bubblewrap` is there for `scripts/ecosystem-sweep.py`, which confines every measured interpreter
run (unaudited third-party test suites) and refuses a corpus sweep without it. The hook does not
just install the package: it runs the same `bwrap --unshare-all --ro-bind / /` probe the CI workflow
does, because a container can ship `bwrap` and still deny the unprivileged user namespace it needs.
Verified working in the remote containers as of 2026-09-11, so an `--only` re-measure there keeps
the default sandbox; `--sandbox none` is for the case where the hook warned that the probe failed.
A *corpus* sweep still does not belong in a remote container — 4 cores and the disk allowance, not
the sandbox, are what rule it out (`docs/ecosystem-parity.md` §8.1 dispatches it to CI instead).

Last, the hook starts a **warm build**: `scripts/dev run warm-build -- nice -n 10 cargo test
--no-run`. A fresh container has no `target/`, and the debug test build is what `cargo test`
and every debug run need (~4.5 min cold on 4 cores), so it runs while the
session is still reading. `scripts/dev status` shows it. A cargo command on the same profile waits
on cargo's build lock and then reuses the result, and `nice` gives an interactive build the cores
first. `MUTSU_SETUP_NO_WARM_BUILD=1` skips it.

The hook also makes **release builds incremental** for the session by exporting
`CARGO_PROFILE_RELEASE_INCREMENTAL=true` through `CLAUDE_ENV_FILE`. Release is not incremental by
default, so touching one file of the one large crate rebuilt it in ~500 s on 4 cores; incremental,
the rebuild takes ~30 s. The binary measured 0-5% slower on the benchmarks and the same on 150
roast files. Shipped binaries come from CI, which never sees the variable, and a perf PR's final
wall-clock A/B sets it to `false` (see the `perf-tuning` skill).
`MUTSU_SETUP_NO_INCREMENTAL_RELEASE=1` skips it.

So **do not hand-install rustc, rakudo or bubblewrap at the start of a remote session** — it has
already happened, and `raku` is available as the oracle. If a build still fails with `E0658`, the
hook did not run (look for its `session-start: environment ready` line) and
`.claude/skills/rustc-too-old/SKILL.md` applies. When a version pin moves the hook follows it with
no edit; only the *sources* of the pins are hardcoded, so add a new one there if the repo ever
grows a `rust-toolchain.toml`.

## Cores, parallelism and sub-agents

The concurrency numbers in `AGENTS.md` and the `issue-backlog-pipeline` skill ("at most 3 concurrent agents that build") were measured on
the 12-core local box. **They are a ratio, not a constant** — on a 4-core remote container, roughly
one building agent is the equivalent, and running the batch inline in the main session is usually
better than paying for worktree copies of `target/`. Check `nproc`, `uptime` and `pgrep -c -x rustc`
before launching anything parallel; a two-digit `rustc` count is oversubscribed on any of these
boxes.

The same ratio applies to timings quoted anywhere in the repo: `make lint` at "about 5 minutes" and
the roast suite's wall-clock are 12-core numbers, so budget more on a smaller container. Run only
the specific tests your change touches while you iterate. The pre-publication gate is the same in
both environments: `scripts/dev gate` defaults to the **quick profile** everywhere
(ADR-0126, amendments 2026-10-02 and 2026-10-19). That profile runs the static checks, the default
clippy and the debug `cargo test`, then `prove` on the debug binary over the `t/`/`roast/` files
the branch touches and any `--focus PATH...`. It compiles the crate twice instead of about seven
times and builds no release binary; CI covers the other lint configurations and the full suites.
`scripts/dev gate --full` still runs everything when a change warrants it.

## Environment-only `make roast` failures — the remote container's fixed set

`make roast` cannot come back fully green in a remote container, for reasons that have nothing to do
with any change. The authoritative list is the data file
[`ci/known-env-failures.toml`](../ci/known-env-failures.toml): `scripts/dev gate` detects the host
conditions and classifies a failing file as `known_env` only when it matches an entry's exact shape
(failed test numbers, exit status, plan counts), so there is nothing to compare by eye
([ADR-0126](adr/0126-dev-job-runner-for-long-jobs-and-gates.md) §2.6). **These four files, and only
in these shapes, may be red when you publish**; anything in the gate's `unexpected` list is a real
failure and the "do NOT dismiss them as pre-existing" rule in `AGENTS.md` applies in full. When the
set genuinely changes, edit the data file, not this page.

| File | Condition | Why |
|---|---|---|
| `roast/6.c/S32-io/file-tests.t` | `uid0` | root bypasses permission bits |
| `roast/S16-filehandles/filetest.t` | `uid0` | the same |
| `roast/S16-io/eof.t` | `uid0` + `restricted-proc` | `Failed to open '/proc/1/environ': Permission denied` |
| `roast/S32-io/IO-Socket-Async.t` | `sandboxed-network` | times out part-way |

The first two are the same cause: both `chmod` a file and then assert `.r` / `.w` / `.x` is `False`,
and **root bypasses the permission bits**, so every such assertion is `True`. (Since `d268bd55`, ADR-0118 §2.7, the `~~ :rw` / `~~ :rwx` smartmatch forms share
the `.rw` / `.rwx` body, so their even-numbered twins fail for the same reason instead of passing.) Check with `id -u` —
`0` means these cannot pass, no matter how correct the interpreter is. They pass in CI, which runs as
an ordinary user.

`eof.t` is the same `uid 0` cause wearing a different shape. It scans `/proc/1` for the first entry
where `$file.f && $file.r` holds and opens it. As root `.r` is `True` for `/proc/1/environ` (mode
`-r--------`, owned by root), so the test picks it — and then the actual `open(2)` fails with
`EACCES`, because this container's PID 1 lives outside our namespace. `head /proc/1/environ` fails
as root too, so no interpreter change can make this pass here. An ordinary user gets `.r` `False`
there and picks a readable entry instead, which is why CI is green. The test aborts the file at that
point, which is why the shape is a bad plan rather than a `not ok`.

`IO-Socket-Async.t` times out part-way through in this container and passes in CI; the container's
network sandbox is the difference. The mechanism has not been pinned down further, so treat a *new*
failure shape there (a concrete `not ok`, rather than the timeout) as real.

Since [#8221](https://github.com/tokuhirom/mutsu/issues/8221) `make roast` propagates a failing
suite into its **exit status** (it used to report `tee`'s, always 0). So in a remote container the
target exits non-zero on these four alone: here, and only here, the status is not by itself the
verdict — the gate's `report.json` is. On the local box, and for `make test` everywhere, a non-zero
exit is a real failure.

Two things this list is not:

- **It is not a place to put a failure you cannot explain.** A new entry needs proof that the host
  is the cause. The discriminator is the `raku` oracle: run the file under `raku` itself (`raku
  roast/<path>.t`). Rakudo failing identically on this box proves the container is the cause,
  since rakudo does not contain your change. That is how `eof.t` was added here.
- **It does not apply to the local box**, which runs as an ordinary user with a working network.
  There, `make roast` is expected to be green.

## Environment-only `scripts/battery-testsuite.sh` failures

The battery gate is not part of CI (it runs at release time, and on demand when a change can affect
a bundled library's own code paths). Historically it could not come back green in a remote container
for one reason: **`libmysqlclient` was not installed**, so DBIish's MySQL files could not run. The
tell was a `NativeCall: symbol 'mysql_init' not found in 'this process': dlsym failed` raised from
`DBDish/mysql.rakumod`, and a `FAIL(ok=0/N,notok=0)` — zero assertions ran, none failed.

**The `SessionStart` hook now installs `libmysqlclient21`** (see "Provisioning" above), so this
should no longer happen. If you do see that shape:

| Files | Shape | Why |
|---|---|---|
| `DBIish/24-mysql-types.rakutest`, `24-mysql-types-json`, `25-mysql-common`, `26-mysql-blob`, `27-mysql-datetime`, `28-mysql-connection-lock` | `FAIL(ok=0/N,notok=0)`, or a `timeout 120` part-way through | no `libmysqlclient` in the container |

`ldconfig -p | grep -c mysql` returning `0` confirms it, and means the hook did not run or could not
reach the archive — re-run it by hand with `MUTSU_SETUP_FORCE=1 .claude/hooks/session-start.sh`
rather than treating the failures as environmental. The same two caveats as the roast list above
apply: confirm the failing set is a subset of these *by name*, and a `notok` greater than zero in any
of them is a real failure, not this.

Run the gate **alone** — two of them in a shared `tmp/battery-testsuite` workdir produce a false
REGRESSION — and remember it needs network access to fetch each upstream suite at its pinned commit.

## Disk

Local: `target/` and `.claude/worktrees/` are the two hogs; clean them per
`.agents/skills/reclaim-disk/SKILL.md`.

Remote: writable disk is a **fixed per-session allowance**, so `df` misleads — "Avail" near zero
with low "Used" means the allowance is spent, not that the machine is broken. Deletes still succeed
while writes fail, so on "no space left on device" remove build artifacts, caches and stale clones
(`target/*/incremental` first, per the same skill) and the freed space is immediately writable.

## Ephemerality

Both environments can disappear: the local LXC container may be destroyed at any time, and a remote
container is reclaimed after the session ends or goes idle. The rule is the same in both — **commit
and push promptly**; anything not pushed to a branch on `origin` is not saved. This is also why the
PR workflow insists an agent lands its own PR end-to-end instead of handing back an unpushed diff.

## What does *not* differ

Do not "adapt" these to the environment — they are the same everywhere, and a remote session is not
a licence to relax them:

- Build, test and run commands: `cargo build`, `make test`, `make roast`, `prove -e 'target/debug/mutsu'`,
  `MUTSU_FUDGE=1` for roast, `timeout 30` when running mutsu.
- The PR policy: never commit to `main`, always a feature branch and a PR, auto-merge with `--merge`,
  verify the PR is not `DIRTY` right after opening it, fix CI forward on the same branch.
- Repository artifacts (commits, PR titles/bodies, docs, `news/`, ADRs, code comments) are written
  in English even when the conversation is in Japanese.
- Temporary scripts go to the project-local `tmp/`, never to `/tmp/`.
- Issues and PRs are only ever filed against `tokuhirom/mutsu`.
