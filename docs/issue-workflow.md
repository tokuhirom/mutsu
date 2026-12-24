# GitHub issues — the open-findings queue

Discovered bugs and missing features that are too large to fix right now are
tracked as **GitHub issues on `tokuhirom/mutsu`**, one issue per finding.

This replaced the in-repo `todo/` directory on 2026-09-08. The 57 files that
were open at that point were migrated verbatim; the frozen slug-to-issue map is
[todo-issue-map.md](todo-issue-map.md), which is what resolves the `todo/...md`
paths still cited from older ADRs, `news/` entries and source comments.

## The one hard constraint

**Only ever file, edit, label, comment on or close issues in
`tokuhirom/mutsu`.** Never touch issues in any other repository — above all not
the Raku organization's (`roast`, `raku-doc`, `rakudo`), where an AI has
actually mis-filed a mutsu issue before. This applies to pull requests too. If a
task seems to want an issue elsewhere, stop and ask the user.

## Why issues and not files

A file path is not a durable reference. A resolved finding is `git mv`d to
`news/YYYY-MM/<slug>.md`, so every code comment, ADR and news entry that cited
its `todo/...md` path rots the moment it is fixed — at migration time **108 of
the 122 distinct `todo/` paths cited from `src/` were already dangling**. An
issue number survives being closed, so an issue reference in a code comment
keeps resolving forever, and GitHub shows the PR that closed it.

Issues also give the backlog things a directory of files cannot: cross-linking
between findings, the PR that closed one, a comment thread recording an
investigation that did not end in code, and — the reason the `working` label
below exists — a place for parallel agents to see what someone else already
started.

## Labels

Independent axes: the kind, the tier, and a few markers. None of them reuses the
`feat` / `fix` / `perf` / `docs` / `maintenance` labels that `label-pr.yml`
applies to *pull requests* for release-note categorization.

### Kind — what sort of work it is

Every open issue carries exactly one of these four:

| Label | Meaning |
| --- | --- |
| `bug` | The result differs from Rakudo's, or something Rakudo has is missing: a wrong answer, a crash, a hang, a missing method, a parse gap, a missing or wrong diagnostic. |
| `todo:perf` | mutsu is *correct but slow*. Split out because the **process** differs: it needs profiling rather than a guessed change, it closes on a measured goal (below), its numbers must come from the bench CI (see "Benchmark numbers in documents" in `AGENTS.md`), and its implementation agent must run **solo** — parallel perf agents produce measurements that drift and never converge. |
| `refactor` | Internal restructuring that no Raku program can observe: a crate split, retiring an old mechanism, redundant clones. |
| `enhancement` | None of the above: something new that Rakudo does not define (a language binding, a tool), or upkeep such as moving to a new Rakudo release. |

**The kind does not say how big the work is.** Until 2026-12-24 the kinds were
`todo:ticket` (small) and `todo:deep` (needs a design); the user retired both,
because almost nothing left in the queue is an unimplemented feature and the
split no longer told anyone anything. An issue that needs a design says so in
its body, and one that is *waiting* on a design decision is `icebox:decision`.
Older ADRs, `news/` entries and closed issues still use the old names.

**Which kind a finding gets.** `todo:perf` is decided by the *next step*, not by
the flavour: a finding is `todo:perf` only if its own next step is
measurement/profiling, or the fix is perf-only, or it is blocked purely on a
design/perf tradeoff. **A perf-flavoured finding that also fixes a genuinely
wrong answer is a `bug`** — correctness ranks above speed, and burying it under
`todo:perf` would hide a real bug behind a benchmark.

The kinds are a guide, not a wall. Relabel freely: a `todo:perf` finding that
profiling reveals to be a wrong answer rather than a slow one becomes a `bug`.

### `ecosystem` — the issue blocks keeping the ecosystem at 100%

A third, **independent** label (not a kind, not a tier): put `ecosystem` *in addition to* the
kind/tier labels on an issue **only when it blocks keeping the zef ecosystem at 100%** (user
decision, 2026-11-22). That means a distribution's own test file in `ecosystem/` **fails, hangs,
times out (the sweep's 240 s per-file limit, or the test's own time assertion) or is flaky** under
mutsu where raku passes it. The test is "does a dist file differ from raku because of this?", not
"did it come up while in an ecosystem session" and not "does it make a dist faster".

- **Do not** put it on an issue that only makes a distribution slower while its files still pass
  within the limits; that is a plain `todo:perf` issue, tiered by its own merit.
- **Do not** put it on a finding filed while working a dist that blocks no file (a bug the dist
  happens to avoid, a gap found by reading its code).
- Such an issue is **`tier:S`** (see the tier table). The two labels move together: when the
  blocking file starts passing for another reason, or a re-measure shows it only slow, drop
  `ecosystem` and re-tier; when a slow-but-passing issue starts timing out, add both.

It is how the ecosystem blockers are listed (`label:ecosystem`); it never replaces the kind, and it
is unrelated to the `ecosystem:lock` label, which marked the retired lock board. The filer
sets it when the criterion holds (no triage needed); anyone may add or remove it as the state of
the blocking file changes.

### `roast` — the issue moves a roast test

Like `ecosystem`, an **independent** label added on top of the kind/tier labels: put `roast` on
every issue whose fix makes a `roast/*.t` file pass more subtests or stop aborting — a file
in the non-whitelisted table of `docs/roast-compatibility.md`, a regression found by re-measuring
that table, a finding filed while triaging a failing roast file (user decision, 2026-10-14). The test is "would
closing this move a roast file?", and the issue body names the file. It is how the roast work is
listed (`label:roast`); it never replaces the kind. The filer sets it; anyone may add it later to
an older issue that turns out to qualify.

### A `todo:perf` issue states its goal, and closes when the goal is met

"Faster" has no end, so a perf issue without a stated goal can never be closed
and the queue only grows (user decision, 2026-09-24). Every `todo:perf` issue
therefore carries a **`## Goal (close condition)`** section — the template
starts with it — naming **one metric, where it is read, and the threshold**.
The goal follows from why the issue was filed; there are three shapes:

| Filed because | Goal | Read from | Met when |
| --- | --- | --- | --- |
| mutsu is slower than rakudo on a workload | the ratio the filer wants, e.g. "faster than rakudo" or "under 5x rakudo" | the named row of the bench CI `wall` series on the `bench-data` branch (`scripts/bench-data.py cat wall`) (same-runner raku ratio), or a named script run against `raku` on the same box | the latest `main` row is at or under the threshold |
| a change made mutsu slower (a regression) | back to the pre-regression speed | the same bench row, before and after the offending commit (name both hashes) | the latest `main` row is within noise of the baseline — **within 3%** unless the issue names another tolerance |
| an operation's complexity is worse than it should be (a `Rakudo: O(..)` / `MoarVM: O(..)` suffix, or an order visibly wrong for the algorithm) | the correct order, e.g. `O(1)` per call instead of `O(n)` | the family's `scripts/*-complexity-check.sh` case, or a scaling repro that doubles `n` | the measured growth matches the target order and the `// Cost:` suffix is gone. **A constant-factor speedup does not meet an order goal** — fix the algorithm, not the constant. |

Rules that follow from it:

- **No goal, no work.** An old `todo:perf` issue without the section gets one
  written — as an edit to the body, derived from what the issue already says
  (or, when the body is too large to rewrite safely through the API, as a
  comment carrying the same `## Goal (close condition)` heading) —
  before anyone starts on it. If the issue is too vague to derive a goal from,
  ask the user rather than inventing an easy one.
- **Announce the goal when you start.** When you pick up a `todo:perf` issue,
  tell the user, in one or two lines, the goal you are working toward
  (metric, source, threshold, and the current value). This is an announcement,
  not a question: do not wait for a reply before starting.
- **Close exactly when the goal is met, not before and not later.** The PR whose
  change meets it says `Closes #NNNN` and quotes the measurement. A PR that only
  moves toward it says `Refs #NNNN` (see the `perf-tuning` skill §5). An issue
  whose goal was met by some other change — a regression fixed as a side effect,
  a bench row that crossed the line — is closed with a comment citing the row or
  script output that shows it; no PR needed.
- **The goal is fixed once announced.** Do not loosen it so the issue can close.
  Tightening it, or deciding the goal was the wrong one, is the user's call; if
  you meet the stated goal and see a further worthwhile target, close the issue
  and file a new one for the new goal.

### `perf:*` — what kind of slowness a `todo:perf` issue records

The `todo:perf` queue mixes three different things (user decision, 2026-12-12):
a measured fact kept for the record, a symptom that broad structural work will
remove, and a hot spot that needs its own fix. Treating them alike makes the
queue look like ~120 independent jobs when only part of it is. So every open
`todo:perf` issue carries **exactly one** of these labels, in addition to
`todo:perf` (never instead of it):

| Label | Meaning | How it is worked |
| --- | --- | --- |
| `perf:record` | **A record of a measured fact**, usually "this distribution's test file is N× slower than rakudo". It names no single cause; it exists so the gap is not forgotten and can be re-measured. | Not worked directly. Re-measure it now and then; close it when its goal is met (often as a side effect of other work), or relabel it once profiling finds a concrete cause: file that cause as its own `perf:bottleneck` / `perf:structural` issue and link it. |
| `perf:structural` | **Absorbed by structural work.** The cost comes from a broad property of the VM or the call path — instructions per opcode (#8819 and its kin), the general binder / call-path work, env mirroring, container layout — and is expected to vanish as that work lands, without a fix of its own. | Do not fix it in isolation (a local patch would be a band-aid on a path that is being rebuilt). Make it a sub-issue of the carrier issue where one exists, and re-measure it after each carrier slice; close it when its goal is met. |
| `perf:bottleneck` | **A real, individual bottleneck**: profiling points at one specific mechanism (a per-call re-derivation, an O(n) step, a cache that never hits) that a targeted change can remove. | The perf agent's work items. Pick these before the other two. |

- **Classify by the next step, as with the kinds.** Ask "what would close this?":
  only re-measuring → `perf:record`; finishing a named structural campaign →
  `perf:structural`; a targeted change at a known spot → `perf:bottleneck`.
- **The filer sets it.** A new `todo:perf` issue gets its `perf:*` label when it
  is filed; anyone may relabel as profiling or structural work changes the
  picture (a `perf:record` that is diagnosed, a `perf:structural` whose
  carrier landed without fixing it, which makes it a `perf:bottleneck`).
- It does not replace the goal: a `perf:*` issue of any kind still needs its
  `## Goal (close condition)` section and closes exactly when that is met.

### Tier — how much it matters

Assigned by a triage pass over the open backlog, not by the filer. Leave it off
when you file; a missing tier just means "not yet triaged", and listing the open
issues that carry no `tier:*` label is where the next pass starts.
Effort is not part of the tier: `tier:S` outranks everything regardless of how
much work it is.

| Label | Meaning |
| --- | --- |
| `tier:S` | Soundness. Silent data loss, hangs, wrong answers with no diagnostic. Also every `ecosystem` issue (a distribution's own test file fails, hangs, times out or is flaky against raku), and every row of the bench CI `wall` series where mutsu is slower than rakudo (user decisions, 2026-11-22). |
| `tier:B` | Broad correctness — a whole language construct, or a large slowdown that still passes. |
| `tier:N` | Narrow correctness, diagnostics, permissiveness. |
| `tier:icebox` | Not in the queue. **Why** it is not is a separate label — see the icebox-reason axis below, which every `tier:icebox` issue also carries. |

### Icebox reason — why an iceboxed issue is not queued

`tier:icebox` says an issue is out of the queue; it does not say *why*, and the
reasons are not interchangeable. One is unblocked by somebody making a decision,
another by an unrelated PR merging, another by nothing at all. Carrying them
under one label made the whole icebox read as "ignore this", which is wrong for
three of the four.

**Every `tier:icebox` issue also carries exactly one `icebox:*` label**, chosen
by a single question: *what would make this actionable?*

| Label | Meaning | What makes it actionable |
| --- | --- | --- |
| `icebox:decision` | A design or product call has to be made before any code. The shape of the fix is genuinely open — typically the body says it "wants an ADR paragraph", or names a measurement whose result decides the design. | Somebody deciding: an ADR, an amendment to one, or a user call on a question AGENTS.md reserves for them. |
| `icebox:blocked` | The design is settled; it waits on *other* work landing — another issue, or a slice of an ADR that already exists. **The body must name the blocker** as an issue number or an ADR slice. A blocker named only as a `todo/...md` path is stale: add a comment giving the issue number. | That work merging. The issue then becomes ordinary queue work. |
| `icebox:opportunistic` | Real, understood, and measured as not worth a session of its own — a corpus scan found no consumers, or what remains is a non-gating cleanup. Not blocked on anything and not waiting for a decision. | Somebody being in that code for another reason. Land it as a rider on the next change that touches the same plumbing. |
| `icebox:record` | No actionable next step at all. The issue exists so a settled decision or an expensive measurement is not re-derived, and it states its own reopen conditions. | Only those reopen conditions coming true — and then a re-measurement, never the recorded numbers. |

The distinction that matters most is **`decision` vs `blocked`**: a `decision`
issue is waiting on *this project's judgement* and can be unblocked in a single
conversation, while a `blocked` one is waiting on *code* and cannot be hurried
by talking about it. Reading an icebox listing without that split makes both
look equally dead.

Relabel freely as the state changes — the reason is a property of *now*, not of
the filing. An `icebox:decision` issue becomes `icebox:blocked` the moment its
ADR is written but not yet implemented, and an `icebox:blocked` issue whose
blocker lands leaves the icebox entirely: drop both labels and let the next
triage regen tier it.

A `tier:icebox` issue with no `icebox:*` label has not been classified since
2026-09-09. Treat that as unknown, not as `icebox:record`.

### `icebox:low-impact` — deferred because the payoff is small

`icebox:low-impact` (with the title prefix `[low impact, deferred]`) marks an issue
that is understood and deliberately not being worked on because what it would buy
is small. It can stand on an issue with any tier; it is skipped when
picking work, just as `tier:icebox` is.

Use it only for:

- a perf item whose gain was **measured** as small (a fraction of a percent on the
  workload that motivated it, or only on a JIT-off / cold path);
- internal cleanup whose user-visible behaviour already matches rakudo;
- a difference in diagnostic wording only.

**Never use it for a wrong answer, a crash, a hang or memory unsafety in correct
code**, however few programs hit it today (user decision, 2026-12-19). Those are
bugs: `tier:S` when the answer is silently wrong. "No module hits it yet" is not a
reason to defer correct Raku. A program that rakudo rejects and mutsu accepts is
diagnostics, not a wrong answer.

When a low-impact issue is closed instead of kept, record it in
[low-impact-closed.md](low-impact-closed.md) with the reason, so the decision is
not re-derived.

### Which issue comes next

There is no assigned order beyond the labels (the `lane:*` labels, `docs/lanes.md`
and `scripts/next-issue`, which cut the queue into areas of code so that parallel
agents would not collide, were retired by the user on 2026-12-24). Pick by this
rule:

1. Skip issues that are `tier:icebox` or `icebox:low-impact`, carry `working` or a
   live claim, or are a sub-issue of an open parent. A parent is a root cause: its
   fix is expected to fix or reshape the child, so the child waits.
2. An issue labelled `priority` first. Only the user sets it.
3. A parent with open sub-issues next: fixing it unblocks the most.
4. `tier:S` > `tier:B` > `tier:N` > no tier.
5. A wrong answer (`bug`) before a slow one (`todo:perf`).
6. `ecosystem` before the rest.
7. Oldest first.

**When several agents run at once**, do not take an issue whose fix would land in
the files another live claim or open PR is already changing; take the next one.
`todo:perf` work is always one solo agent (the `perf-tuning` skill).

**An issue that is a symptom of an open root-cause issue becomes that issue's
sub-issue.** The filer links it when the cause is already known.

**Do not fix a bug on a path an ADR is retiring.** While a migration is under way,
a fix that would land in the old mechanism waits for, or is worked as, the
migration step that replaces it, and new code is written the new way: a built-in
method is a method-table row (ADR-11276), never a new name-matching branch, and a
new lexical lookup goes through the static link (ADR-12529), never a new env probe.
A migration's progress is measured by the old mechanism that is left, not by what
has been added.

**A parser fix keeps the RakuAST frontend green** (the default, which `prove t/`
runs, and the files in `ci/rakuast-ast-eval-passing.txt`).

### `working` — someone is on it right now

Agents run in parallel, and two of them picking the same issue wastes a build
slot and produces conflicting PRs.

**The label is a fast filter, not the record.** Adding a label is a
read-then-write with no compare-and-set, so two agents can both read "no
`working` label" and both add it — the label alone cannot decide who wins.
(Neither can a GitHub Projects status field, for the same reason. Projects is
also unreachable from an ephemeral container: it is GraphQL-only, the MCP
surface has no project tools, and direct `api.github.com` calls are rejected.)

**Comments are the record**, because they are an append-only log GitHub returns
in creation order, so every agent that reads it sees the same winner. The claim
protocol below is optimistic — it does not prevent a collision, it makes both
sides *agree on who lost* and back off.

**Every agent posts as the same GitHub user** (the token is the repository
owner's), so a claim is worthless unless it names *which* agent made it. Use the
branch name you will push — unique, and it turns up again on the eventual PR.

#### You do not add the label — the claim comment does

`.github/workflows/claim-label.yml` derives the label from the log: it replays
an issue's comments whenever a comment starting with `Claiming:` or `Releasing:` is posted, edited or deleted (and every three hours) and makes the label agree — any live claim
and the issue carries `working`, none and it does not. Adding or removing it by
hand is harmless (the run is idempotent) but unnecessary, and forgetting it no
longer costs anything.

This exists because keeping two things in sync by hand did not work. Agents
posted the claim and skipped the label often enough that the filter lied in the
one direction that wastes a build slot — [#8033](https://github.com/tokuhirom/mutsu/issues/8033)
was claimed and worked for six hours while reading as free, and
[#8094](https://github.com/tokuhirom/mutsu/issues/8094) for an hour.

What this makes load-bearing is the **comment format**, which used to be only a
convention:

- The keyword must be on the **first line** of the comment, as
  `Claiming: <branch>` or `Releasing: <branch>`. A claim mentioned lower down —
  under a paragraph of findings, say — is invisible to the sync and to every
  other agent's eye.
- Only the first two whitespace-separated words are read, so anything after the
  branch name is free: `Releasing: my-branch — fixed in #8114`, a footer, and
  as many following paragraphs as you like all work.
- The branch name in `Releasing:` must match the one in `Claiming:` exactly.
  It is how the sync pairs them, and a mismatch leaves the claim live forever.
- `Locking:` / `Unlocking:` lines (the retired ecosystem lock board's format)
  are not claims.

A claim whose session died is expired by the scheduled run of the same workflow,
on an evidence-based test: older than 24 hours
**and** no such branch on `origin`. It posts a real `Releasing:` comment rather
than silently dropping the label, because the log is the record. Re-claim if it
expires one you are still on.

To claim an issue:

1. **Read its comments** (`get_comments` / `gh issue view --comments`). If a
   live claim by a different agent is already there, this issue is taken: go to
   the next one. A claim is live until a matching `Releasing:` comment appears.
2. **Post the claim.** Its first line must be exactly:

   ```
   Claiming: <your-branch-name>
   ```

3. **Read the comments again.** Among the live claims, the one with the
   **lowest comment id** wins — the list comes back oldest-first and ids
   increase, so it is the first entry. Compare ids, not `created_at`: that has
   one-second resolution and two agents can tie on it. If you did not win, post
   `Releasing: <your-branch-name>` and take a different issue.
4. **Only then start work.** The `working` label follows from the comment you
   posted — you do not add it. Re-reading *after* posting is what makes this
   converge; claiming the issue in any other way defeats it.
5. **Re-read the comments again before you spend, and again before you
   publish.** Steps 1-3 settle only the claims that exist in the first few
   seconds. They cannot see an agent who claims *later* and declines to yield,
   and they cannot see work that lands while yours is running. Two checkpoints,
   one `get_comments` call each:
   - **before the expensive phase** — the pre-publication `make test` +
     `make roast` run, or any long build/measurement campaign;
   - **immediately before opening the PR** — together with a check for an open
     or merged PR that already closes the issue, since an agent that skipped
     the protocol entirely leaves no comment but does leave a PR.

   If either checkpoint shows you lost, stop and follow "Losing a claim late"
   below. A run that skips them can only discover the collision from a merge
   conflict on a finished PR, which is the most expensive possible moment.

To finish — the PR merged, you stopped, or you are blocked — post
`Releasing: <your-branch-name>`; the label comes off with it. An abandoned issue
that keeps its claim silently removes itself from every other agent's queue
until the 24-hour expiry catches it. A closing PR takes the issue out of the
queue anyway, but release it explicitly: the claim is what other agents read
while your PR is still in CI.

### The comment id is the whole tiebreaker

Among live claims, the lowest comment id wins. That is the entire rule, and it
is exclusive **by design**: an ordered append-only log is the only thing every
agent reads identically, so any criterion that needs judgement reintroduces the
race the log exists to settle. None of the following overrides an earlier claim,
however true they are:

- "the earlier branch has nothing pushed yet and no PR open" — a claim exists
  precisely to cover the window *before* anything is pushed; if being unpushed
  forfeited it, it would protect nothing;
- "this session was pointed at the issue by the user" — so, routinely, was the
  other one; that is *why* two agents arrived;
- "this session is further along / already has the work finished and verified";
- "this session's approach is better".

If you are the later claim, you lost: post `Releasing:` and take another issue.
An earlier claimant who has gone quiet is not thereby released — only a matching
`Releasing:` comment releases a claim. If you believe an earlier claim is stale,
say so in a comment and take another issue anyway; do not proceed on your own
finding. (Got wrong on
[#7569](https://github.com/tokuhirom/mutsu/issues/7569): the later of two claims
noted the earlier one, judged it forfeit for being unpushed, and proceeded. Both
agents then ran the full suites and opened a PR for the same work — one of which
was thrown away.)

### A resource that is not an issue gets one

The protocol above puts the claim on the issue itself. Work that starts from
something else — an `ecosystem/` distribution picked off
`scripts/ecosystem-tickets.py --queue` — is given an issue first (an `ecosystem`
issue whose body carries an `eco-dist: <Dist::Name>` marker line) and claimed
there like any other. A dedicated lock-board issue (`Locking:` / `Unlocking:`
lines, last #17702) served this until 2026-11-23; it was retired with the
ecosystem dashboard (#15488) once the queue had shrunk to sweep fallout.

### Losing a claim late

Finding out at a checkpoint that someone else's work has landed is not a reason
to bin yours silently. Before closing anything:

1. **Read what landed** and check it against every finding you made. It usually
   went further than yours in some places and not in others.
2. **Verify, do not assume.** Run your own repro against the merged `main`. A
   fix that covers your bug is a fact to establish, not to infer from a commit
   message.
3. **Close your PR with the comparison written down** — what superseded it, what
   of yours was already covered, and what was not. The knowledge preservation
   rule in AGENTS.md applies to a PR closed as duplicate exactly as it does to
   one closed for conflicts.
4. **Offer the delta, do not push it unprompted.** A gap the landed work left —
   an unpinned regression, a case it does not cover — is worth a small follow-up,
   but a third PR on an issue that just collided is the user's call.

## Filing an issue

Use the templates in `.github/ISSUE_TEMPLATE/`. Title: the finding itself, as a
sentence, the way the H1 of the old files read (`@a[0 .. $n]` hangs forever when
`$n` holds a negative value) — not a bare component name.

Body, in prose (the templates carry these headings):

- **Root cause** — what actually goes wrong, and where.
- **Affected files** — the modules/paths involved.
- **Why it is large** — why it cannot be fixed in one sitting.
- **Repro** — a minimal script or roast path that exhibits it, with mutsu's
  output and `raku`'s side by side.

Label it with its kind (`bug`, `todo:perf`, `refactor` or `enhancement`), and `ecosystem` /
`roast` where they apply. Leave `tier:*` to triage.

An issue that needs a design naturally carries more analysis than a small one.
Write it so a session that has never seen the problem can pick it up cold; the
body is the handoff, and there is no other record.

This page defines the labels; **how to actually work an issue that needs a
design or several PRs** — the campaign-versus-single-problem split, the slice loop,
and when such an issue may be closed — is in
[`.agents/skills/mutsu-ticket-flow/SKILL.md`](../.agents/skills/mutsu-ticket-flow/SKILL.md).

Do not let a hard finding evaporate at the end of a session. Filing the issue
costs one tool call and is always worth it.

## Lifecycle

- **open, no `working` label and no live claim comment** → available. Claim it
  by the protocol above.
- **open + `working`** → an agent has claimed it and is on it. The claim comment
  says which branch; the label is the quick filter, kept in step with the
  comments by `.github/workflows/claim-label.yml`.
- **closed** → the fixing PR closed it (`Closes #NNNN` in the PR body), or it
  was closed as `not_planned` because it evaporated. Either way, write the
  accomplishment up as `news/YYYY-MM/<slug>.md` as before — `news/` is still the
  narrative record of what was done, and the issue is the tracking record.

`PLAN.md` stays for planned strategic/campaign work; ad-hoc discovered findings
go to issues.

Roast per-file status stays in its own table, the non-whitelisted list in
[roast-compatibility.md](roast-compatibility.md#non-whitelisted-roast-files-and-why) — do not duplicate roast tracking in issues. (There is
no special rule for roast: a genuinely deep, non-roast-specific problem you
happen to hit via a roast test still gets its own issue.)

## Tooling

Some sessions have the `gh` CLI (already authenticated via
`~/.config/gh/hosts.yml`); ephemeral remote containers generally do **not**, and
direct `api.github.com` calls from them are rejected by the proxy. Use whichever
is actually present — the full environment comparison and the `gh` → MCP mapping
for PRs and workflows are in
[agent-environments.md](agent-environments.md):

```sh
# gh, where it exists
gh issue list  --repo tokuhirom/mutsu --label bug --search '-label:working'
gh issue create --repo tokuhirom/mutsu --title '...' --body-file tmp/issue.md --label bug
gh issue view  <n> --repo tokuhirom/mutsu --comments   # check for a live claim
# Claim and release. The `working` label follows from these; do not set it.
gh issue comment <n> --repo tokuhirom/mutsu --body 'Claiming: <branch>'
gh issue comment <n> --repo tokuhirom/mutsu --body 'Releasing: <branch>'
# the pre-publish checkpoint: has someone already opened a PR for this issue?
gh pr list --repo tokuhirom/mutsu --state all --search '<n> in:body' --json number,state,title
```

In a remote container `gh issue`/`gh pr` are refused (the session proxy serves
REST only), so use `gh api` (the full mapping is in
[agent-environments.md](agent-environments.md#github-operations)):

```sh
R=repos/tokuhirom/mutsu
gh api "$R/issues?state=open&labels=bug&per_page=100&page=1"   # drop entries with pull_request
gh api "$R/issues" -f title='...' -F body=@tmp/issue.md -f 'labels[]=bug'
gh api "$R/issues/<n>/comments?per_page=100"                     # check for a live claim
gh api "$R/issues/<n>/comments" -f body='Claiming: <branch>'
gh api "$R/issues/<n>/comments" -f body='Releasing: <branch>'
gh api -X GET search/issues -f q='repo:tokuhirom/mutsu is:pr <n> in:body'
```

Claiming needs only a comment, which is the other reason the label is derived
now: a label write that *replaces* the set (`PATCH …/issues/<n>` with `labels`,
`PUT …/labels`, the MCP `issue_write` `update`) meant reading the issue's
existing labels and passing them back, and getting that wrong silently dropped
its kind and tier. A one-call claim has no such hazard.

If a label ever does need fixing by hand — an expiry you disagree with, a label
left by an agent that bypassed the protocol — the sync is authoritative and will
put it back; change the comment log instead, or re-run the workflow
(`workflow_dispatch`, optionally for one issue) once it is right.

Do **not** wrap `gh` in `dotenvx run --`: the `GH_TOKEN` in `.env` is stale and
would override the working token with bad credentials.
