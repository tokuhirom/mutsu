# The release cycle, from the cut to the next cycle

What happens around a release, in order: a release branch is cut from `main` on a chosen day, `main`
stays open, and the tag goes on the head of the branch. v2.1.0 was the first release done this way,
and the commands here are the ones it used. Three neighbours hold the rest, and this file does not
repeat them:

- [PLAN.md](../PLAN.md) "Release cadence and gate": when a release may go out.
- The [`cut-release`](../.agents/skills/cut-release/SKILL.md) skill: the commands for the version
  bump and the tag, and what each job of `release.yml` does.
- [`docs/releases/`](releases/): one record per release of what happened: [v2.0](releases/v2.0.md),
  [v2.1](releases/v2.1.md).

| Step | Who | Where |
| --- | --- | --- |
| [Before the cut](#1-before-the-cut): pick the day, rehearse, compare RakuLaws | user picks the day, session does the rest | `main` |
| [Cut the branch and get it ready](#2-the-release-branch): bump, pick fixes, stop picking, CI and sweeps | session | `release/vX.Y.0` |
| [Release](#3-the-release): README, merge into `main`, tag, approve, check | user tags and approves | `release/vX.Y.0`, then `main` |
| [Afterwards](#4-after-the-release): complete the record | session | `main` |
| [Survey rakudo, Raku++ and roast](#5-survey-upstream-for-the-next-release) | session | issues for the next cycle |

A bug that cannot wait for the next release gets a [hotfix release](#6-a-hotfix-release).

The commands below use these two, and work on the local box and in a remote container:

```bash
V=2.2.0                          # no `v` prefix
R=repos/tokuhirom/mutsu
```

v2.0 did it the other way round: `main` was frozen for a day and development went on in a
`post-v2.0` branch. Open pull requests had to change their base, and the branch had to be brought back
afterwards ([record](releases/v2.0.md)).

## 1. Before the cut

1. **The user picks the day of the cut.** It does not wait for the last regression to be fixed (user
   decision, 2026-12-27): with many threads at work there is always another one. `main` is not frozen,
   and nobody changes the base of a pull request.
2. **Check that `main` builds and that its last hourly CI is green.**
3. **Rehearse the release without publishing** (user decision, 2026-12-24: see how the release will
   go before doing it). Read `release.yml` and the skill through as if the tag were being pushed now,
   and ask of each job what it needs and what happens if another one fails. Then run what can be run:
   - `release.yml` by hand on `main`: the full CI, the bundled libraries' test suites and all four
     platform builds. The npm, crates.io and GitHub Release jobs run only for a tag.

     ```bash
     gh api -X POST $R/actions/workflows/release.yml/dispatches -f ref=main
     ```

   - Do **not** run `docker.yml` by hand for this: it pushes an image.
   - The version bump of the skill's step 2 in a scratch worktree, up to and including
     `cargo update`, and `scripts/publish-crates.sh --dry-run` there. This is what finds a broken pin
     before release day.

   In v2.0 the dry run found that the bump could not resolve (#23447), and the read-through that npm
   and crates.io could be approved before every platform had built (#23471).
4. **Compare RakuLaws with the last release, before any sweep.** It takes about ten minutes per run
   and lists every law that only the new code breaks. In v2.1 it came after the sweeps, and what it
   found made them start again.

   ```bash
   # the tarball of the last release, unpacked in /tmp/rel-old, and a release build of the new code
   scripts/rakulaws.py run --engine /tmp/rel-old/bin/mutsu --out tmp/rakulaws/old
   scripts/rakulaws.py run --engine target/release/mutsu --out tmp/rakulaws/new
   scripts/rakulaws.py report --ours tmp/rakulaws/new --reference tmp/rakulaws/old
   ```

   `broken:` means that only the new code breaks the law. It is no regression when
   `ci/rakulaws-known-failures.txt` lists it as `both` (Rakudo breaks it too) or as intended.

## 2. The release branch

### Cut

Branch from the head of `main` and bump the version as the first commit, with step 2 of the
[`cut-release`](../.agents/skills/cut-release/SKILL.md) skill. The bump also moves the version in the
install examples: `README.md`, `site/content/manual.en.js`, `site/content/manual.ja.js`,
`site/content/install.js`, `site/embed-demo.html` and `docs/browser-embedding.md`.

```bash
git fetch origin main
git checkout -b "release/v$V" origin/main
# ... the bump of the skill's step 2 ...
git push -u origin "release/v$V"
gh api -X POST $R/actions/workflows/ci.yml/dispatches -f ref="release/v$V"
```

No ruleset covers `release/*`, and a pull request into the branch starts no CI. So the session that
runs the release pushes to it directly, nobody else does, and every CI run on it is started by hand.

### Bring fixes over

Every fix goes to `main` first, by an ordinary pull request. Then pick it:

```bash
git cherry-pick -x -m 1 <merge commit>     # or -x <commits> when the pull request has other changes
cargo build && scripts/run-t-test.sh <the tests of the fix>
git push origin "release/v$V"
```

When a fix does not apply because it builds on something the branch does not have, take only the part
that matters, as v2.1 did for #24525, and say so in the commit message.

**Agree with the user when the picking ends, before it starts.** Each picked change to the code
restarts sweeps of two to three hours. In v2.1.0 the user ended it on the evening before the release:
from then on no bug was picked, whatever was found, except a regression that the zef or REA sweep
found; something critical would have become a 2.2.0. What is found after the end is fixed on `main`
and listed under "Known issues" in the record.

### Test the branch

When the fixes are in, run the full CI and both full sweeps on the head of the branch:

```bash
gh api -X POST $R/actions/workflows/ci.yml/dispatches -f ref="release/v$V"
gh api -X POST $R/actions/workflows/ecosystem-sweep.yml/dispatches -f ref="release/v$V" \
  -f 'inputs[scope]=all' -f 'inputs[publish]=branch'
gh api -X POST $R/actions/workflows/rea-ecosystem-sweep.yml/dispatches -f ref="release/v$V"
gh api "$R/actions/runs?branch=release/v$V&per_page=10" \
  --jq '.workflow_runs[]|[.id,.name,.status,.conclusion,.head_sha[:10]]|@tsv'
```

A sweep measures the commit it started on. The one that counts is on the commit that will be
released, apart from later changes that cannot affect it, such as documentation. Only one run of each
sweep goes at a time and only one more can wait, so a scheduled run can hold yours up or push it out
of the queue.

Read the results:

```bash
# zef: the run leaves its ledger on a branch ecosystem/hold-<date>-<run id>
git ls-remote origin "refs/heads/ecosystem/hold-*-$ZEF_RUN"
git fetch origin "ecosystem/hold-$DATE-$ZEF_RUN"
git show FETCH_HEAD:ecosystem/summary.md | sed -n 1,45p
# REA: roll the run's records up against the published ledger (this changes only the worktree)
gh run download "$REA_RUN" -R tokuhirom/mutsu -n "rea-only-ecosystem-results-$REA_RUN" -D /tmp/rea
git fetch origin rea-data && git worktree add --detach /tmp/rea-ledger FETCH_HEAD
python3 scripts/rea-rollup.py --records /tmp/rea --ledger /tmp/rea-ledger
```

- **The "Regressed" section compares with the previous ledger, which is `main`'s**, not with the last
  release. Before calling a failure a regression, run it with the tarball of the last release and with
  rakudo, and repeat it: some tests fail at random in all three (`t/31-min` of ParaSeq).
- **A distribution that could not be downloaded** (HTTP 503) was not measured. Measure it by hand:

  ```bash
  scripts/ecosystem-ledger.sh pull
  scripts/ecosystem-sweep.py --only Some::Dist --sandbox none     # uses target/release/mutsu
  ```

- **What v2.1.0 did with regressions:** it fixed all seven of the first sweep on `main`, picked them
  and swept again. It went out at 570/570 for REA and 1364/1365 for zef, the one failure being a test
  that hangs at random with 2.0.0 and rakudo too.

## 3. The release

Who does what:

1. **The user** says when to release. Without that, nothing is tagged, however green the branch is.
2. **The session reviews the README from top to bottom** (user decision, 2026-12-24), and the site
   manual with it, on the release branch. Nothing updates most of it automatically: before v2.0 its
   figures were a month old and it still described the source tree from before the crate split
   (#23609). These are documentation changes, so they do not invalidate a sweep. Check:
   - the roast figures: `scripts/roast-history.sh` re-measures the subtests, and
     `scripts/roast-compat.py readme` writes the paragraph;
   - the ecosystem figures, against the sweeps of the branch;
   - the known limitations and the manual's claims, by running the case;
   - the install commands, the crates and paths named, and the license table against `modules/`.
3. **The session runs the full CI once more** on the final head of the branch.
4. **The session merges the branch into `main` with a merge commit, before the tag.** `release.yml`
   refuses a tag on a commit that `main` does not contain.

   ```bash
   git fetch origin main "release/v$V"
   git checkout -b "merge-release-v$V" origin/main     # not the release branch itself
   git merge --no-ff "origin/release/v$V"
   git diff --stat origin/main                         # after resolving: version and documents only
   ```

   `main` already has every fix, often in a later form, so in a conflict keep the code of `main` and
   take only the version, the install examples and the figures from the branch. Look at the `git diff`
   also when nothing conflicted: a picked fix can be merged in twice. Then build, open the pull
   request, and let it merge after CI. Do not squash or rebase it, or the tagged commit is not on
   `main`.
5. **The session writes the record**, `docs/releases/vX.Y.md`: what changed for users, the known
   issues, the timeline. The GitHub Release keeps its generated notes (user decision, 2026-12-26), so
   the known issues are only here.
6. **The user pushes the tag** from their own machine, on **the head of the release branch**. The
   merge commit has everything else of `main` in it, which nobody swept. The session gives them the
   commands with the commit filled in:

   ```bash
   git fetch origin
   git tag -a vX.Y.Z <head of release/vX.Y.Z> -m "Release vX.Y.Z"
   git push origin vX.Y.Z
   ```

7. **The user approves the `release` environment** once every build has passed; the session tells them
   when it waits. That took one hour in v2.0 and 80 minutes in v2.1, when the bug threads kept the
   runners busy, so keep them free on release day. The Docker image does not wait for this approval;
   it is published from the tag directly.
8. **The session** [checks what was published](#check-what-was-published) and tells the user the
   result for each place.

### Check what was published

(user decision, 2026-12-25)

A green `release.yml` is not the end: look at each place a user installs from, and report each one by
name. All of them must serve the new version.

```bash
# GitHub Release: published, the latest, four tarballs and the checksums
gh api "repos/tokuhirom/mutsu/releases/tags/v$V" --jq '.draft, .published_at, .assets[].name'
gh api repos/tokuhirom/mutsu/releases/latest --jq .tag_name
# npm
curl -s https://registry.npmjs.org/@tokuhirom/mutsu | jq '."dist-tags".latest'
# crates.io: all four crates
for c in mutsu-syntax mutsu-core mutsu-compiler mutsu; do
  echo "$c $(curl -s -A release-check "https://crates.io/api/v1/crates/$c" | jq -r .crate.max_version)"
done
# Docker: X.Y.Z and latest are the same image, for amd64 and arm64
T=$(curl -s 'https://ghcr.io/token?scope=repository:tokuhirom/mutsu:pull' | jq -r .token)
for t in "$V" latest; do
  curl -s -H "Authorization: Bearer $T" -H 'Accept: application/vnd.oci.image.index.v1+json' \
    "https://ghcr.io/v2/tokuhirom/mutsu/manifests/$t" | tee >(sha256sum >&2) | jq -c '[.manifests[].platform.architecture]'
done
```

Then download one tarball, compare it with `mutsu-vX.Y.Z-SHA256SUMS.txt`, and run its `mutsu --version`,
a script that uses a bundled library, and `mzef --version`.

npm can answer with the old version for a few minutes after the job ends. Ask again before calling it
a failure.

## 4. After the release

1. Complete the record in `docs/releases/`: the times, what was checked, what was learned.
2. Correct this file where the release went differently.
3. Tell the user which branches can go: a session is not permitted to delete a remote branch.

There is no branch to bring back: step 4 of the release did it. `main` goes on being swept on its
schedule, and what regresses there is ordinary `bug` work.

## 5. Survey upstream for the next release

Each cycle looks once at what changed in the three projects mutsu measures itself against, and turns
it into work:

1. **Find where the last survey stopped**: the newest row of [the list below](#surveys-so-far). Start
   there, so that no commit is skipped or read twice.
2. **Read what changed since then** in [rakudo](https://github.com/rakudo/rakudo) (with NQP and
   MoarVM), [Raku++](https://github.com/ash/rakupp) (`rakupp`) and
   [roast](https://github.com/Raku/roast): commits on the default branch, releases, and the open
   pull requests that would change behaviour. Look for:
   - rakudo: a behaviour or a name that mutsu copies, and the next release date.
   - Raku++: what it made faster and how, and new test material.
   - roast: tests added, changed or dropped. `scripts/update-vendor.sh --check` tells how far the
     vendored copy is behind.
3. **Write it up as an artifact**: what direction each project is going, what mutsu should do about
   it in order of priority, what it can ignore, and what was not verified. Say which mutsu commit it
   was compared with.
4. **File an issue for each thing mutsu should do**, following
   [issue-workflow.md](issue-workflow.md). Run the case on mutsu first where possible. A change
   upstream has not merged yet gets `tier:icebox` and `icebox:blocked`. Never open an issue or pull
   request in an upstream repository.
5. **Add a row to the list below.**

### Surveys so far

| Covers (JST) | Done | rakudo | Raku++ | roast | Write-up | Issues |
| --- | --- | --- | --- | --- | --- | --- |
| 2026-11-24 to 2026-12-24 noon | 2026-12-24 | after 2026.11, before 2026.12 | v5.12.0 and later `main` | up to `9d4a9873` | [Raku 処理系の動向 2026年12月](https://claude.ai/artifact/YKs1SA8Lt6xGca1jvpJTdy) (private to the maintainer) | #23477 to #23487 |

## 6. A hotfix release

A hotfix (`vX.Y.Z` with a new `Z`) goes out between two ordinary releases, and only for what cannot
wait for the next one.

### What gets a hotfix

(user decision, 2026-12-25)

The bug must reproduce with the **published binary** of the current release, and be one of these:

1. **A regression:** the release before it was right, and now the result is silently wrong or the
   program crashes.
2. **Corrupted data, memory corruption, or a security problem.**
3. **mutsu cannot be installed or started.**

Everything else waits for the next ordinary release: a bug that the release before already had (even
when its result is wrong), a small difference from rakudo, slowness.

- **To tell a regression from an old bug**, run the case with the tarballs of both releases and with
  rakudo. "It was introduced recently" is a guess until the older binary gives the right answer.
- **The hotfix carries the fixes that qualify and nothing else.**
- **A bug found after the preparation started** is added only when it meets 1 to 3.

### How to cut one

`main` goes on as usual; the base of open pull requests does not change.

1. **Settle the contents first.** Any code change means running both full sweeps again.
2. **Branch `release/vX.Y.Z` from the previous tag**, not from `main`. Fix each bug on `main` first
   and bring the fix over with `git cherry-pick -x`.
3. **Bump the version on that branch**, as in step 2 of the
   [`cut-release`](../.agents/skills/cut-release/SKILL.md) skill, including the install examples.
4. **Test the head of the branch** as in [Test the branch](#test-the-branch). No distribution may be
   worse than in the previous release. To rehearse `release.yml`, run it on a second branch at the
   same commit whose name has no `/`: the packaging step puts the branch name into a file name.
5. **Merge, tag, approve and check** as for [an ordinary release](#3-the-release), from step 3 on.
   The tag goes on the head of the release branch here too.
