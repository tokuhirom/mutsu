# The release cycle, from 24 hours before to the next cycle

What happens around a release, in order. The decision behind this flow is the user's (2026-12-24,
during v2.0). Three neighbours hold the rest, and this file does not repeat them:

- [PLAN.md](../PLAN.md) "Release cadence and gate": when a release may go out.
- The [`cut-release`](../.agents/skills/cut-release/SKILL.md) skill: the commands for the version
  bump, the tag and the checks after it.
- [`docs/releases/`](releases/): one record per release of what happened, starting with
  [v2.0](releases/v2.0.md).

| When | What | Where the work goes |
| --- | --- | --- |
| T-24h | [Start](#1-t-24h-start-the-release): freeze `main`, open the post branch, rehearse, sweep, review the README | `main`: release work only |
| until the tag | [Hold the gate](#2-until-the-tag-hold-the-gate); everything else goes on | everything else: `post-vX.Y` |
| T | [Bump, tag, approve, verify](#3-the-release) | `main` |
| after | [Merge the post branch back](#4-after-the-release-merge-the-post-branch-back) | `post-vX.Y` into `main` |
| after | [Survey rakudo, Raku++ and roast](#5-survey-upstream-for-the-next-release) | issues for the next cycle |

A bug that cannot wait for the next release gets a [hotfix release](#6-a-hotfix-release).

## 1. T-24h: start the release

1. **Stop starting regression-prone fixes for `main`.** Fixes already in progress are finished and
   merged; nothing new is claimed for `main`.
2. **Create the post branch** from `main`, named `post-vX.Y` after the release being cut, and tell
   every running session to use it as the base of its pull requests.
   - The `main` ruleset covers `refs/heads/post-*`, so the branch has the same required checks and
     auto-merge works there.
   - `ci.yml` runs only for pull requests into the branches it lists. Its first pull request adds
     the new branch to `on.pull_request.branches` (and drops the previous one). Until that
     merges, no check runs there and nothing can merge normally.
3. **Rehearse the release without publishing** (user decision, 2026-12-24: see how the release will
   go before doing it). Read `release.yml` and the skill through as if the tag were being pushed now,
   and ask of each job what it needs and what happens if another one fails. Then run what can be run:
   - Run `release.yml` by hand on `main` (`workflow_dispatch`): it runs the full CI, the bundled
     libraries' test suites and all four platform builds. The npm, crates.io and GitHub Release
     jobs run only for a tag.
   - Do **not** run `docker.yml` by hand for this: it pushes an image.
   - Make the version bump of the skill's step 2 in a scratch worktree, up to and including
     `cargo update`, and run `scripts/publish-crates.sh --dry-run` there. This is what finds a
     broken pin before release day.

   In v2.0 the dry run found that the bump could not resolve (#23447), and the read-through that npm
   and crates.io could be approved before every platform had built (#23471).
4. **When the last claimed fix is on `main`, run both full sweeps on that commit**: the zef sweep
   (`ecosystem-sweep.yml`, `scope=all`, `history=true`) and the REA-only sweep
   (`rea-ecosystem-sweep.yml`). Each takes 2 to 2.5 hours.
5. **Review the README from top to bottom** (user decision, 2026-12-24), and the site manual with
   it. Nothing updates most of it automatically: before v2.0 its figures were a month old and it
   still described the source tree from before the crate split (#23609). Check:
   - the roast figures: `scripts/roast-history.sh` re-measures the subtests, and
     `scripts/roast-compat.py readme` writes the paragraph;
   - the ecosystem figures, against the latest zef and REA summaries;
   - the known limitations and the manual's claims, by running the case;
   - the install commands, the crates and paths named, and the license table against `modules/`.

   These are documentation changes, so they do not invalidate a sweep.

## 2. Until the tag: hold the gate

- **Only a fix for an ecosystem regression lands on `main`**, plus documentation the user asked
  for. A release never goes out with the ecosystem regressed. Every other fix goes to the post
  branch, even a small and safe one.
- **After a regression fix**, re-measure the distributions it was for, then run both full sweeps
  again. The sweep that counts is the one on the commit that will be released, apart from later
  changes that cannot affect it, such as documentation.
- **Merge `main` into the post branch soon after each fix lands on `main`.** Conflicts grow by the
  hour.
- **Run the full CI on the final commit** by hand (`ci.yml`, `workflow_dispatch`).

### Working on the post branch

- **`Closes #N` does nothing** in a pull request into a branch other than the default one. Close
  the issue by hand once the fix is on `main`.
- **Two pull requests that pass on their own can fail together** when a check compares one shared
  number. Keep such limits per file, as `scripts/panic-surface-baseline.txt` does, and merge the branch in again when a check that your change
  did not touch goes red.

## 3. The release

Follow the [`cut-release`](../.agents/skills/cut-release/SKILL.md) skill. Who does what:

1. **The user** says when to release. Without that, nothing is bumped or tagged, however green the
   gate is.
2. **The session** opens the version-bump pull request, sees it merged, and tells the user the
   merge commit. The bump also moves the version in the install examples: `README.md`,
   `site/content/manual.en.js`, `site/content/manual.ja.js`, `site/content/install.js`,
   `site/embed-demo.html` and `docs/browser-embedding.md`.
3. **The user** pushes the `vX.Y.Z` tag on that commit from their own machine.
4. **The user** approves the `release` environment about an hour later, once every build has
   passed. The Docker image does not wait for this approval; it is published from the tag directly.
5. **The session** [checks what was published](#check-what-was-published), tells the user the result
   for each place, and completes the record under `docs/releases/`.
6. **The user** edits the release notes when they need it, for a known issue for example: a session is
   not permitted to edit a GitHub Release, so it hands over the text. The generated notes stop at
   125,000 characters, so a cycle with many pull requests loses the end of the list.

### Check what was published

(user decision, 2026-12-25)

A green `release.yml` is not the end: look at each place a user installs from, and report each one by
name. All of them must serve the new version.

```bash
V=2.0.0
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

## 4. After the release: merge the post branch back

Merge it back right after the release, **without waiting for the sweeps** (user decision, 2026-12-25).
Between releases the ecosystem numbers are expected to be below 100%; the gate applies to a release,
not to `main`.

1. Merge `main` (with the version bump) into the post branch.
2. Open one pull request from the head of the post branch into `main`. It needs the usual CI and
   nothing more. The post branch keeps moving, so take a fixed commit.
3. As soon as that pull request is open, tell every running session to open its pull requests against
   `main` again and to change the base of the open ones, so that nothing more lands on the post branch.
4. **Check that nothing is left only on the post branch** (user decision, 2026-12-25). A pull request
   with auto-merge can still land there after step 2. Both of these must print nothing:

   ```bash
   git fetch origin main post-vX.Y
   git log --oneline origin/main..origin/post-vX.Y
   gh api 'repos/tokuhirom/mutsu/pulls?state=open&base=post-vX.Y' --jq '.[].number'
   ```

   Bring over what is left with another pull request, and check again. Then drop the branch from
   `ci.yml`.
5. Close the issues whose fixes went into the post branch: `Closes` did not close them.
6. Run both full ecosystem sweeps and [RakuLaws](rakulaws.md), and file or hand out what regressed.
   This finds a lot after a busy cycle (36 distributions and 3 laws in v2.0), so do it early rather
   than in the last days before the next release.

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
4. **Test the head of the branch**, by running the workflows by hand on it: `ci.yml` (a pull request
   into the branch starts no CI), `ecosystem-sweep.yml` (`scope=all`, `publish=branch`) and
   `rea-ecosystem-sweep.yml`. No distribution may be worse than in the previous release.
   To rehearse `release.yml`, run it on a second branch at the same commit whose name has no `/`: the
   packaging step puts the branch name into a file name.
5. **Merge the branch into `main` with a merge commit, before the tag.** `release.yml` refuses a tag
   on a commit that `main` does not contain. In a conflict keep the code of `main`; only the version
   and the install examples change there.
6. **The user pushes the tag on the head of the release branch**, not on the merge commit, which has
   everything else of `main` in it.
7. Approve and check as for [an ordinary release](#3-the-release).
