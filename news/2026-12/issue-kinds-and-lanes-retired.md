# Issue labels say what kind of work it is, and the lanes are gone

The `todo:ticket` / `todo:deep` labels split the backlog by size: a small slice, or work that
needs a design. That split stopped telling anyone anything once hardly any open issue was an
unimplemented feature. On 2026-12-24 none of the 21 open `todo:deep` issues was a hard bug (they
were performance work, crate splits and deferred cleanups), and new bug issues were being filed
with neither label. An issue now carries one kind: `bug` (differs from Rakudo, or missing),
`todo:perf` (correct but slow, with a measured goal), `refactor` (no observable change) or
`enhancement` (something else new, or upkeep). Waiting on a design decision was already
`icebox:decision`.

The issue lanes went with them: the `lane:*` labels, `docs/lanes.md`, `scripts/next-issue` with
its `make check-next-issue` guard, and the `lane-session-fanout` skill. They cut the queue by the
code an issue touches, so that parallel agents would not land conflicting PRs, at a time when
nothing else coordinated those agents. The rules worth keeping moved to "Which issue comes next"
in `docs/issue-workflow.md`: the picking order, fixing a root cause before its symptoms, not
patching a mechanism an ADR is retiring, and one solo agent for performance work. The `Claiming:`
comments and the `working` label are unchanged.
