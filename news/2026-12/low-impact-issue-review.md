# The low-impact issues were reviewed, and the label now has a definition

All 40 open issues labelled `icebox:low-impact` were re-read on 2026-12-22. Five of them were
bugs in correct Raku code (a `for @a` loop that sees a reassigned `@a`, block-scoped routines
and types leaking to outer routines, a run-time `.wrap` leaking to other clones, `.VAR does R`
not seen through an alias, and a private attribute of an `is rw` class reporting `.rw` False),
so they lost the label and went back to the bug queue, three of them as `tier:S`.

The closed ones are listed with their reasons in `docs/low-impact-closed.md`, and
`docs/issue-workflow.md` now defines the label: it is for measured small perf gains, internal
cleanup whose behaviour already matches rakudo, and wording-only diagnostics, and never for a
wrong answer, crash, hang or memory unsafety in correct code. `scripts/next-issue` skips a
low-impact issue the same way it skips `tier:icebox`, so a deferred issue no longer comes up as
a lane's next item. `lane:env` became a queue lane, as its campaign carrier #12529 closed with
its goals met; ADR-12529 phase 4 continues as #22982.
