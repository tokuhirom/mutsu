# A regex engine entry no longer resets clean state or copies the captures it hands out

The compiled regex engine is entered once per admitted start position of an
unanchored scan. Each entry reset its capture levels, choice stack and the root
capture store field by field, even when the previous run had opened no level,
pushed no choice point and captured nothing; and a match that ended the run
cloned the root level's captures, only for the next entry's reset to drop the
original. Each clear is now guarded on its state being non-empty, and a
run-ending match (`Goal::First`, `Goal::End`) moves the captures out of the
level instead of copying them.

Callgrind, `BENCH_DET=1`, warm, against `main` at fd3136b8:
`bench-regex-split-subst` −3.4%, `bench-regex-global` −2.2%,
`bench-regex-scan-walk` −2.1%, `bench-regex-assertion` −2.0%,
`bench-regex-long-subject` −1.8%, `bench-regex-match` −1.5%,
`bench-regex-capture` −0.8% instructions (#19752).
