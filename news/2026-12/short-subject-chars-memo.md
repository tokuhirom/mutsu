# A short subject matched again reuses its characters

Each `~~` builds a `MatchTarget`, and part of that is collecting the subject string into an
`Arc<[char]>` that every recorded span indexes into. The subject cache (#8247) shares that
vector between matches on the same `Str`. It only keeps subjects of 256 bytes and more,
because probing it and holding a `Weak` costs more than copying a short string once. So a
short line matched against several patterns in a row (`$l ~~ /a/; $l ~~ /b/`), or one
constant matched in a loop, collected its characters again on every match. That was about
400 instructions per `~~`, close to what the char copy costs on these subjects.

There is now a one-entry thread-local memo for short subjects. It holds the last payload's
`Weak` and the characters built from it. A hit is a pointer comparison. That comparison is
exact: while the `Weak` lives, the payload's allocation cannot be freed and reused, and a
`Str` payload is never mutated in place behind a `Weak`, because `Arc::get_mut` refuses. Only
the characters are shared. Each match still gets its own run state.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-match` −3.06%, `bench-regex-assertion`
−1.93%, `bench-string` −1.24%, `bench-regex-long-subject` −0.73%. No row grew by more than
0.21%. The `match_targets` counter for 403 matches of short subjects went from 403 to 103
(`tests/regex_subject_materialized_once.rs`).
