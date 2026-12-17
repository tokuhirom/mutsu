# Allowed `Interpreter` fields by subsystem

`make check-interp-fields` (ADR-10779 D4) allows a direct field of
`struct Interpreter` only if it is named in a `*.txt` file here.

Each file's stem is a `SUBSYSTEMS` key in `scripts/interp-field-matrix.py`.
Every subsystem except `frame` is one holder field (ADR-10779 D1); `frame`
is the execution core and keeps its fields direct. When a field is removed,
names of removed fields may stay for a while so parallel PRs do not need to
edit the same line, but a stale name re-allows that field: delete it in a
later cleanup. Lines starting with `#` are comments.
