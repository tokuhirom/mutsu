# A kept lexical class re-enters with less work

A `my class` inside a routine is kept across entries of the routine, but its
methods close over each entry's frame again. That re-capture built a whole
compiler per method on every entry, only to scan signature defaults and
`where` constraints that most methods do not have. It now builds one only for
a signature that has such expressions. A per-entry run of the class body also
stops snapshotting the name of every routine in the program, which only a
full registration reads.

On #17639's repro (`sub f($x) { my class C { my $y = 1; method m { $x + $y } }; C.m }`,
2,000 calls) this takes 295.8M instructions down to 282.7M (-4.4%, callgrind,
release). That is a bounded slice: the bulk of the cost is that every entry
drops the program's method caches, which #17639 tracks.
