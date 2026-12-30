# Stores through statements and rebound names in closures

- `($r if 1).push($_)`, `(do $r)<a> = 1` and `my $q := do { $r }` in the body of a `.map`, `.grep` or `.first` block write to `$r`; they died or wrote nothing.
- A closure that replaces a captured Array, Hash or List through another name (`my $w := $z; $w = 7`) reads the new value from the first call on.
- A store into an element of a routine's read-only answer (`(do { f($r) })<a> = 2`), or into keys of an object without subscripts (`$r<a><b> = 2`), dies as in Rakudo instead of being lost.
