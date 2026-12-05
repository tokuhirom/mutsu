# An inner sub autothreads a Junction under the static-outer latch

A `sub` declared inside a block is called through its activation's code
object when the program may read another frame's lexical chain (ADR-12529
amendment A1 (b)). A `CALLER::OUTER::` read anywhere in the program sets that
latch, and so does loading a module that uses `Test`. On that route a
Junction argument skipped autothreading, so
`{ sub f($a) { $a }; my $x = f(1|2) }` died with "expected Any but got
Junction" (#20303).

That call path now leaves a Junction argument to the ordinary dispatch, which
autothreads it, as every other fast call path does. This bug was blocking
roast's `Test::Util` from loading at parse time (#20166).
