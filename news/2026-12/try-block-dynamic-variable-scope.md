# A dynamic variable declared in a `try` block ends with the block

`try { my $*FOO = 3 }; say $*FOO // "none"` printed `3`. The declaration now
ends with the block, as in a plain `{ ... }`. With `$*OUT` the old behaviour was
worst: after `try { my $*OUT = $capture; ... }` everything the program printed
went into `$capture`. The same holds for a `react` and a `once` block, and for the
arrays and hashes of a list declaration (`my ($*x, @*y) = ...`) in any block.
(#24124)
