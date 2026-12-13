# A take in a while nested in a for resumes inside the while

A lazily pulled `gather` that suspended at a `take` inside a `while` or
`loop` nested in a `for` body lost its place on resume: the `for` advanced
to its next element and skipped the rest of the inner loop, so
`lazy gather for ^2 -> $o { my $i = 0; while $i < 2 { take "$o$i"; $i++ } }`
gave `00 10` where Rakudo gives `00 01 10 11` (#21698).

The inner loop's resume marker records the loop op it re-enters, but the
enclosing `for` only chained markers that carry a positional loop's own ip,
so it never saw the `while`'s. It now chains any nested loop marker whose op
lies in its body and re-enters its current iteration at that op.
Math::Sequences' A246655 (prime powers) is right again.
