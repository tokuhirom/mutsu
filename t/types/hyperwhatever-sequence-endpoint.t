use Test;

plan 7;

# Gauge (ecosystem) t/02-basic: `(**...**)` has HyperWhatever endpoints on the
# sequence operator; `**...` was read as a power operator.
isa-ok (**...**), Seq, 'both endpoints';
isa-ok (**...3), Seq, 'leading **';
isa-ok (1...**), Seq, 'trailing **';

# Every value matches `**`, so the first one ends the sequence.
is-deeply (1...**).List, (1,), 'a sequence up to ** is its first value';
is-deeply (1, 2 ... **).List, (1,), 'also with more seeds';
is-deeply (1...^**).elems, 0, 'and empty when the endpoint is excluded';
(&isa-ok)((1...**), Seq, 'the sequence is finite as the argument of a code object');
