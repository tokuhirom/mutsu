use Test;

# A junction of Callables does not bind Junction.map's &code, so the call
# autothreads over the receiver's values and then over the Callables (#20716).

plan 5;

is (1|2).map(any(*+1, *+2)).raku,
    'any(any((2,).Seq, (3,).Seq), any((3,).Seq, (4,).Seq))',
    'any receiver, any code';
is (1&2).map(one(*+1, *+2)).raku,
    'all(one((2,).Seq, (3,).Seq), one((3,).Seq, (4,).Seq))',
    'each junction keeps its kind';
is (1|2).map(any(*+1, *+2)).^name, 'Junction', 'the result is a Junction';
my $m = 'map';
is (1|2)."$m"(any(*+1, *+2)).raku,
    'any(any((2,).Seq, (3,).Seq), any((3,).Seq, (4,).Seq))',
    'dynamic .map';
is (1|2).map(*+1).raku, '(any(2, 3),).Seq',
    'a plain Callable still maps the junction as one item';
