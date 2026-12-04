use Test;

# `.sort` of a `Range` or a `Seq` runs the one sort routine the method table's
# `Any.sort` / `Seq.sort` rows call, without the by-name dispatcher (#20195).
# Every answer is rakudo's; checked against it.

plan 12;

is (1..3).sort, (1, 2, 3), 'Range.sort';
is (3..1).sort, (), 'an empty Range';
is (1..^4).sort, (1, 2, 3), 'an excluding Range';
is (^0).sort, (), 'a zero-length Range';
is (1..5).sort(-*), (5, 4, 3, 2, 1), 'a one-argument key';
is (1..4).sort({ $^b <=> $^a }), (4, 3, 2, 1), 'a comparator';
isa-ok ('a'..'c').sort, Seq, 'sort answers a Seq';
is (5, 1, 3).Seq.sort, (1, 3, 5), 'Seq.sort';
is 'b a c'.words.sort, <a b c>, 'a words Seq';

my $s = (2, 1).Seq;
is $s.sort, (1, 2), 'a Seq sorts';
throws-like { $s.sort }, X::Seq::Consumed, 'and is consumed';

my $proc = run $*EXECUTABLE, '-e', 'my $n = 0; for ^3 { $n += (3..1).sort.elems + (5, 1).Seq.sort.elems }',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
nok $err.contains('/sort='), 'no by-name dispatch site is reached for sort';
