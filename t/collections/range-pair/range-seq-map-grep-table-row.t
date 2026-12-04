use Test;

# `.map` / `.grep` on a `Range` or a `Seq` answer from `Any`'s table row in
# the VM, not through the by-name dispatcher (#20195). Every answer is
# rakudo's; checked against it.

plan 11;

is (1..3).map(* * 2), (2, 4, 6), 'Range.map';
is (1..5).grep(* %% 2), (2, 4), 'Range.grep';
is (1..3).map(-> $a, $b? { $a }), (1, 3), 'a two-parameter mapper takes pairs';
is (1..*).map(* + 1)[^3], (2, 3, 4), 'an infinite Range maps lazily';
is ('a'..'c').map(*.uc), <A B C>, 'a Str Range';
is (1..3).map({ last if $_ == 2; $_ }), (1,), 'last stops the map';

my $s = (1, 2, 3).Seq;
is $s.map(* + 1), (2, 3, 4), 'Seq.map';
throws-like { $s.map(* + 1) }, X::Seq::Consumed, 'and consumes the Seq';
isa-ok (^4).grep({ $_ > 1 }), Seq, 'grep answers a Seq';

my $proc = run $*EXECUTABLE, '-e', 'my $n = 0; for ^3 { $n += (^5).map(* + 1).elems }',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
ok $err.contains('[mutsu vm-stats]'), 'the stats report ran';
nok $err.contains('/map='), 'Range.map reaches no by-name dispatch site';
