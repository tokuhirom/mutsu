use Test;

# A `.map`/`.grep` chained onto a lazy pipe, an infinite sequence, a gather
# or a not-yet-run map/grep Seq appends a stage through the routine `Any`'s
# rows call, without the by-name dispatcher (#20195). Every answer is
# rakudo's; checked against it.

plan 10;

is (^5).grep(* %% 2).map(* * 10), (0, 20, 40), 'a finite grep then map';
is (1..*).grep(* %% 3).map(* + 1)[^3], (4, 7, 10), 'an infinite Range pipe';
is (1...*).map(* * 2).grep(* %% 3)[^3], (6, 12, 18), 'an infinite sequence pipe';
is gather { take $_ for 1..5 }.grep(* > 2).map(* * 2), (6, 8, 10), 'a gather pipe';

my $n = 0;
my $g = gather { for 1..10 { $n++; take $_ } };
is $g.grep(* > 1).map(* + 1)[^2], (3, 4), 'a gather pipe pulls on demand';
is $n, 3, '... only as far as the stages need';

is (1..10).grep(*.is-prime).grep(* > 3).map(* ** 2), (25, 49), 'three stages';
ok (1..*).map(* + 1).grep(* > 2).is-lazy, 'an infinite pipe stays lazy';
is <a b c>.lazy.map(*.uc).eager, <A B C>, 'a .lazy list';

my $proc = run $*EXECUTABLE, '-e', 'my $n = 0; for ^3 { $n += (^9).grep(* %% 2).map(* + 1).elems }',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
nok $err.contains('/map='), 'no by-name dispatch site is reached for the map stage';
