use Test;

# Once a thread exists, a `push` onto an array that is not a plain lexical
# `@name` (an attribute, a parameter's container) runs `Array.push`'s row
# directly, under the container-structure lock its entry takes, instead of
# the by-name dispatcher (#20195). Every answer is rakudo's; checked against
# it.

plan 9;

await start { 1 };

class C {
    has @.xs;
    method add($v) { @!xs.push: $v }
}

my $c = C.new;
$c.add($_) for 1..3;
is $c.xs, [1, 2, 3], 'an attribute array';

sub f(@a) { @a.push: 9; @a.elems }
my @b = 1, 2;
is f(@b), 3, 'a parameter container';
is @b, [1, 2, 9], '... writes through to the caller';

my Int @t;
sub g(@a) { @a.push: 4 }
g(@t);
is @t, [4], 'a typed array';
my Int @u;
sub h(@z) { @z.push: 'x' }
throws-like { h(@u) }, X::TypeCheck::Assignment, 'the element type is still checked';

my @slip;
sub s(@a) { @a.push: |(1, 2) }
s(@slip);
is @slip, [1, 2], 'a slip spreads';

my $o = C.new;
my @ps = (^4).map: { start { $o.add($_) for ^250 } };
await @ps;
is $o.xs.elems, 1000, 'pushes from four threads all land';

my $proc = run $*EXECUTABLE, '-e',
    'await start { 1 }; class D { has @.xs; method add($v) { @!xs.push: $v } }; my $d = D.new; $d.add($_) for ^5',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
ok $err.contains('[mutsu vm-stats]'), 'the stats report ran';
nok $err.contains('/push='), 'no by-name dispatch site is reached for push';
