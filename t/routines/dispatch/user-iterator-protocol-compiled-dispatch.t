use Test;

# A user Iterator's `pull-one` and `is-lazy` run through the VM's compiled
# method dispatch, not the by-name dispatcher (#20195): the answers are
# rakudo's, and `MUTSU_VM_STATS` reports no slow-path site for the pulls.

plan 6;

class CountUp does Iterator {
    has $.n;
    has $!i = 0;
    method pull-one { $!i < $!n ?? $!i++ !! IterationEnd }
}

class Lazy3 does Iterator {
    has $!i = 0;
    method pull-one { $!i < 3 ?? $!i++ !! IterationEnd }
    method is-lazy { True }
}

is Seq.new(CountUp.new(:n(4))).list, (0, 1, 2, 3), 'pull-one drives a Seq';
is ([+] Seq.new(CountUp.new(:n(100)))), 4950, 'a reduction pulls every value';

my $lazy = Seq.new(Lazy3.new);
ok $lazy.is-lazy, 'a user is-lazy is asked';
is $lazy.head(2).list, (0, 1), 'and the lazy Seq still pulls on demand';

my ($a, $b) := (1, 2);
is $a + $b, 3, 'a destructuring bind lists its source';

my $proc = run $*EXECUTABLE, '-e',
    'class C does Iterator { has $!i = 0; method pull-one { $!i < 50 ?? $!i++ !! IterationEnd } }; my $s = [+] Seq.new(C.new)',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
nok $err.contains('/pull-one='), 'no by-name dispatch site is reached for pull-one';
