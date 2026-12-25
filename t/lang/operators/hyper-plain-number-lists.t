use Test;

# Lists of plain numbers under a hyper operator take a direct loop
# (https://github.com/tokuhirom/mutsu/issues/23859); every answer here must be
# the one the general path gives.

plan 26;

my @a = 1e0, 2e0;
my @b = 4e0, 5e0;
is-deeply @a >>+<< @b, [5e0, 7e0], 'Num + Num';
is-deeply @a >>-<< @b, [-3e0, -3e0], 'Num - Num';
is-deeply @a >>*<< @b, [4e0, 10e0], 'Num * Num';
is-deeply (1, 2) >>+<< (4, 5), (5, 7), 'two Lists give a List';
is-deeply [1, 2] >>+<< (4, 5), [5, 7], 'an Array on the left gives an Array';
is-deeply (1, 2) >>/>> 2, (0.5, 1.0), 'Int / Int is a Rat';
is-deeply (1, 2e0, 0.5) >>+<< (0.5, 1, 2e0), (1.5, 3e0, 2.5e0), 'mixed types';
is-deeply (9223372036854775807, 1) >>+>> 1, (9223372036854775808, 2), 'an overflow goes on as a big Int';
is-deeply (-9223372036854775808,) >>->> 1, (-9223372036854775809,), 'also downwards';

is-deeply 1 <<-<< (1, 2, 3), (0, -1, -2), 'a number on the left';
is-deeply (1, 2) >>+>> (1, 2, 3), (2, 4), 'the fixed left gives the length';
is-deeply (1, 2) <<+<< (1, 2, 3), (2, 4, 4), 'the fixed right gives the length';
is-deeply (1, 2, 3, 4) <<+>> (1, 2), (2, 4, 4, 6), 'the longer one gives the length';
throws-like { (1, 2) >>+<< (1, 2, 3) }, X::HyperOp::NonDWIM, 'different lengths';
throws-like { 5 >>+>> (1, 2) }, X::HyperOp::NonDWIM, 'a fixed number and a longer list';
is-deeply () >>+>> 1, (), 'an empty list';

is-deeply (1e0, NaN) >>==<< (1e0, NaN), (True, False), 'NaN is not equal to itself';
is-deeply (1, 2, 3) »<=» 2, (True, True, False), 'a comparison';
my $zero = (1e0, 2e0) >>/>> 0e0;
ok $zero[0] ~~ Failure && !$zero[0].defined, 'a zero divisor gives Failures';

my Int @i = 1, 2;
is-deeply (@i >>+>> 1).WHAT, Array[Int], 'a typed Array keeps its type';
is-deeply [[1, 2], [3, 4]] >>+>> 1, [[2, 3], [4, 5]], 'nested lists';

my @w = 1, 2;
$_++ for @w;
my $r := @w[0];
$r = 9;
is-deeply @w >>+<< @w, [18, 6], 'elements bound to a variable';
my @sum = @w >>+>> 1;
@sum[0]++;
is-deeply @w, [9, 3], 'the result is a new list';

{
    my sub infix:<*>($a, $b) { "mine" }
    is-deeply (1, 2) >>*>> 5, ("mine", "mine"), 'a lexical operator is used';
}
is-deeply (1, 2) >>*>> 5, (5, 10), '... in its scope only';

class Money { has $.n }
multi infix:<+>(Money $a, $b) { "money" }
is-deeply (Money.new, 2) >>+>> 1, ("money", 3), 'an operator for a class takes only its instances';
