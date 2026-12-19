use Test;

plan 11;

# `&name(...)` on a declared routine is the same call as `name(...)` (#9912).

sub g($x) { $x + 1 }
is &g(1), 2, 'a declared sub through &name';
{
    my &g = -> $x { "inner $x" };
    is &g(2), 'inner 2', 'a my &name in a nearer scope wins';
}
is &g(3), 4, 'the sub again once that scope closed';

multi m(Int $) { 'int' }
multi m(Str $) { 'str' }
is &m(1) ~ &m('a'), 'intstr', 'a multi dispatches by argument';

sub r($x is rw) { $x++ }
my $v = 1;
&r($v);
is $v, 2, 'an is rw parameter binds the caller variable';

sub n(:$k) { $k }
is &n(:k(5)), 5, 'a named argument';

sub slurp-it(*@a) { @a.elems }
is &slurp-it(|(1, 2, 3)), 3, 'a slip argument';

sub outer() {
    sub g($x) { "lexical $x" }
    &g(5)
}
is outer(), 'lexical 5', 'a routine-lexical sub shadows the unit one';

sub takes-code(&g) { &g(6) }
is takes-code(-> $x { "param $x" }), 'param 6', 'an &name parameter shadows the sub';

my $sum = 0;
$sum += &g($_) for ^1000;
is $sum, 500500, 'in a loop';

&g.wrap(-> $x { "wrapped " ~ callsame });
is &g(4), 'wrapped 5', 'a wrapped sub runs its wrapper';
