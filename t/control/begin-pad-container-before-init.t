use Test;

# A unit variable that a parse-time BEGIN reached is its pad container from
# its declaration on, as rakudo's static lexpad entry is: an INIT in a
# grammar token's code block, which the prologue runs before the BEGIN's own
# position, reaches the same container (#20166). Checked against rakudo.

plan 4;

my @a;
grammar G1 { token TOP { a { INIT @a.push('init') } } }
BEGIN @a.push('begin');
is-deeply @a, ['begin', 'init'], 'a top-level BEGIN after the grammar';

my @b;
grammar G2 { token TOP { b { INIT @b.push('init') } } }
sub f { BEGIN @b.push('nested') }
is-deeply @b, ['nested', 'init'], 'a nested BEGIN after the grammar';

my $s;
grammar G3 { token TOP { c { INIT $s ~= 'i' } } }
BEGIN $s = 'b';
is $s, 'bi', 'a scalar';

my @c;
@c.push(0);
BEGIN @c.push(1);
is-deeply @c, [1, 0], 'the mainline still reaches the container';
