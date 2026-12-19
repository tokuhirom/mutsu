use Test;

# A hyper method call that changes no element (`@a».WHICH`) leaves the
# array exactly as it was, while one that does change elements still writes
# them back.

plan 9;

my @a = 1, 2;
my $w = @a.WHICH;
my @r = @a».WHICH;
ok @a.WHICH eqv $w, 'the array keeps its identity';
is @a».WHICH.join('|'), 'Int|1|Int|2', 'WHICH results join as identity text';
is ('a', 'b')».WHICH.join(','), 'Str|a,Str|b', 'on a List';

my @b = 1, 2;
my $c := @b;
@b».WHICH;
is-deeply $c, [1, 2], 'a bound alias sees the same array';

my @n = [1, 2], [3];
is-deeply @n».elems, (2, 1), 'nodal method on nested arrays';
is-deeply @n, [[1, 2], [3]], 'nested arrays unchanged';

# A mutating hyper still writes back.
my @m = 1, 2, 3;
@m»++;
is-deeply @m, [2, 3, 4], 'postfix ++ writes back';

my @s = 'a', 'b';
my $alias := @s;
@s».=uc;
is-deeply $alias, ['A', 'B'], '».= writes back through an alias';

# A pure method on objects: their attributes are untouched.
class P { has $.v }
my @p = P.new(v => 1), P.new(v => 2);
is-deeply @p».v, [1, 2], 'accessor over objects';
