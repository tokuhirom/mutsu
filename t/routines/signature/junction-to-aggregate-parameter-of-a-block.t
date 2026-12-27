use v6;
use Test;

# An `@`, `%` or `&` parameter of a pointy block does not take a Junction, so
# the block runs once for each of its values.

plan 9;

my @s;
given any([1], [2]) -> @row { @s.push(@row[0]) }
is-deeply @s, [1, 2], 'given';

@s = ();
with any([3], [4]) -> @row { @s.push(@row[0]) }
is-deeply @s, [3, 4], 'with';

@s = ();
given any({ a => 5 }, { a => 6 }) -> %h { @s.push(%h<a>) }
is-deeply @s, [5, 6], 'given with a hash parameter';

@s = ();
given any(7, 8) -> Int $n { @s.push($n) }
is-deeply @s, [7, 8], 'given with a typed scalar parameter';

@s = ();
given any(7, 8) -> $n { @s.push($n.WHAT.^name) }
is-deeply @s, ['Junction'], 'an untyped scalar parameter takes the Junction whole';

my $b = -> @row { @row.elems };
is $b(any([1], [2, 3])).gist, 'any(1, 2)', 'a call of a pointy block';

$b = -> %h { %h.elems };
is $b(all({ a => 1 }, { a => 1, b => 2 })).gist, 'all(1, 2)', 'a hash parameter';

$b = -> @r, $x { @r.elems + $x };
is $b(any([1], [2, 3]), 1).gist, 'any(2, 3)', 'beside another parameter';

$b = -> &c { c() };
is $b(any({ 1 }, { 2 })).gist, 'any(1, 2)', 'a code parameter';
