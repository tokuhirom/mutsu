use v6;
use Test;

# A `for` loop's sigilless pointy parameter takes traits like a sigiled one
# (#20637; Spit's `for @permutations -> \parent-params is raw {`).

plan 4;

my @seen;
for 1, 2 -> \x is raw { @seen.push: x }
is @seen.join(','), '1,2', '-> \x is raw binds each element';

my @a = [1], [2];
for @a -> \x is raw { x[0] = 9 }
is @a.raku, '[[9], [9]]', 'the raw binding reaches the element';

@seen = ();
for 1, 2 -> \x { @seen.push: x }
is @seen.join(','), '1,2', 'a trait-less sigilless parameter still works';

@seen = ();
for 1, 2 -> $x is copy { $x++; @seen.push: $x }
is @seen.join(','), '2,3', 'a sigiled parameter keeps its traits';
