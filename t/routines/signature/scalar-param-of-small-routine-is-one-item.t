use Test;

plan 15;

# A small routine that only forwards or returns its `$` parameter still binds
# a List, Array, Hash or Range argument as one item.
sub count(*@a) { @a.elems }
sub forward($l) { count($l) }
is forward((1, 2)), 1, 'a List forwarded to *@a is one item';
is forward([1, 2]), 1, 'an Array';
is forward({ a => 1, b => 2 }), 1, 'a Hash';
is forward(1..3), 1, 'a Range';
is forward((1, 2).map(* + 1)), 1, 'a Seq';

sub same($l) { $l }
is same((1, 2)).raku, '$(1, 2)', 'a returned List shows its container';
is same([1, 2]).raku, '$[1, 2]', 'a returned Array too';
is count(same((1, 2))), 1, 'a returned List is one item';
is (same((1, 2)), 3).flat.elems, 2, 'and .flat leaves it alone';

sub times($l) { my $n = 0; for $l { $n++ }; $n }
is times((1, 2)), 1, 'for runs once';

# A nominal type that is no Iterable leaves the value to flatten.
sub positional(Positional $p) { count($p) }
is positional([1, 2]), 2, 'a Positional $p flattens';

# The parameter still names the caller's data.
sub add($l) { $l.push(3) }
my @a = 1, 2;
add(@a);
is-deeply @a, [1, 2, 3], 'a push reaches the array';
sub store($h) { $h<z> = 1 }
my %h = a => 1;
store(%h);
is %h.elems, 2, 'a store reaches the hash';
sub at($l) { $l[1] }
is at((1, 2)), 2, 'an element read';

class K { has $.x }
sub user(K $k) { $k }
is user(K.new(x => 5)).x, 5, 'an object of a user type';
