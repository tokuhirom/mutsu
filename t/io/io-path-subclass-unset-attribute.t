use Test;

# `IO::Path.new` on a user subclass runs no BUILDALL: the subclass's own
# attributes start unset, as `CREATE` leaves them, so they read as their type
# object (or an empty container), not Nil, and a declared default is not
# applied (#20648).

plan 7;

class PA is IO::Path { has $.z = 5; has $.w; has @.a; has Int $.i }

my $p = PA.new("foo");
is $p.z.raku, 'Any', 'a defaulted attribute is unset: (Any)';
is $p.w.raku, 'Any', 'an untyped attribute is unset: (Any)';
is $p.i.raku, 'Int', 'a typed attribute is unset: its type object';
is-deeply $p.a, [], 'an @ attribute is an empty Array';

$p.a.push(1);
is-deeply PA.new("bar").a, [], 'each instance has its own @ container';

is $p.path, 'foo', 'the path is still set';
isa-ok $p, PA, 'the instance is of the subclass';
