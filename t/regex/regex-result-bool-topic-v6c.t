use v6.c;
use Test;

# Under 6.c a regex literal captures no `$_`: boolifying it matches the `$_`
# of the code doing the boolifying, which inside `first` is the element being
# tested (#21463).

plan 6;

$_ = 'c';
is ('c', 'ab').first(-> $x { /b/ }), 'ab', 'first: a pointy block\'s regex matches the element';
is first(-> $x { /b/ }, 'c', 'ab'), 'ab', 'the first sub form too';
is ('c', 'ab').first({ /b/ }), 'ab', 'first: a bare block\'s regex matches the element';
is ('c', 'ab').first(-> $x { /z/ }), Nil, 'no element matches';
nok so({ /b/ }()), 'a block\'s regex boolified at the caller matches the caller\'s $_';
$_ = 'x';
sub f { /x/ }
ok ?f(), 'a routine\'s regex boolified at the caller matches the caller\'s $_';
