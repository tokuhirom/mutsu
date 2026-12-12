use v6.c;
use Test;

# A `grep` callable whose value is a Regex keeps the elements the Regex
# matches: rakudo's grep does `$result.ACCEPTS($value)`. Under `use v6.c` the
# returned Regex was taken as true, keeping every element (#21431).

plan 7;

$_ = 'c';
is-deeply ('ab', 'c').grep({ /b/ }).List, ('ab',), 'a block returning a regex';
is-deeply ('ab', 'c').grep(-> $x { /b/ }).List, ('ab',), 'a pointy block ignoring its parameter';
is-deeply grep({ /b/ }, 'ab', 'c').List, ('ab',), 'the sub form';
is-deeply ('c', 'ab').grep(-> $x { /b/ }, :k).List, (1,), 'with :k';
is-deeply ('ab', 'c', 'bb').grep({ /b/ }).elems, 2, 'several matches';
is-deeply ('ab', 'c').grep({ $_ eq 'c' }).List, ('c',), 'a Bool result is unchanged';
is-deeply ('ab', 'c').grep(/b/).List, ('ab',), 'a regex matcher is unchanged';
