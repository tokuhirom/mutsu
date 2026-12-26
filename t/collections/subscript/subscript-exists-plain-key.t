use Test;

plan 14;

# The associative `:exists` of a key a plain hash holds.
my %h = a => 1, 5 => 2, n => Nil, u => Any;
ok %h<a>:exists, 'a held Str key';
nok %h<a>:!exists, 'its negation';
ok %h{5}:exists, 'an Int key';
ok %h<u>:exists, 'a key holding a type object';
nok %h<zz>:exists, 'a missing key';
ok %h<zz>:!exists, 'its negation';
is-deeply (%h<a zz>:exists), (True, False), 'a slice';
is-deeply (%h<a>:exists:kv), ('a', True), 'with a second adverb';
is-deeply (%h<a>:exists:delete), True, 'with a delete';
nok %h<a>:exists, 'which removed the key';
my $x = 3;
%h<b> := $x;
ok %h<b>:exists, 'a bound entry';
my %o{Any};
%o{1} = 2;
ok %o{1}:exists, 'an object hash knows its Int key';
nok %o<1>:exists, 'and no Str of the same text';
ok %h{any('b', 'none')}:exists, 'a junction key';
