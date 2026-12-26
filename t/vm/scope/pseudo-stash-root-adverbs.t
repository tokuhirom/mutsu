use Test;

# Subscripts of `::` and `LEXICAL::` with an adverb, a variable of an outer
# scope and `$_` (#24339).
plan 25;

ok ::<Int>:exists, ':exists of a core type';
nok ::<NoSuchThing>:exists, ':exists of a name nothing declares';
nok ::<Int>:!exists, ':!exists';
is-deeply (::<Int NoSuchThing Str>:exists).List, (True, False, True), ':exists of a slice';
is-deeply (::<Int>:kv).List, ('Int', Int), ':kv';
is-deeply (::<Int>:p), (:Int(Int)), ':p';
is-deeply (::<Int>:k), 'Int', ':k';
is-deeply (::<Int>:v), Int, ':v';
is-deeply (::<Int NoSuchThing Str>:k).List, ('Int', 'Str'), ':k of a slice skips what is missing';
ok LEXICAL::<Int>:exists, 'LEXICAL:: ends in the setting too';
ok ::<&say>:exists, 'a core routine';
ok ::<OUTERS>:exists, 'a pseudo-package';

my $key = 'Int';
ok ::{$key}:exists, 'a key held by a variable';
ok ::.EXISTS-KEY('Int'), 'EXISTS-KEY';
nok ::.EXISTS-KEY('NoSuchThing'), 'EXISTS-KEY of a missing name';
ok ::.AT-KEY('Int') === Int, 'AT-KEY';

is-deeply ::<NoSuchThing NorThis>.List, (Nil, Nil), 'a missing name in a slice is Nil';

class Outside { class Inside { } }
ok ::<Outside>:exists, 'a class of the unit';
nok ::<Outside::Inside>:exists, 'a nested class is not an entry of the scope';
ok Outside::<Inside>:exists, 'but one of its class';

my $outer = 7;
sub reads { (::<$outer>, (::<$outer>:exists), (LEXICAL::<$outer>:exists), (MY::<$outer>:exists)) }
is-deeply reads(), (7, True, True, False), 'a variable around a routine';
sub param($p) { ::<$p>:kv }
is-deeply param(3).List, ('$p', 3), 'a parameter';

for 5 { is-deeply (::<$_>, LEXICAL::<$_>, MY::<$_>), (5, 5, 5), 'the topic of a loop' }
given 6 { is-deeply (::<$_>, LEXICAL::<$_>), (6, 6), 'the topic of given' }
is-deeply (1, 2).map({ ::<$_> }).List, (1, 2), 'the topic of a block';
