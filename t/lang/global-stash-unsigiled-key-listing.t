use Test;

# An unsigiled key stored in the root stash is listed once, under its own
# name: not also as the `$` scalar its store key spells, and a keyed
# `OUR::` store adds no `OUR` member (#20913).

plan 6;

GLOBAL::{"a"} = 1;
is-deeply GLOBAL::.keys.grep(* eq any('a', '$a')).sort.List, ('a',),
    'GLOBAL::{"a"} = 1 lists a, not $a';
is GLOBAL::<a>, 1, 'the value reads back';

OUR::{"b"} = 2;
my @keys = OUR::.keys.grep(* eq any('a', '$a', 'b', '$b', 'OUR')).sort;
is-deeply @keys, ['a', 'b'], 'OUR::{"b"} = 2 lists b, with no $b and no OUR';
is OUR::<b>, 2, 'the OUR:: value reads back';

our $c = 3;
ok GLOBAL::.keys.grep('$c'), 'an our scalar is still listed as $c';
nok GLOBAL::.keys.grep('c'), 'and not as a bare c';
