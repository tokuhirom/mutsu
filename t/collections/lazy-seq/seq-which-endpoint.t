use v6;
use Test;

plan 2;

# A sequence's `... $end` test is a smartmatch, so an endpoint whose class
# overrides `WHICH` stops the sequence at an equal value (NepaliDateTime,
# #22966).
class V {
    has $.n;
    method pred { V.new(n => $!n - 1) }
    method succ { V.new(n => $!n + 1) }
    method WHICH { ValueObjAt.new("V|$!n") }
}

is-deeply (V.new(n => 3), *.pred ... V.new(n => 1)).map(*.n).List, (3, 2, 1),
    'a closure sequence stops at an equal endpoint';
my @s = V.new(n => 1), *.succ ... V.new(n => 4);
is-deeply @s.map(*.n).List, (1, 2, 3, 4), 'an eagerly assigned sequence stops too';
