use v6;
use Test;

# An endless `...` over objects deduces its step from the last two seeds:
# `.pred` when they fall, the same value when they are equal, `.succ` else.

plan 11;

my $d = Date.new("2026-01-05");

is ($d, $d.pred ... *)[^4].join(" "),
    "2026-01-05 2026-01-04 2026-01-03 2026-01-02", 'dates go down';
is ($d, $d.pred ...^ *)[^4].join(" "),
    "2026-01-05 2026-01-04 2026-01-03 2026-01-02", '...^ too';
is ($d, $d ... *)[^4].join(" "), ("2026-01-05" xx 4).join(" "), 'an equal pair of dates stays';
is ($d, $d.later(:2days) ... *)[^4].join(" "),
    "2026-01-05 2026-01-07 2026-01-08 2026-01-09", 'a wider step is one .succ at a time';
is ($d.pred, $d, $d.pred ... *)[^5].join(" "),
    "2026-01-04 2026-01-05 2026-01-04 2026-01-03 2026-01-02", 'the last two seeds decide';
is ($d.pred, $d ... $d.later(:3days)).join(" "),
    "2026-01-04 2026-01-05 2026-01-06 2026-01-07 2026-01-08", 'an endpoint still ends it';

class P {
    has Int $.val;
    method Str  { 'P' ~ $.val }
    method succ { P.new(val => ($.val >= 2 ?? 0 !! $.val + 1)) }
    method pred { P.new(val => ($.val <= 0 ?? 2 !! $.val - 1)) }
}
is (P.new(val => 2), P.new(val => 1) ... *)[^7].join(" "), 'P2 P1 P0 P2 P1 P0 P2', 'a class of its own goes down';
is (P.new(val => 2), P.new(val => 2) ... *)[^4].join(" "), 'P2 P2 P2 P2', 'and stays';

class F { has $.v }
my $o = F.new(:5v);
is-deeply ($o, $o ... *)[^4].map({ $_ === $o }).List, (True, True, True, True),
    'the same object without .succ is repeated';
dies-ok { (F.new(:1v), F.new(:2v) ... *)[^4].elems }, 'two objects without .succ have no next';
is-deeply ((1, 2), (1, 2) ... *)[^3].List, ((1, 2), (1, 2), (1, 2)), 'equal lists are repeated';
