use Test;
use nqp;

# A subscript assignment hands `@obj[$i] = $v` to the class's own
# `ASSIGN-POS`. A winner whose body is a straight line of `nqp::` ops runs
# without a method frame, and that verdict is memoized by the class and the
# arguments' types: alternating argument types, and a subclass with a
# narrower candidate, must each still reach their own candidate.

plan 7;

class Sink {
    multi method ASSIGN-POS(::?CLASS:D: Int:D $i, Int:D $v) { nqp::add_i($i, $v) }
    multi method ASSIGN-POS(::?CLASS:D: Int:D $i, Str:D $v) { nqp::concat($v, $v) }
}
class Narrow is Sink {
    multi method ASSIGN-POS(::?CLASS:D: Int:D $i, Int:D $v) { nqp::mul_i($i, $v) }
}

my $s = Sink.new;
is ($s[1] = 2), 3, 'Int value reaches the Int candidate';
is ($s[1] = 'ab'), 'abab', 'Str value reaches the Str candidate';
is ($s[3] = 4), 7, 'the Int candidate again after a Str call';
is ($s[2] = 'x'), 'xx', 'the Str candidate again after an Int call';

my $n = Narrow.new;
is ($n[3] = 4), 12, "a subclass's narrower candidate wins for its instances";
is ($n[1] = 'cd'), 'cdcd', "the parent's candidate still answers what the subclass lacks";
is ($s[3] = 4), 7, "the parent's instances keep the parent's winner";
