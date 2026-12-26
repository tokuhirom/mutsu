use v6;
use Test;

# An object, a Pair or a Hash beside an unread `.map` makes no lazy cross.

plan 10;

class T { }
sub pending { (gather { take 1; take 2 }).map({ $_ }) }

is (pending() X T.new).elems, 2, "an object";
nok (pending() X T.new).is-lazy, "an object is one item";
nok (pending() X (a => 1)).is-lazy, "a Pair";
nok (pending() X 1.5).is-lazy, "a Rat";
nok (pending() X {a => 1}).is-lazy, "a Hash";
is-deeply (pending() X {a => 1}).List, ((1, :a(1)), (2, :a(1))), "the pairs of a Hash";
my @a = pending() X T.new;
is @a.elems, 2, "assigned to an array";
is (T.new X pending()).elems, 2, "on the left";
is (pending() X=> T.new).elems, 2, "with an operator";
ok ((1..*) X T.new).is-lazy, "an endless range is still lazy";
