use Test;

# A role body's `sub` whose signature names the role's type parameter checks
# each call against the calling composition's `T`, not against whichever
# composition declared it last (#22604).

plan 8;

role R22604[::T] {
    my sub f(T $x) { T.^name ~ '/' ~ $x.^name }
    method go($v) { f($v) }
}
class A22604 does R22604[Int] { }
class B22604 does R22604[Str] { }

for ^2 -> $round {
    is A22604.go(1), 'Int/Int', "round $round: A's sub takes an Int";
    is B22604.go('s'), 'Str/Str', "round $round: B's sub takes a Str";
    nok (try B22604.go(1)).defined, "round $round: B's sub refuses an Int";
    nok (try A22604.go('s')).defined, "round $round: A's sub refuses a Str";
}
