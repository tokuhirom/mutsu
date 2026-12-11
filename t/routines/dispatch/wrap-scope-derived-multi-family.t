use Test;

# A scope that declares `multi` candidates under a family visible from an
# outer scope derives a family of its own, as rakudo derives a proto for it:
# a `.wrap` of the inner family stays inside the scope, and a wrap of the
# outer family does not reach calls inside it (ADR-20889 W1, #20983). A
# scope that declares no candidate of its own shares the outer family.

plan 14;

proto p(|) {*}
multi p(Int $x) { "p-int" }
{
    multi p(Str $x) { "p-str" }
    &p.wrap(-> |c { "inner(" ~ callsame() ~ ")" });
    is p(1), 'inner(p-int)', 'a wrap of the scope family runs in the scope';
}
is p(2), 'p-int', 'it does not reach the outer family';

multi q(Int $x) { "q-int" }
&q.wrap(-> |c { "outer(" ~ callsame() ~ ")" });
{
    multi q(Str $x) { "q-str" }
    is q("a"), 'q-str', 'a wrap of the outer family does not reach the scope family';
    is q(1), 'q-int', 'not even for an outer candidate';
}
{
    is q(2), 'outer(q-int)', 'a scope declaring no candidate shares the outer family';
}
is q(3), 'outer(q-int)', 'the outer family keeps its wrap';

multi r(Int $x) { "r-int" }
{
    multi r(Str $x) { "r-str" }
    &r.wrap(-> |c { "in(" ~ callsame() ~ ")" });
    is r(1), 'in(r-int)', 'the scope family wraps the outer candidates it holds';
    multi r(Num $x) { "r-num" }
    is r(1e0), 'in(r-num)', 'a candidate of the scope declared after the wrap is in the family';
    is r("s"), 'in(r-str)', 'the family stays the same as the scope runs';
    {
        multi r(Rat $x) { "r-rat" }
        is r(1), 'r-int', 'a scope nested deeper derives a family of its own';
        is r(0.5), 'r-rat', 'which runs its own candidate unwrapped';
    }
}
is r(1), 'r-int', 'the outer family was never wrapped';
multi r(Bool $x) { "r-bool-outer" }

# The scope family is one object per declaration, not per entry of the scope.
sub s() {
    multi t(Int $x) { "t-int" }
    {
        multi t(Str $x) { "t-str" }
        &t.wrap(-> |c { "st(" ~ callsame() ~ ")" }) unless state $done++;
        t("x")
    }
}
is s(), 'st(t-str)', 'a wrap of a scope family inside a routine';
is s(), 'st(st(t-str))', 'the next entry of the scope wraps the same family again';
