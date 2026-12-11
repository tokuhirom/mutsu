use Test;

# A nested scope's `multi` candidates make a derived family of their own when
# the parser reaches the scope's first candidate: the outer candidates known
# at that point are in it, one the outer scope declares later is not, even
# though it is hoisted (#21049). Outputs checked against rakudo 2026.11.

plan 12;

multi r(Int $x) { "r-int" }
{
    multi r(Num $x) { "r-num" }
    is r(1e0), 'r-num', 'a later outer candidate of the same signature is no tie';
    is r(True), 'r-int', 'a later, narrower outer candidate is not seen';
    is &r.candidates.elems, 3, 'the family holds the earlier outer and every own candidate';
    {
        multi r(Str $x) { "r-str" }
        is r("a"), 'r-str', 'an inner-inner candidate';
        is r(True), 'r-int', 'still no later outer candidate';
        is &r.candidates.elems, 3, 'an enclosing scope candidate declared later is not seen';
    }
    multi r(Rat $x) { "r-rat" }
    is r(1.5), 'r-rat', 'a candidate of the scope itself is hoisted';
}
multi r(Bool $x) { "r-bool" }
multi r(Num $x) { "r-num-outer" }
is r(True), 'r-bool', 'the outer scope sees its own later candidates';
is &r.candidates.elems, 3, 'the outer family holds the outer candidates only';

sub f {
    multi r(Str $x) { "f-str" }
    r(False)
}
is f(), 'r-bool', 'a routine declared after an outer candidate sees it';

for ^2 {
    multi r(Complex $x) { "r-cx" }
    is r(True), 'r-bool', "a loop body derived after the outer candidate (pass $_)";
}
