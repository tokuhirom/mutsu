use v6;
use Test;

# A `multi` candidate over a class that takes a core type's name is one
# candidate, however early its scope registers it.

plan 8;

class Tap { }
multi sub over-tap(Tap:D \a, Tap:D \b) { "taps" }
is &over-tap.candidates.elems, 1, "one candidate over a class of the unit";
is over-tap(Tap.new, Tap.new), "taps", "... and the call finds it";

class Date { }
multi sub infix:<over>(Date:D \a, Date:D \b) is export { "dates" }
is &infix:<over>.candidates.elems, 1, "one candidate of an exported operator";
is Date.new over Date.new, "dates", "... and the operator finds it";

{
    my class Range { }
    multi sub over-range(Range:D \a) { "own" }
    is &over-range.candidates.elems, 1, "one candidate over a class of a block";
    is over-range(Range.new), "own", "... and the call finds it";
}

{
    multi sub early(Range:D \a) { "core" }
    my class Range { }
    is &early.candidates.elems, 1, "one candidate ahead of the class";
    is early(1..2), "core", "... which means the core type";
}
